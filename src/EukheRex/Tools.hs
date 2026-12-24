-- | Pure presenter layer for Eukhe tool calls.
--
-- Mirrors omp's tool-card contract: 'toolHead' decodes a tool call
-- (name, args JSON, details JSON) into a 'ToolView' head, 'toolBody'
-- turns a view into a list of 'RenderBlock's. No IO, no partial
-- functions; unknown JSON shapes fall through to the 'Other' kind
-- carrying the raw JSON, never crashing.
module EukheRex.Tools
  ( ToolView(..)
  , ToolKind(..)
  , TargetKind(..)
  , ToolStatus(..)
  , Preview(..)
  , Presentation(..)
  , AgentInfo(..)
  , ChecklistItem(..)
  , ItemStatus(..)
  , Phase(..)
  , RenderBlock(..)
  , toolHead
  , toolBody
  , toolStatus
  ) where

import Data.Char (isDigit)
import Data.List (isPrefixOf)

import Data.Maybe (fromMaybe)

import EukheRex.Json

-- | What the head's target string represents.
data TargetKind
  = CommandT
  | PathT
  | PatternT
  | QueryT
  | TextT
  deriving (Eq, Show)

-- | Lifecycle of one tool call (tool-cards.md §2).
data ToolStatus
  = Pending
  | Running
  | Done
  | Error
  | Cancelled
  deriving (Eq, Show)

-- | Collapsed-body preview rule.
data Preview
  = Lines Int
  | Tail Int
  | PreviewNone
  | Children
  deriving (Eq, Show)

-- | Full / compact / concise / hidden.
data Presentation
  = Full
  | Compact
  | Concise
  | Hidden
  deriving (Eq, Show)

-- | One checklist item.
data ItemStatus
  = ItemPending
  | ItemActive
  | ItemDone
  deriving (Eq, Show)

data ChecklistItem = ChecklistItem String ItemStatus
  deriving (Eq, Show)

data Phase = Phase String [ChecklistItem]
  deriving (Eq, Show)

-- | One subagent row in a task card.
data AgentInfo = AgentInfo String String String
  deriving (Eq, Show)

-- | Tool-specific payload; the single dispatch point for 'toolBody'.
data ToolKind
  = BashKind String String (Maybe Int) Bool -- command, output, exit, cancelled
  | ReadKind String String (Maybe String) -- path, text, lang
  | EditKind [(String, String)] -- (path, diff)
  | WriteKind String String -- path, text
  | GlobKind String [String] -- pattern, files
  | GrepKind String [(String, [(Int, String)])] -- pattern, per-file (line, row)
  | TaskKind [AgentInfo] -- agents (name, task, status)
  | TodoKind [Phase]
  | McpKind String String String String -- server, tool, args summary, result
  | DefaultKind String String String -- label, args summary, result text
  | OtherKind JValue -- raw JSON fallback

-- | The decoded tool card.
data ToolView = ToolView
  { tvTitle :: String
  , tvTarget :: String
  , tvTargetKind :: TargetKind
  , tvLang :: Maybe String
  , tvCommand :: Maybe String
  , tvHref :: Maybe String
  , tvMeta :: [String]
  , tvBadges :: [String]
  , tvNote :: Maybe String
  , tvExit :: Maybe Int
  , tvStatus :: ToolStatus
  , tvPreview :: Preview
  , tvPresentation :: Presentation
  , tvKind :: ToolKind
  }

-- | Pure render IR for a tool body.
data RenderBlock
  = CodeBlock (Maybe String) String Bool -- lang, text, numbered
  | DiffBlock String String -- path, diff
  | AnsiBlock String
  | JsonBlock String
  | ChecklistBlock [Phase]
  | AgentRow AgentInfo
  | FileRows [String]
  | Notice String

-- | Status from lifecycle facts (tool-cards.md §2):
-- sealed-without-result wins (cancelled/partial), then a settled
-- result split by error, then running, else pending.
toolStatus :: Bool -> Bool -> Bool -> Bool -> ToolStatus
toolStatus started hasResult isError sealedWithoutResult
  | sealedWithoutResult = Cancelled
  | hasResult = if isError then Error else Done
  | started = Running
  | otherwise = Pending

-- Accessors ----------------------------------------------------------------

jStr :: String -> JValue -> String
jStr key value = fromMaybe "" (jString =<< jLookup key value)

jStrMaybe :: String -> JValue -> Maybe String
jStrMaybe key value = nonEmpty (jStr key value)

nonEmpty :: String -> Maybe String
nonEmpty "" = Nothing
nonEmpty s = Just s

-- | Extract text from a content-block array; image blocks become
-- placeholders, unknown blocks are skipped.
contentText :: JValue -> String
contentText value = case jArray value of
  Nothing -> jStr "text" value
  Just blocks -> unlines (concatMap blockLine blocks)
  where
    blockLine block = case jStr "type" block of
      "text" -> maybe [] pure (jStrMaybe "text" block)
      "image" -> ["[Image: " ++ jStr "mimeType" block ++ "]"]
      _ -> []

-- | One-line summary of any JSON value, capped at the presenter limit.
summarize :: Int -> JValue -> String
summarize limit value = truncateTo limit (collapse value)
  where
    collapse (JStr s) = s
    collapse v = encodeJson v

truncateTo :: Int -> String -> String
truncateTo limit s
  | length s <= limit = s
  | otherwise = take (limit - 1) s ++ "…"

-- | \"mcp__server__tool\" → (server, tool); other names stay whole.
splitMcp :: String -> Maybe (String, String)
splitMcp name = case breakOn "__" name of
  ("mcp", rest) -> case breakOn "__" (drop 2 rest) of
    (server, suffixed)
      | not (null server)
      , "__" `isPrefixOf` suffixed
      , not (null (drop 2 suffixed)) ->
          Just (server, drop 2 suffixed)
      | otherwise -> Nothing
  _ -> Nothing

breakOn :: String -> String -> (String, String)
breakOn sep s = case go s of
  Just rest -> (take (length s - length rest - length sep) s, sep ++ rest)
  Nothing -> (s, "")
  where
    go txt = if take (length sep) txt == sep then Just (drop (length sep) txt) else go' txt
    go' [] = Nothing
    go' (_ : more) = go more

-- Diff stats ----------------------------------------------------------------

-- | \"+adds −removes\" from unified-diff-style lines.
diffStats :: String -> [String]
diffStats diff =
  let (adds, removes) = countDiff (lines diff) (0 :: Int, 0 :: Int)
  in ["+" ++ show adds ++ " −" ++ show removes | adds + removes > 0]
  where
    countDiff [] acc = acc
    countDiff (l : ls) (a, r) = case l of
      ('+' : _) | not (isPrefix l "+++") -> countDiff ls (a + 1, r)
      ('-' : _) | not (isPrefix l "---") -> countDiff ls (a, r + 1)
      _ -> countDiff ls (a, r)
    isPrefix l p = take (length p) l == p

-- Per-tool decoding ----------------------------------------------------------

-- | Decode a tool call into a card. Known tools with odd shapes keep
-- their head facts and fall back inside the kind; unknown names (or
-- non-object args/details where fields matter) become 'OtherKind'.
toolHead :: String -> JValue -> JValue -> Maybe ToolView
toolHead name args details = case name of
  "bash" -> Just bashHead
  "read" -> Just readHead
  "edit" -> Just (editHead "Edit")
  "apply_patch" -> Just (editHead "Edit")
  "write" -> Just writeHead
  "glob" -> Just globHead
  "grep" -> Just grepHead
  "task" -> Just taskHead
  "todo" -> Just todoHead
  _
    | Just (server, tool) <- splitMcp name -> Just (mcpHead server tool)
    | otherwise -> case jObject args of
        Nothing -> Just (otherHead name args details)
        Just _ -> Just (defaultHead name)

  where
    view kind title target targetKind =
      ToolView
        { tvTitle = title
        , tvTarget = target
        , tvTargetKind = targetKind
        , tvLang = Nothing
        , tvCommand = Nothing
        , tvHref = Nothing
        , tvMeta = []
        , tvBadges = []
        , tvNote = Nothing
        , tvExit = Nothing
        , tvStatus = derivedStatus
        , tvPreview = Lines 10
        , tvPresentation = Full
        , tvKind = kind
        }

    derivedStatus = case details of
      JNull -> Pending
      _
        | cancelledFlag -> Cancelled
        | True -> toolStatus True True errored False
      where
        cancelledFlag = fromMaybe False (jBool =<< jLookup "cancelled" details)
        errored = case jLookup "exitCode" details >>= jInt of
          Just code -> code /= 0
          Nothing -> fromMaybe False (jBool =<< jLookup "isError" details)

    bashHead =
      let command = firstNonEmpty (jStr "command" details) (firstNonEmpty (jStr "command" args) (jStr "script" args))
          output = jStr "output" details
          exitCode = jLookup "exitCode" details >>= jInt
          truncated = fromMaybe False (jBool =<< jLookup "truncated" details)
      in (view (BashKind command output exitCode cancelledFlag') "Bash" command CommandT)
          { tvCommand = Just command
          , tvMeta = ["timed out" | Just _ <- [jStrMaybe "note" details]]
          , tvBadges = ["truncated" | truncated]
          , tvExit = exitCode
          , tvPreview = Children
          }
      where
        cancelledFlag' = fromMaybe False (jBool =<< jLookup "cancelled" details)

    readHead =
      let path = jStr "path" args
          text = contentText details
          lang = jStrMaybe "lang" args
      in (view (ReadKind path text lang) "Read" path PathT)
          { tvLang = lang
          , tvHref = Just path
          , tvMeta = [show (length (lines text)) ++ " lines" | not (null text)]
          }

    editHead editTitle =
      let files = case jLookup "files" details >>= jArray of
            Just fs -> [(jStr "path" f, jStr "diff" f) | f <- fs]
            Nothing -> case jStrMaybe "diff" details of
              Just d -> [(jStr "path" args, d)]
              Nothing -> []
          stats = diffStats (concatMap snd files)
          title
            | Just _ <- jStrMaybe "new_path" args = "Move"
            | Nothing <- jStrMaybe "old_string" args, Nothing <- jStrMaybe "old_str" args = "Create"
            | otherwise = editTitle
          target = jStr "path" args ++ maybe "" (" → " ++) (jStrMaybe "new_path" args)
      in (view (EditKind files) title target (if null files then TextT else PathT))
          { tvMeta = stats
          , tvPreview = Lines 10
          }

    writeHead =
      let path = jStr "path" args
          text = contentText details
      in (view (WriteKind path text) "Write" path PathT)
          { tvMeta = [show (length (lines text)) ++ " lines" | not (null text)]
          , tvPreview = Lines 8
          }

    globHead =
      let pattern = jStr "pattern" args
          files = lines (contentText details)
      in (view (GlobKind pattern files) "Glob" pattern PatternT)
          { tvMeta = [show (length files) ++ " files" | not (null files)]
          , tvPreview = Lines 8
          }

    grepHead =
      let pattern = jStr "pattern" args
          matches = parseGrep (lines (contentText details))
      in (view (GrepKind pattern matches) "Grep" pattern PatternT)
          { tvMeta = [show (sum (map (length . snd) matches)) ++ " matches · " ++ show (length matches) ++ " files" | not (null matches)]
          , tvPreview = Lines 12
          }

    taskHead =
      let agents = case jLookup "agents" args >>= jArray of
            Just as ->
              [ AgentInfo (jStr "name" a) (jStr "task" a) (jStr "status" a)
              | a <- as
              ]
            Nothing -> [AgentInfo name (summarize 80 args) "unknown"]
      in (view (TaskKind agents) "Task" (show (length agents) ++ " agents") TextT)
          { tvPreview = PreviewNone
          }

    todoHead =
      let phases = case jLookup "phases" args >>= jArray of
            Just ps -> [decodePhase p | p <- ps]
            Nothing -> case jLookup "todos" args >>= jArray of
              Just ts -> [Phase "Todo" (map decodeTodo ts)]
              Nothing -> []
      in (view (TodoKind phases) "Todo" (todoSummary phases) TextT)
          { tvPreview = PreviewNone
          }

    mcpHead server tool =
      let result = contentText details
      in (view (McpKind server tool (summarize 160 args) result) (server ++ " · " ++ tool) (summarize 160 args) TextT)
          { tvPreview = Lines 4
          }

    defaultHead label =
      (view (DefaultKind label (summarize 160 args) (contentText details)) label (summarize 160 args) TextT)
          { tvPreview = Lines 4
          }

    otherHead label rawArgs rawDetails =
      (view (OtherKind rawDetails) label (summarize 160 rawArgs) TextT) { tvPreview = Lines 4 }

    decodePhase p = Phase (jStr "title" p) (map decodeTodo items)
      where
        items = fromMaybe [] (jLookup "items" p >>= jArray)

    decodeTodo t = ChecklistItem (firstNonEmpty (jStr "text" t) (jStr "content" t)) (itemStatusOf (jStr "status" t))

    itemStatusOf status = case status of
      "completed" -> ItemDone
      "done" -> ItemDone
      "in_progress" -> ItemActive
      "running" -> ItemActive
      _ -> ItemPending

    todoSummary phases =
      let items = concatMap (\(Phase _ is) -> is) phases
          done = length [() | ChecklistItem _ ItemDone <- items]
      in show done ++ "/" ++ show (length items)

    firstNonEmpty a b = case nonEmpty a of
      Just s -> s
      Nothing -> b

-- | Parse \"path:line:row\" grep output lines; lines that do not fit
-- are ignored.
parseGrep :: [String] -> [(String, [(Int, String)])]
parseGrep = foldr addMatch []
  where
    addMatch line acc = case breakOn ":" line of
      (path, ':' : rest) -> case breakOn ":" rest of
        (num, ':' : row) | all isDigit num, not (null num) ->
          prepend path (read num) row acc
        _ -> acc
      _ -> acc
    prepend path n row acc = case acc of
      ((p, rows) : more) | p == path -> (p, rows ++ [(n, row)]) : more
      _ -> (path, [(n, row)]) : acc

-- Body rendering -------------------------------------------------------------

-- | Render a card body per the presenter collapse rules.
toolBody :: ToolView -> [RenderBlock]
toolBody view_ = case tvKind view_ of
  BashKind command output exitCode cancelled ->
    [CodeBlock (Just "bash") command False]
      ++ [AnsiBlock output | not (null output)]
      ++ [Notice notice | Just notice <- [bashNotice exitCode cancelled]]
  ReadKind _ text lang ->
    [CodeBlock lang text True]
  EditKind files ->
    map (uncurry DiffBlock) files
  WriteKind _ text ->
    [CodeBlock Nothing text True]
  GlobKind pattern files ->
    if null files
      then [Notice ("no files matching " ++ pattern)]
      else [FileRows files]
  GrepKind _ matches ->
    concat
      [ [CodeBlock Nothing (unlines (map (\(n, row) -> show n ++ " " ++ row) rows)) True]
      | (_, rows) <- matches
      ]
  TaskKind agents ->
    map AgentRow agents
  TodoKind phases ->
    [ChecklistBlock phases]
  McpKind _ _ _ result -> case parseJson result of
    Right (JObj _) -> [JsonBlock result]
    Right (JArr _) -> [JsonBlock result]
    _ -> [AnsiBlock result]
  DefaultKind _ _ result ->
    if null result then [Notice "(no output)"] else [AnsiBlock result]
  OtherKind raw ->
    [JsonBlock (encodeJson raw)]
  where
    bashNotice exitCode cancelled
      | cancelled = Just "cancelled"
      | Just code <- exitCode, code /= 0 = Just ("exit " ++ show code)
      | otherwise = Nothing
