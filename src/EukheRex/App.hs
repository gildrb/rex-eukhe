module EukheRex.App
  ( App(..)
  , newApp
  , initialCommands
  , applyRpcFrame
  , handleKey
  , renderScreen
  , sidebarLines
  , isQuit
  ) where

import Data.Char (isSpace)
import Data.List (isPrefixOf, intercalate)
import Data.Maybe (fromMaybe, mapMaybe)

import EukheRex.Json
import EukheRex.Rpc
import EukheRex.Term

data Block = BText String | BThinking String
  deriving (Eq, Show)

data ToolStatus = TSPending | TSRunning | TSDone | TSError
  deriving (Eq, Show)

data Tool = Tool
  { toolId :: String
  , toolName :: String
  , toolArgs :: String
  , toolStatus :: ToolStatus
  , toolOutput :: String
  , toolError :: Bool
  } deriving (Eq, Show)

data Entry
  = EUser String
  | EAssistant [Block] Bool (Maybe String) Bool
  | ETool Tool
  | ENotice String
  deriving (Eq, Show)

data ModelChoice = ModelChoice
  { mcProvider :: String
  , mcId :: String
  , mcName :: String
  } deriving (Eq, Show)

data Overlay
  = OModel [ModelChoice] Int
  | OContext
  | OHelp
  deriving (Eq, Show)

data App = App
  { appRpc :: Rpc
  , appEntries :: [Entry]
  , appDraft :: String
  , appCursor :: Int
  , appHistory :: [String]
  , appHistoryPos :: Int
  , appModel :: String
  , appProvider :: String
  , appThinking :: String
  , appStreaming :: Bool
  , appSessionId :: String
  , appSessionName :: Maybe String
  , appContextTokens :: Double
  , appContextWindow :: Double
  , appCost :: Double
  , appInputTokens :: Double
  , appOutputTokens :: Double
  , appCwd :: String
  , appNote :: Maybe String
  , appOverlay :: Maybe Overlay
  , appScroll :: Int
  , appQuit :: Bool
  , appDirty :: Bool
  , appShowThinking :: Bool
  , appModels :: [ModelChoice]
  , appQueued :: Int
  }

newApp :: Rpc -> String -> App
newApp rpc cwd = App
  { appRpc = rpc
  , appEntries = []
  , appDraft = ""
  , appCursor = 0
  , appHistory = []
  , appHistoryPos = 0
  , appModel = "no model"
  , appProvider = ""
  , appThinking = ""
  , appStreaming = False
  , appSessionId = ""
  , appSessionName = Nothing
  , appContextTokens = 0
  , appContextWindow = 0
  , appCost = 0
  , appInputTokens = 0
  , appOutputTokens = 0
  , appCwd = cwd
  , appNote = Nothing
  , appOverlay = Nothing
  , appScroll = 0
  , appQuit = False
  , appDirty = True
  , appShowThinking = True
  , appModels = []
  , appQueued = 0
  }

isQuit :: App -> Bool
isQuit = appQuit

initialCommands :: Rpc -> IO ()
initialCommands rpc = do
  _ <- sendCommand rpc "get_state" []
  _ <- sendCommand rpc "get_messages" []
  _ <- sendCommand rpc "get_session_stats" []
  pure ()

applyRpcFrame :: App -> JValue -> IO App
applyRpcFrame app frame =
  case jLookup "type" frame >>= jString of
    Just "response" -> pure (applyResponse app frame)
    Just "_parse_error" -> pure app { appNote = Just ("protocol error: " ++ fromMaybe "?" (jLookup "text" frame >>= jString)) }
    Just "message_start" -> pure (applyMessageStart app frame)
    Just "message_update" -> pure (applyMessageUpdate app frame)
    Just "message_end" -> pure (applyMessageEnd app frame)
    Just "tool_execution_start" -> pure (applyToolStart app frame)
    Just "tool_execution_update" -> pure (applyToolUpdate app frame)
    Just "tool_execution_end" -> pure (applyToolEnd app frame)
    Just "agent_start" -> pure app { appStreaming = True, appDirty = True }
    Just "agent_end" -> pure app { appStreaming = False, appDirty = True }
    Just "turn_end" ->
      case jLookup "error" frame >>= jString of
        Just err -> pure (appendNotice app ("Error: " ++ err))
        Nothing -> pure app
    Just "session_info_changed" ->
      pure app
        { appSessionName = jLookup "name" frame >>= jString
        , appDirty = True
        }
    Just "thinking_level_changed" ->
      pure app { appThinking = fromMaybe (appThinking app) (jLookup "level" frame >>= jString), appDirty = True }
    Just "compaction_start" -> pure (appendNotice app "Compacting context…")
    Just "compaction_end" -> pure app { appDirty = True }
    Just "auto_retry_start" ->
      pure (attachNote app ("Retrying: " ++ fromMaybe "request failed" (jLookup "errorMessage" frame >>= jString)))
    Just "auto_retry_end" -> pure app { appDirty = True }
    _ -> pure app

applyResponse :: App -> JValue -> App
applyResponse app frame =
  case jLookup "command" frame >>= jString of
    Just "get_state" -> applyState app (fromMaybe JNull (jLookup "data" frame))
    Just "get_messages" -> applyMessages app (fromMaybe JNull (jLookup "data" frame))
    Just "get_session_stats" -> applyStats app (fromMaybe JNull (jLookup "data" frame))
    Just "get_available_models" -> applyModelsResponse app (fromMaybe JNull (jLookup "data" frame))
    Just "set_model" ->
      case jLookup "data" frame of
        Just model | jBool' (jLookup "success" frame) -> applyModelObject app model
        _ -> app { appNote = Just ("model change failed: " ++ fromMaybe "error" (jLookup "error" frame >>= jString)), appDirty = True }
    Just "prompt" ->
      if jBool' (jLookup "success" frame) then app else app { appNote = Just (fromMaybe "prompt failed" (jLookup "error" frame >>= jString)), appDirty = True }
    Just "compact" ->
      if jBool' (jLookup "success" frame) then app else app { appNote = Just (fromMaybe "compact failed" (jLookup "error" frame >>= jString)), appDirty = True }
    Just "new_session" ->
      if jBool' (jLookup "success" frame)
        then app { appEntries = [], appScroll = 0, appNote = Just "new session", appDirty = True }
        else app { appNote = Just (fromMaybe "new session failed" (jLookup "error" frame >>= jString)), appDirty = True }
    _ -> app

jBool' :: Maybe JValue -> Bool
jBool' (Just (JBool True)) = True
jBool' _ = False

applyState :: App -> JValue -> App
applyState app dataVal =
  let model = jLookup "model" dataVal
      modelName = fromMaybe (appModel app) (model >>= jLookup "name" >>= jString)
      provider = fromMaybe (appProvider app) (model >>= jLookup "provider" >>= jString)
      thinking = fromMaybe (appThinking app) (jLookup "thinkingLevel" dataVal >>= jString)
      streaming = jBool' (jLookup "isStreaming" dataVal)
      sid = fromMaybe (appSessionId app) (jLookup "sessionId" dataVal >>= jString)
      name = jLookup "sessionName" dataVal >>= jString
      actions = jLookup "sessionActions" dataVal
      queued = maybe 0 (fromMaybe 0 . jInt) (actions >>= jLookup "queuedCount")
  in app
      { appModel = modelName
      , appProvider = provider
      , appThinking = thinking
      , appStreaming = streaming
      , appSessionId = sid
      , appSessionName = name
      , appQueued = queued
      , appDirty = True
      }

applyModelObject :: App -> JValue -> App
applyModelObject app model =
  app
    { appModel = fromMaybe (appModel app) (jLookup "name" model >>= jString)
    , appProvider = fromMaybe (appProvider app) (jLookup "provider" model >>= jString)
    , appNote = Just "model updated"
    , appDirty = True
    }

applyMessages :: App -> JValue -> App
applyMessages app dataVal =
  let messages = fromMaybe [] (jLookup "messages" dataVal >>= jArray)
  in app { appEntries = parseMessages messages, appScroll = 0, appDirty = True }

parseMessages :: [JValue] -> [Entry]
parseMessages = concatMap parseMessage
  where
    parseMessage m =
      case jLookup "role" m >>= jString of
        Just "user" -> [EUser (userText (fromMaybe JNull (jLookup "content" m)))]
        Just "assistant" -> [EAssistant (assistantBlocks (fromMaybe JNull (jLookup "content" m))) False (jLookup "errorMessage" m >>= jString) False]
        Just "toolResult" ->
          let tid = fromMaybe "" (jLookup "toolCallId" m >>= jString)
              out = extractOutput (fromMaybe JNull (jLookup "content" m))
              err = jBool' (jLookup "isError" m)
          in [ETool (Tool tid (fromMaybe "tool" (jLookup "toolName" m >>= jString)) "" (if err then TSError else TSDone) out err)]
        Just other -> [ENotice ("message: " ++ other)]
        Nothing -> []

userText :: JValue -> String
userText (JStr s) = s
userText (JArr blocks) = intercalate "\n" (mapMaybe blockText blocks)
userText _ = ""

blockText :: JValue -> Maybe String
blockText b =
  case jLookup "type" b >>= jString of
    Just "text" -> jLookup "text" b >>= jString
    Just "thinking" -> jLookup "thinking" b >>= jString
    _ -> Nothing

assistantBlocks :: JValue -> [Block]
assistantBlocks (JStr s) = [BText s]
assistantBlocks (JArr blocks) = mapMaybe toBlock blocks
assistantBlocks _ = []

toBlock :: JValue -> Maybe Block
toBlock b =
  case jLookup "type" b >>= jString of
    Just "text" -> BText <$> (jLookup "text" b >>= jString)
    Just "thinking" -> BThinking <$> (jLookup "thinking" b >>= jString)
    Just "reasoning" -> BThinking <$> (jLookup "text" b >>= jString)
    _ -> Nothing

extractOutput :: JValue -> String
extractOutput (JStr s) = s
extractOutput (JArr blocks) = intercalate "\n" (mapMaybe blockText blocks)
extractOutput _ = ""

applyStats :: App -> JValue -> App
applyStats app dataVal =
  let ctx = jLookup "contextUsage" dataVal
      tok = fromMaybe 0 (ctx >>= jLookup "tokens" >>= jNumber)
      win = fromMaybe 0 (ctx >>= jLookup "contextWindow" >>= jNumber)
      cost = fromMaybe 0 (jLookup "cost" dataVal >>= jNumber)
      toks = jLookup "tokens" dataVal
      inp = fromMaybe 0 (toks >>= jLookup "input" >>= jNumber)
      outp = fromMaybe 0 (toks >>= jLookup "output" >>= jNumber)
  in app
      { appContextTokens = tok
      , appContextWindow = win
      , appCost = cost
      , appInputTokens = inp
      , appOutputTokens = outp
      , appDirty = True
      }

applyModelsResponse :: App -> JValue -> App
applyModelsResponse app dataVal =
  let models = parseModelChoices (fromMaybe [] (jLookup "models" dataVal >>= jArray))
  in app
      { appModels = models
      , appOverlay = Just (OModel models 0)
      , appNote = Nothing
      , appDirty = True
      }

parseModelChoices :: [JValue] -> [ModelChoice]
parseModelChoices = mapMaybe toChoice
  where
    toChoice m = do
      provider <- jLookup "provider" m >>= jString
      mid <- jLookup "id" m >>= jString
      let name = fromMaybe mid (jLookup "name" m >>= jString)
      pure (ModelChoice provider mid name)

applyMessageStart :: App -> JValue -> App
applyMessageStart app frame =
  case jLookup "message" frame of
    Just m ->
      case jLookup "role" m >>= jString of
        Just "user" -> app { appEntries = appEntries app ++ [EUser (userText (fromMaybe JNull (jLookup "content" m)))], appDirty = True, appScroll = 0 }
        Just "assistant" -> app { appEntries = appEntries app ++ [EAssistant (assistantBlocks (fromMaybe JNull (jLookup "content" m))) True Nothing False], appDirty = True, appScroll = 0 }
        Just "toolResult" -> applyToolResultMessage app m
        _ -> app
    Nothing -> app

applyMessageUpdate :: App -> JValue -> App
applyMessageUpdate app frame =
  case jLookup "message" frame of
    Just m ->
      case jLookup "role" m >>= jString of
        Just "assistant" ->
          let blocks = assistantBlocks (fromMaybe JNull (jLookup "content" m))
              err = jLookup "errorMessage" m >>= jString
          in app { appEntries = replaceStreamingAssistant (appEntries app) blocks err, appDirty = True }
        _ -> app
    Nothing -> app

applyMessageEnd :: App -> JValue -> App
applyMessageEnd app frame =
  case jLookup "message" frame of
    Just m ->
      case jLookup "role" m >>= jString of
        Just "assistant" ->
          let blocks = assistantBlocks (fromMaybe JNull (jLookup "content" m))
              err = jLookup "errorMessage" m >>= jString
              aborted = (jLookup "stopReason" m >>= jString) == Just "aborted"
          in app { appEntries = finishStreamingAssistant (appEntries app) blocks err aborted, appDirty = True }
        Just "user" ->
          if any isUserEntry (appEntries app)
            then app
            else app { appEntries = appEntries app ++ [EUser (userText (fromMaybe JNull (jLookup "content" m)))], appDirty = True }
        Just "toolResult" -> applyToolResultMessage app m
        _ -> app
    Nothing -> app
  where
    isUserEntry (EUser _) = True
    isUserEntry _ = False

applyToolResultMessage :: App -> JValue -> App
applyToolResultMessage app m =
  let tid = fromMaybe "" (jLookup "toolCallId" m >>= jString)
      out = extractOutput (fromMaybe JNull (jLookup "content" m))
      err = jBool' (jLookup "isError" m)
      status = if err then TSError else TSDone
      entries = if tid == ""
        then appEntries app ++ [ETool (Tool "" "tool" "" status out err)]
        else updateTool (appEntries app) tid (\t -> t { toolOutput = out, toolStatus = status, toolError = err })
  in app { appEntries = entries, appDirty = True }

replaceStreamingAssistant :: [Entry] -> [Block] -> Maybe String -> [Entry]
replaceStreamingAssistant entries blocks err = reverse (go (reverse entries))
  where
    go [] = []
    go (EAssistant _ True _ _ : rest) = EAssistant blocks True err False : rest
    go (e : rest) = e : go rest

finishStreamingAssistant :: [Entry] -> [Block] -> Maybe String -> Bool -> [Entry]
finishStreamingAssistant entries blocks err aborted = reverse (go (reverse entries))
  where
    go [] = [EAssistant blocks False err aborted]
    go (EAssistant _ True _ _ : rest) = EAssistant blocks False err aborted : rest
    go (e : rest) = e : go rest

applyToolStart :: App -> JValue -> App
applyToolStart app frame =
  let tid = fromMaybe "" (jLookup "toolCallId" frame >>= jString)
      name = fromMaybe "tool" (jLookup "toolName" frame >>= jString)
      args = maybe "" summarizeArgs (jLookup "args" frame)
      tool = Tool tid name args TSRunning "" False
  in app { appEntries = appEntries app ++ [ETool tool], appDirty = True, appScroll = 0 }

applyToolUpdate :: App -> JValue -> App
applyToolUpdate app frame =
  let tid = fromMaybe "" (jLookup "toolCallId" frame >>= jString)
      out = maybe (toolOutputOf app tid) summarizeResult (jLookup "partialResult" frame)
  in app { appEntries = updateTool (appEntries app) tid (\t -> t { toolOutput = out }), appDirty = True }

applyToolEnd :: App -> JValue -> App
applyToolEnd app frame =
  let tid = fromMaybe "" (jLookup "toolCallId" frame >>= jString)
      err = jBool' (jLookup "isError" frame)
      out = maybe "" summarizeResult (jLookup "result" frame)
      status = if err then TSError else TSDone
  in app { appEntries = updateTool (appEntries app) tid (\t -> t { toolOutput = out, toolStatus = status, toolError = err }), appDirty = True }

summarizeResult :: JValue -> String
summarizeResult r =
  case jLookup "content" r of
    Just c -> extractOutput c
    Nothing -> extractOutput r

summarizeArgs :: JValue -> String
summarizeArgs args =
  chooseFirst
    [ jLookup "command" args >>= jString
    , jLookup "path" args >>= jString
    , jLookup "file_path" args >>= jString
    , jLookup "pattern" args >>= jString
    , jLookup "query" args >>= jString
    ]
  where
    chooseFirst xs = fromMaybe (clip 80 (compact (encodeJson args))) (firstJust xs)
    firstJust [] = Nothing
    firstJust (Just x : _) = Just (clip 100 x)
    firstJust (Nothing : rest) = firstJust rest

toolOutputOf :: App -> String -> String
toolOutputOf app tid =
  case findTool tid (appEntries app) of
    Just t -> toolOutput t
    Nothing -> ""

updateTool :: [Entry] -> String -> (Tool -> Tool) -> [Entry]
updateTool entries tid f = map update entries
  where
    update (ETool t) | toolId t == tid = ETool (f t)
    update e = e

findTool :: String -> [Entry] -> Maybe Tool
findTool tid entries = case mapMaybe unwrap entries of
  (t : _) -> Just t
  [] -> Nothing
  where
    unwrap (ETool t) | toolId t == tid = Just t
    unwrap _ = Nothing

appendNotice :: App -> String -> App
appendNotice app text = app { appEntries = appEntries app ++ [ENotice text], appDirty = True, appScroll = 0 }

attachNote :: App -> String -> App
attachNote app note = app { appNote = Just note, appDirty = True }

handleKey :: App -> Key -> IO App
handleKey app key =
  case appOverlay app of
    Just overlay -> handleOverlayKey app overlay key
    Nothing -> handleMainKey app key

handleOverlayKey :: App -> Overlay -> Key -> IO App
handleOverlayKey app overlay key =
  case (overlay, key) of
    (_, KEsc) -> pure app { appOverlay = Nothing, appDirty = True }
    (OModel models idx, KUp) -> pure app { appOverlay = Just (OModel models (max 0 (idx - 1))), appDirty = True }
    (OModel models idx, KDown) -> pure app { appOverlay = Just (OModel models (min (length models - 1) (idx + 1))), appDirty = True }
    (OModel models idx, KEnter) ->
      case drop idx models of
        (choice : _) -> do
          _ <- sendCommand (appRpc app) "set_model" [("provider", JStr (mcProvider choice)), ("modelId", JStr (mcId choice))]
          pure app { appOverlay = Nothing, appModel = mcName choice, appProvider = mcProvider choice, appDirty = True, appNote = Just ("switching to " ++ mcName choice) }
        [] -> pure app { appOverlay = Nothing, appDirty = True }
    (_, KCtrl 'c') -> pure app { appOverlay = Nothing, appDirty = True }
    _ -> pure app

handleMainKey :: App -> Key -> IO App
handleMainKey app key =
  case key of
    KChar c -> pure (insertDraft app c)
    KEnter -> submitDraft app
    KTab -> pure (insertDraft app ' ')
    KBackspace -> pure (backspace app)
    KDelete -> pure (deleteForward app)
    KLeft -> pure (moveCursor app (-1))
    KRight -> pure (moveCursor app 1)
    KHome -> pure (moveCursorToLine app True)
    KEnd -> pure (moveCursorToLine app False)
    KUp -> pure (historyPrev app)
    KDown -> pure (historyNext app)
    KPageUp -> pure app { appScroll = appScroll app + 10, appDirty = True }
    KPageDown -> pure app { appScroll = max 0 (appScroll app - 10), appDirty = True }
    KEsc -> pure app { appDraft = "", appCursor = 0, appNote = Nothing, appDirty = True }
    KPaste text -> pure (insertText app text)
    KCtrl 'c' -> do
      if appStreaming app
        then do
          _ <- sendCommand (appRpc app) "abort" []
          pure app { appNote = Just "aborting…", appDirty = True }
        else pure app { appQuit = True }
    KCtrl 'd' -> pure app { appQuit = null (appDraft app) }
    KCtrl 'l' -> pure app { appDirty = True }
    KCtrl 'a' -> pure app { appCursor = 0, appDirty = True }
    KCtrl 'e' -> pure app { appCursor = length (appDraft app), appDirty = True }
    KCtrl 'u' -> pure app { appDraft = drop (appCursor app) (appDraft app), appCursor = 0, appDirty = True }
    KCtrl 'k' -> pure app { appDraft = take (appCursor app) (appDraft app), appDirty = True }
    KCtrl 'j' -> pure (insertCharAt app '\n')
    KCtrl 'o' -> pure app { appShowThinking = not (appShowThinking app), appDirty = True }
    KCtrl 'w' -> pure (deleteWord app)
    _ -> pure app

insertDraft :: App -> Char -> App
insertDraft app c = insertCharAt app c

insertCharAt :: App -> Char -> App
insertCharAt app c =
  let (before, after) = splitAt (appCursor app) (appDraft app)
      draft' = before ++ [c] ++ after
  in app { appDraft = draft', appCursor = appCursor app + 1, appDirty = True }

insertText :: App -> String -> App
insertText app text =
  let (before, after) = splitAt (appCursor app) (appDraft app)
  in app { appDraft = before ++ text ++ after, appCursor = appCursor app + length text, appDirty = True }

backspace :: App -> App
backspace app
  | appCursor app <= 0 = app
  | otherwise =
      let (before, after) = splitAt (appCursor app) (appDraft app)
          before' = init before
      in app { appDraft = before' ++ after, appCursor = appCursor app - 1, appDirty = True }

deleteForward :: App -> App
deleteForward app
  | appCursor app >= length (appDraft app) = app
  | otherwise =
      let (before, after) = splitAt (appCursor app) (appDraft app)
      in app { appDraft = before ++ drop 1 after, appDirty = True }

deleteWord :: App -> App
deleteWord app =
  let (before, after) = splitAt (appCursor app) (appDraft app)
      trimmed = reverse (dropWhile isSpace (reverse before))
      before' = reverse (dropWhile (not . isSpace) trimmed)
      removed = length before - length before'
  in app { appDraft = before' ++ after, appCursor = max 0 (appCursor app - removed), appDirty = True }

moveCursor :: App -> Int -> App
moveCursor app delta =
  app { appCursor = max 0 (min (length (appDraft app)) (appCursor app + delta)), appDirty = True }

moveCursorToLine :: App -> Bool -> App
moveCursorToLine app toStart =
  let (before, _) = splitAt (appCursor app) (appDraft app)
      lineStart = case elemIndicesFromEnd '\n' before of
        (idx : _) -> idx + 1
        [] -> 0
      lineEnd = case elemIndices '\n' (drop (appCursor app) (appDraft app)) of
        (idx : _) -> appCursor app + idx
        [] -> length (appDraft app)
  in app { appCursor = if toStart then lineStart else lineEnd, appDirty = True }

elemIndices :: Char -> String -> [Int]
elemIndices c s = [i | (i, ch) <- zip [0 ..] s, ch == c]

elemIndicesFromEnd :: Char -> String -> [Int]
elemIndicesFromEnd c s = reverse (elemIndices c s)

historyPrev :: App -> App
historyPrev app =
  let hist = reverse (appHistory app)
      pos = min (length hist - 1) (appHistoryPos app)
  in if null hist || pos < 0
       then app
       else let draft = hist !! pos
            in app { appDraft = draft, appCursor = length draft, appHistoryPos = min (length hist) (pos + 1), appDirty = True }

historyNext :: App -> App
historyNext app =
  if appHistoryPos app <= 0
    then app
    else app { appDraft = "", appCursor = 0, appHistoryPos = 0, appDirty = True }

submitDraft :: App -> IO App
submitDraft app =
  let text = appDraft app
  in if all isSpace text
       then pure app
       else
         let app1 = app { appDraft = "", appCursor = 0, appHistory = text : appHistory app, appHistoryPos = 0, appDirty = True }
         in if "/" `isPrefixOf` text
              then handleSlash app1 text
              else do
                let behavior = if appStreaming app then "steer" else "followUp"
                _ <- sendCommand (appRpc app) "prompt" [("message", JStr text), ("streamingBehavior", JStr behavior)]
                pure app1

handleSlash :: App -> String -> IO App
handleSlash app text =
  case words (drop 1 text) of
    ("model" : _) -> do
      _ <- sendCommand (appRpc app) "get_available_models" []
      pure app { appOverlay = Just (OModel [] 0), appNote = Just "loading models…" }
    ("context" : _) -> pure app { appOverlay = Just OContext }
    ("help" : _) -> pure app { appOverlay = Just OHelp }
    ("new" : _) -> do
      _ <- sendCommand (appRpc app) "new_session" []
      pure app { appNote = Just "starting new session…" }
    ("compact" : _) -> do
      _ <- sendCommand (appRpc app) "compact" []
      pure app { appNote = Just "compacting…" }
    ("clear" : _) -> pure app { appEntries = [], appScroll = 0 }
    ("quit" : _) -> pure app { appQuit = True }
    ("thinking" : _) -> pure app { appNote = Just ("thinking: " ++ appThinking app) }
    _ -> do
      _ <- sendCommand (appRpc app) "prompt" [("message", JStr text)]
      pure app

renderScreen :: App -> Size -> Bool -> [String]
renderScreen app size externalSidebar =
  let rows = sizeRows size
      cols = sizeCols size
      (sideWidth, mainWidth) =
        if externalSidebar || cols < 90
          then (0, cols)
          else (28, cols - 29)
      mainLines = renderMain app mainWidth rows
      side = if sideWidth > 0 then sidebarLines app (sideWidth - 1) rows else []
      combined =
        if sideWidth > 0
          then zipWith (\s m -> padTo sideWidth s ++ styleDim "│" ++ padTo mainWidth m) side mainLines
          else mainLines
  in take rows (map (padTo cols) (combined ++ repeat (replicate cols ' ')))

sidebarLines :: App -> Int -> Int -> [String]
sidebarLines app width height =
  let w = max 10 width
      ctxPct = if appContextWindow app <= 0 then 0 else (appContextTokens app / appContextWindow app) * 100
      meterWidth = max 4 (w - 4)
      filled = min meterWidth (round (ctxPct / 100 * fromIntegral meterWidth :: Double))
      meter = styleAccent (replicate filled '█') ++ styleDim (replicate (meterWidth - filled) '░')
      modelLine = wrapPlain w (appModel app)
      prov = if null (appProvider app) then "" else "provider  " ++ styleDim (appProvider app)
      thinking = "thinking  " ++ styleAccent (appThinking app)
      session = "session   " ++ styleDim (fromMaybe "unnamed" (appSessionName app))
      cwdLines = wrapPlain w (appCwd app)
      tokLine = "context   " ++ fmtCount (round (appContextTokens app)) ++ " / " ++ fmtCount (round (appContextWindow app)) ++ " · " ++ printf1 ctxPct ++ "%"
      costLine = "cost      $" ++ printf2 (appCost app)
      ioLine = "tokens    in " ++ fmtCount (round (appInputTokens app)) ++ " · out " ++ fmtCount (round (appOutputTokens app))
      queued = if appQueued app > 0 then ["queued    " ++ styleWarning (show (appQueued app))] else []
      content =
        [ styleTitle " EUKHE"
        , ""
        , styleDim " model" ] ++ map ((" " ++) . styleBold) modelLine ++
        [ " " ++ styleDim prov
        , " " ++ styleDim thinking
        , " " ++ styleDim session
        , ""
        , " " ++ styleDim " context"
        , " " ++ meter
        , " " ++ styleDim tokLine
        , " " ++ styleDim ioLine
        , " " ++ styleDim costLine
        , ""
        , " " ++ styleDim " workspace"
        ] ++ map ((" " ++) . styleDim) cwdLines ++
        [""] ++ map (" " ++) queued ++
        [ ""
        , styleDim " keys"
        , styleDim " Enter     send"
        , styleDim " Ctrl+J    newline"
        , styleDim " Ctrl+O    thinking"
        , styleDim " Ctrl+C    abort"
        , styleDim " Ctrl+D    quit"
        , styleDim " /model    pick model"
        , styleDim " /context  context"
        , styleDim " /help     commands"
        ]
      padded = map (clipAnsi w . padTo w) content
  in take height (padded ++ repeat (replicate w ' '))

renderMain :: App -> Int -> Int -> [String]
renderMain app width height =
  let header = renderHeader app width
      sep = styleDim (replicate width '─')
      composerRows = composerHeight app width
      transcriptHeight = max 1 (height - 3 - composerRows)
      transcript = renderTranscript app width transcriptHeight
      composer = renderComposer app width
      overlayLines = case appOverlay app of
        Nothing -> []
        Just overlay -> renderOverlay app overlay width transcriptHeight
      withOverlay =
        if null overlayLines
          then transcript
          else overlayLines ++ drop (length overlayLines) transcript
      status = renderStatus app width
  in header : sep : take transcriptHeight withOverlay ++ composer ++ [status]

composerHeight :: App -> Int -> Int
composerHeight app width =
  let bannerLines = if appStreaming app then 1 else 0
      draftLines = max 1 (length (wrapPlain (max 10 (width - 4)) (appDraft app)))
      noteLines = case appNote app of
        Just _ -> 1
        Nothing -> 0
  in bannerLines + draftLines + noteLines + 3

renderHeader :: App -> Int -> String
renderHeader app width =
  let left = styleTitle " Eukhe" ++ styleDim "  " ++ styleBold (appModel app)
      think = if null (appThinking app) then "" else styleDim (" · " ++ appThinking app)
      sess = maybe "" (\n -> styleDim (" · " ++ n)) (appSessionName app)
      right = if appStreaming app then styleAccent "● working " else styleDim "○ idle "
      base = clipAnsi (max 10 (width - length (stripAnsi right) - length (stripAnsi left) - 1)) (left ++ think ++ sess)
      gap = max 1 (width - length (stripAnsi base) - length (stripAnsi right))
  in clipAnsi width (base ++ replicate gap ' ' ++ right)

renderTranscript :: App -> Int -> Int -> [String]
renderTranscript app width height =
  let linesAll = concatMap (renderEntry app width) (appEntries app)
      total = length linesAll
      maxScroll = max 0 (total - height)
      scroll = min maxScroll (appScroll app)
      end = total - scroll
      start = max 0 (end - height)
      visible = slice start height linesAll
  in if null linesAll
       then [ "", styleDim "  Start a conversation with Eukhe." ]
       else map (padTo width) visible

slice :: Int -> Int -> [a] -> [a]
slice start count = take count . drop start

renderEntry :: App -> Int -> Entry -> [String]
renderEntry app width entry =
  case entry of
    EUser text ->
      styleUser "  You" :
      map ("  " ++) (renderMarkdown (width - 4) text) ++ [""]
    EAssistant blocks streaming err aborted ->
      let showBlocks = filter (includeBlock app) blocks
          body = concatMap (renderBlock width streaming) showBlocks
          errLines = maybe [] (\e -> [styleError ("  " ++ e)]) err
          abortLine = if aborted then [styleWarning "  (interrupted)"] else []
          streamingTail = if streaming then [styleAccent "  ▍ streaming…"] else []
      in styleAccent "  Eukhe" : body ++ errLines ++ abortLine ++ streamingTail ++ [""]
    ETool tool ->
      let status = case toolStatus tool of
            TSPending -> styleDim "○"
            TSRunning -> styleAccent "◐"
            TSDone -> styleSuccess "●"
            TSError -> styleError "✗"
          title = styleBold (toolName tool)
          arg = if null (toolArgs tool) then "" else styleDim (" " ++ clip 72 (toolArgs tool))
          headLine = "  " ++ status ++ " " ++ title ++ arg
          outLines = if null (toolOutput tool)
                       then []
                       else map ("    " ++) (take 6 (wrapPlain (width - 6) (toolOutput tool)))
      in headLine : outLines ++ [""]
    ENotice text ->
      [ styleDim ("  · " ++ clip (max 10 (width - 4)) text) , "" ]

includeBlock :: App -> Block -> Bool
includeBlock app (BThinking _) = appShowThinking app
includeBlock _ _ = True

renderBlock :: Int -> Bool -> Block -> [String]
renderBlock width streaming block =
  case block of
    BThinking text ->
      let wrapped = wrapPlain (width - 4) text
      in map (\l -> styleDim ("  Thinking · " ++ l)) (take 6 wrapped)
    BText text ->
      if all isSpace text
        then []
        else map ("  " ++) (inlineStyled (width - 4) text) ++ (if streaming then [] else [])

renderMarkdown :: Int -> String -> [String]
renderMarkdown width text = inlineStyled width text

inlineStyled :: Int -> String -> [String]
inlineStyled width text =
  let cleaned = stripMarkdown text
      paragraphs = splitLines cleaned
  in concatMap (styleParagraph width) paragraphs

stripMarkdown :: String -> String
stripMarkdown = goOff
  where
    goOff [] = []
    goOff ('`' : '`' : '`' : rest) =
      let (_, after) = breakOn "\n" (dropWhile (/= '\n') rest)
      in goOff (drop 1 after)
    goOff ('#' : rest) = goOff rest
    goOff ('*' : '*' : rest) = goOff rest
    goOff ('`' : rest) = goOff rest
    goOff ('_' : '_' : rest) = goOff rest
    goOff (c : rest) = c : goOff rest

breakOn :: String -> String -> (String, String)
breakOn needle hay = go [] hay
  where
    go acc [] = (reverse acc, [])
    go acc rest@(c : cs)
      | needle `isPrefixOf` rest = (reverse acc, drop (length needle) rest)
      | otherwise = go (c : acc) cs

splitLines :: String -> [String]
splitLines [] = [""]
splitLines s =
  let (line, rest) = break (== '\n') s
  in case rest of
       [] -> [line]
       (_ : tl) -> line : splitLines tl

styleParagraph :: Int -> String -> [String]
styleParagraph width line =
  let trimmed = trim line
  in if null trimmed then []
     else if "#" `isPrefixOf` trim (line) && not (null trimmed)
       then map (styleBold . styleAccent) (wrapPlain width trimmed)
       else wrapPlain width trimmed

composerLines :: App -> Int -> [String]
composerLines app width =
  let inner = max 10 (width - 4)
      before = take (appCursor app) (appDraft app)
      after = drop (appCursor app) (appDraft app)
      withCaret = if null after then before ++ "▌" else before ++ "▌" ++ after
      wrapped = wrapPlain inner withCaret
      styledLines = map (styleDraft) wrapped
      burst = if appStreaming app
                then [ styleWarning "  working… type to steer, Ctrl+C to abort" ]
                else []
      note = maybe [] (\n -> [ styleDim ("  " ++ clip (max 10 (width - 4)) n) ]) (appNote app)
  in burst ++ [ styleDim "  ┌" ++ replicate (max 4 (width - 5)) '─' ] ++
     map (\l -> styleDim "  │ " ++ l) styledLines ++
     [ styleDim "  └" ++ replicate (max 4 (width - 5)) '─' ] ++ note ++
     [ styleDim "  Enter send · Ctrl+J newline · Ctrl+O thinking · /help commands · PgUp/PgDn scroll" ]

styleDraft :: String -> String
styleDraft l = l

renderComposer :: App -> Int -> [String]
renderComposer app width = composerLines app width

renderOverlay :: App -> Overlay -> Int -> Int -> [String]
renderOverlay app overlay width height =
  let boxWidth = min (width - 4) 66
      title = case overlay of
        OModel _ _ -> "Select model"
        OContext -> "Context"
        OHelp -> "Commands"
      body = case overlay of
        OModel models idx ->
          if null models
            then [ styleDim "Loading models…" ]
            else map (\(i, m) -> (if i == idx then styleAccent "› " else "  ") ++ styleBold (mcName m) ++ styleDim ("  " ++ mcProvider m ++ "/" ++ mcId m)) (zip [0 ..] models)
        OContext -> contextBody app
        OHelp -> helpBody
      boxHeight = min (height - 2) (max 6 (length body + 2))
      visible = take (boxHeight - 2) body
      borderTop = "┌─ " ++ styleBold title ++ " " ++ replicate (max 0 (boxWidth - length title - 6)) '─' ++ "┐"
      borderBottom = "└" ++ replicate (boxWidth - 2) '─' ++ "┘"
      innerLines = map (\l -> "│ " ++ padTo (boxWidth - 4) (clipAnsi (boxWidth - 4) l) ++ " │") visible
      blank = "│ " ++ replicate (boxWidth - 4) ' ' ++ " │"
      paddedBody = innerLines ++ replicate (max 0 (boxHeight - 2 - length innerLines)) blank
      box = borderTop : paddedBody ++ [borderBottom]
      leftPad = replicate (max 0 ((width - boxWidth) `div` 2)) ' '
      topPad = replicate (max 0 ((height - length box) `div` 2)) ""
  in topPad ++ map (leftPad ++) box

contextBody :: App -> [String]
contextBody app =
  let pct = if appContextWindow app <= 0 then 0 else appContextTokens app / appContextWindow app * 100
  in [ "Model       " ++ appModel app
     , "Provider    " ++ appProvider app
     , "Thinking    " ++ appThinking app
     , "Session     " ++ fromMaybe "unnamed" (appSessionName app) ++ "  " ++ appSessionId app
     , "Context     " ++ fmtCount (round (appContextTokens app)) ++ " / " ++ fmtCount (round (appContextWindow app)) ++ "  (" ++ printf1 pct ++ "%)"
     , "Tokens      input " ++ fmtCount (round (appInputTokens app)) ++ " · output " ++ fmtCount (round (appOutputTokens app))
     , "Cost        $" ++ printf2 (appCost app)
     , "Workspace   " ++ appCwd app
     , ""
     , styleDim "Esc closes"
     ]

helpBody :: [String]
helpBody =
  [ "/model      pick a model"
  , "/context    show context usage"
  , "/new        start a new session"
  , "/compact    compact the conversation"
  , "/clear      clear the local transcript"
  , "/help       this help"
  , "/quit       exit"
  , ""
  , "Keys: Enter send, Ctrl+J newline, Ctrl+O thinking,"
  , "      PgUp/PgDn scroll, Ctrl+C abort, Ctrl+D quit"
  ]

renderStatus :: App -> Int -> String
renderStatus app width =
  let left = styleDim " " ++ styleAccent "Eukhe" ++ styleDim "  " ++ fromMaybe "" (fmap (\n -> clip 40 n ++ "  ") (appSessionName app))
      right = if appStreaming app then styleAccent "streaming " else styleSuccess "ready "
  in padTo width (clipAnsi (max 10 (width - length (stripAnsi right))) left ++ right)

styleTitle, styleBold, styleDim, styleAccent, styleUser, styleSuccess, styleWarning, styleError :: String -> String
styleTitle s = "\ESC[1;36m" ++ s ++ "\ESC[0m"
styleBold s = "\ESC[1m" ++ s ++ "\ESC[0m"
styleDim s = "\ESC[2;90m" ++ s ++ "\ESC[0m"
styleAccent s = "\ESC[36m" ++ s ++ "\ESC[0m"
styleUser s = "\ESC[35m" ++ s ++ "\ESC[0m"
styleSuccess s = "\ESC[32m" ++ s ++ "\ESC[0m"
styleWarning s = "\ESC[33m" ++ s ++ "\ESC[0m"
styleError s = "\ESC[31m" ++ s ++ "\ESC[0m"

stripAnsi :: String -> String
stripAnsi [] = []
stripAnsi ('\ESC' : '[' : rest) = stripAnsi (dropWhile (/= 'm') (drop 1 rest))
stripAnsi (c : rest) = c : stripAnsi rest

clipAnsi :: Int -> String -> String
clipAnsi width s
  | width <= 0 = ""
  | otherwise = go 0 s
  where
    go _ [] = []
    go used ('\ESC' : '[' : rest) =
      let (_, after) = break (== 'm') rest
      in "\ESC[" ++ takeWhile (/= 'm') rest ++ "m" ++ go used (drop 1 after)
    go used (c : rest)
      | used >= width = []
      | otherwise = c : go (used + 1) rest

padTo :: Int -> String -> String
padTo width s =
  let n = width - length (stripAnsi s)
  in if n <= 0 then clipAnsi width s else s ++ replicate n ' '

wrapPlain :: Int -> String -> [String]
wrapPlain width text
  | width <= 1 = [text]
  | otherwise = concatMap (wrapLine width) (splitLines text)
  where
    wrapLine w line
      | null line = [""]
      | otherwise = go w line
    go w remaining =
      let (chunk, rest) = takeUpTo w remaining
      in if null rest
           then [chunk]
           else chunk : go w (dropWhile (== ' ') rest)

takeUpTo :: Int -> String -> (String, String)
takeUpTo width s =
  if length s <= width
    then (s, "")
    else
      let prefix = take width s
          rest = drop width s
      in case break (== ' ') (reverse prefix) of
           (tailRev, ' ' : _) | not (null tailRev) ->
             (reverse tailRev, dropWhile (== ' ') (drop (length tailRev + 1) s))
           _ -> (prefix, rest)

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

clip :: Int -> String -> String
clip n s = if length s <= n then s else take (max 0 (n - 1)) s ++ "…"

fmtCount :: Int -> String
fmtCount n
  | n >= 1000000000 = printf1 (fromIntegral n / 1000000000 :: Double) ++ "B"
  | n >= 1000000 = printf1 (fromIntegral n / 1000000 :: Double) ++ "M"
  | n >= 1000 = printf1 (fromIntegral n / 1000 :: Double) ++ "K"
  | otherwise = show n

printf1 :: Double -> String
printf1 x = let s = show (fromIntegral (round (x * 10) :: Int) / 10 :: Double) in if ".0" `isSuffixOf` s then take (length s - 2) s else s

printf2 :: Double -> String
printf2 x =
  let n = round (x * 100) :: Int
      whole = n `div` 100
      frac = abs (n `mod` 100)
      pad2 = if frac < 10 then "0" ++ show frac else show frac
  in show whole ++ "." ++ pad2

isSuffixOf :: String -> String -> Bool
isSuffixOf suffix s = reverse suffix `isPrefixOf` reverse s

compact :: String -> String
compact = map (\c -> if c == '\n' then ' ' else c)
