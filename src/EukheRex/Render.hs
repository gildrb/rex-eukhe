module EukheRex.Render
  ( renderScreen
  , sidebarLines
  ) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, isSuffixOf)
import Data.Maybe (fromMaybe)
import Text.Printf (printf)

import EukheRex.Model
import EukheRex.Term (Size(..))

data Style
  = STitle
  | SBold
  | SDim
  | SAccent
  | SUser
  | SSuccess
  | SWarning
  | SError

paint :: Style -> String -> String
paint style text = ansi style ++ text ++ "\ESC[0m"
  where
    ansi STitle = "\ESC[1;36m"
    ansi SBold = "\ESC[1m"
    ansi SDim = "\ESC[2;90m"
    ansi SAccent = "\ESC[36m"
    ansi SUser = "\ESC[35m"
    ansi SSuccess = "\ESC[32m"
    ansi SWarning = "\ESC[33m"
    ansi SError = "\ESC[31m"

renderScreen :: App -> Size -> Bool -> [String]
renderScreen app size externalSidebar =
  let rows = sizeRows size
      cols = sizeCols size
      (sideWidth, mainWidth) = layout cols externalSidebar
      mainLines = renderMain app mainWidth rows
      side = sideLines app sideWidth rows
      combined = combine side sideWidth mainWidth mainLines
      blank = replicate cols ' '
  in take rows (map (padTo cols) (combined ++ repeat blank))

layout :: Int -> Bool -> (Int, Int)
layout cols externalSidebar
  | externalSidebar || cols < 90 = (0, cols)
  | otherwise = (28, cols - 29)

sideLines :: App -> Int -> Int -> [String]
sideLines app sideWidth rows
  | sideWidth <= 0 = []
  | otherwise = sidebarLines app (sideWidth - 1) rows

combine :: [String] -> Int -> Int -> [String] -> [String]
combine side sideWidth mainWidth mainLines
  | sideWidth <= 0 = mainLines
  | otherwise =
      zipWith
        (\sideLine mainLine ->
           padTo sideWidth sideLine ++ paint SDim "│" ++ padTo mainWidth mainLine)
        side
        mainLines

sidebarLines :: App -> Int -> Int -> [String]
sidebarLines app width height =
  let w = max 10 width
      meterWidth = max 4 (w - 4)
      filled = min meterWidth (round (contextPercent app / 100 * fromIntegral meterWidth))
      meter = paint SAccent (replicate filled '█') ++ paint SDim (replicate (meterWidth - filled) '░')
      providerLine = [" " ++ paint SDim ("provider  " ++ appProvider app) | not (null (appProvider app))]
      queuedLine = ["queued    " ++ paint SWarning (show (appQueued app)) | appQueued app > 0]
      content =
        [ paint STitle " EUKHE"
        , ""
        , paint SDim " model"
        ] ++ map ((" " ++) . paint SBold) (wrapPlain w (appModel app)) ++
        providerLine ++
        [ " " ++ paint SDim ("thinking  " ++ paint SAccent (appThinking app))
        , " " ++ paint SDim ("session   " ++ fromMaybe "unnamed" (appSessionName app))
        , ""
        , " " ++ paint SDim " context"
        , " " ++ meter
        , " " ++ paint SDim (contextLine app)
        , " " ++ paint SDim (tokenLine app)
        , " " ++ paint SDim ("cost      $" ++ printf "%.2f" (appCost app))
        , ""
        , " " ++ paint SDim " workspace"
        ] ++ map ((" " ++) . paint SDim) (wrapPlain w (appCwd app)) ++
        [""] ++ map (" " ++) queuedLine ++
        [ ""
        , " " ++ paint SDim "keys"
        ] ++ map ((" " ++) . paint SDim) keyHints
      padded = map (clipAnsi w . padTo w) content
  in take height (padded ++ repeat (replicate w ' '))

keyHints :: [String]
keyHints =
  [ "Enter     send"
  , "Ctrl+J    newline"
  , "Ctrl+O    thinking"
  , "Ctrl+C    abort"
  , "Ctrl+D    quit"
  , "/model    pick model"
  , "/context  context"
  , "/help     commands"
  ]

contextLine :: App -> String
contextLine app =
  "context   "
    ++ fmtCount (round (appContextTokens app))
    ++ " / "
    ++ fmtCount (round (appContextWindow app))
    ++ " · "
    ++ printf1 (contextPercent app)
    ++ "%"

tokenLine :: App -> String
tokenLine app =
  "tokens    in "
    ++ fmtCount (round (appInputTokens app))
    ++ " · out "
    ++ fmtCount (round (appOutputTokens app))

contextPercent :: App -> Double
contextPercent app
  | appContextWindow app <= 0 = 0
  | otherwise = appContextTokens app / appContextWindow app * 100

renderMain :: App -> Int -> Int -> [String]
renderMain app width height =
  let dock = composerLines app width
      transcriptHeight = max 1 (height - 3 - length dock)
      transcript = renderTranscript app width transcriptHeight
      overlay = maybe [] (\value -> renderOverlay app value width transcriptHeight) (appOverlay app)
      body = overlay ++ drop (length overlay) transcript
      header = renderHeader app width
      rule = paint SDim (replicate width '─')
      status = renderStatus app width
      content = (header : rule : take transcriptHeight body) ++ dock ++ [status]
  in take height (content ++ repeat (replicate width ' '))

renderHeader :: App -> Int -> String
renderHeader app width =
  let left = paint STitle " Eukhe" ++ paint SDim "  " ++ paint SBold (appModel app)
      think = maybe "" (\level -> paint SDim (" · " ++ level)) (nonEmpty (appThinking app))
      sess = maybe "" (\name -> paint SDim (" · " ++ name)) (nonEmptyText (appSessionName app))
      right
        | appStreaming app = paint SAccent "● working "
        | otherwise = paint SDim "○ idle "
      base = clipAnsi (max 10 (width - length (stripAnsi right) - length (stripAnsi left) - 1)) (left ++ think ++ sess)
      gap = max 1 (width - length (stripAnsi base) - length (stripAnsi right))
  in clipAnsi width (base ++ replicate gap ' ' ++ right)

renderTranscript :: App -> Int -> Int -> [String]
renderTranscript app width height =
  case concatMap (renderEntry app width) (appEntries app) of
    [] -> ["", paint SDim "  Start a conversation with Eukhe."]
    entries ->
      let total = length entries
          scroll = min (max 0 (total - height)) (appScroll app)
          start = max 0 (total - scroll - height)
      in map (padTo width) (take height (drop start entries))

renderEntry :: App -> Int -> Entry -> [String]
renderEntry app width entry =
  case entry of
    EUser text ->
      paint SUser "  You" : map ("  " ++) (inlineStyled (width - 4) text) ++ [""]
    EAssistant blocks streaming err aborted ->
      assistantLines app width blocks streaming err aborted
    ETool tool ->
      toolLines width tool
    ENotice text ->
      [paint SDim ("  · " ++ clip (max 10 (width - 4)) text), ""]

assistantLines :: App -> Int -> [Block] -> Bool -> Maybe String -> Bool -> [String]
assistantLines app width blocks streaming err aborted =
  let body = concatMap (renderBlock width) (filter (includeBlock app) blocks)
      errLine = maybe [] (\message -> [paint SError ("  " ++ message)]) err
      abortLine = ["  (interrupted)" | aborted]
      streamLine = [paint SAccent "  ▍ streaming…" | streaming]
  in paint SAccent "  Eukhe" : body ++ errLine ++ abortLine ++ streamLine ++ [""]

includeBlock :: App -> Block -> Bool
includeBlock app (BThinking _) = appShowThinking app
includeBlock _ (BText _) = True

renderBlock :: Int -> Block -> [String]
renderBlock width block =
  case block of
    BThinking text ->
      map (\line -> paint SDim ("  Thinking · " ++ line)) (take 6 (wrapPlain (width - 4) text))
    BText text ->
      if all isSpace text
        then []
        else map ("  " ++) (inlineStyled (width - 4) text)

toolLines :: Int -> Tool -> [String]
toolLines width tool =
  let glyph = case toolStatus tool of
        TSRunning -> paint SAccent "◐"
        TSDone -> paint SSuccess "●"
        TSError -> paint SError "✗"
      argsLine = maybe "" (\args -> paint SDim (" " ++ clip 72 args)) (nonEmpty (toolArgs tool))
      headLine = "  " ++ glyph ++ " " ++ paint SBold (toolName tool) ++ argsLine
      outputLines = map ("    " ++) (take 6 (wrapPlain (width - 6) (toolOutput tool)))
  in headLine : outputLines ++ [""]

inlineStyled :: Int -> String -> [String]
inlineStyled width text =
  concatMap (styleParagraph width) (splitLines (stripMarkdown text))

stripMarkdown :: String -> String
stripMarkdown input =
  case input of
    ('`' : '`' : '`' : rest) ->
      let (_, after) = break (== '\n') rest
      in stripMarkdown (dropWhile (\char -> char /= '\n') (dropWhile (== '\n') after))
    ('#' : rest) -> stripMarkdown rest
    ('*' : '*' : rest) -> stripMarkdown rest
    ('`' : rest) -> stripMarkdown rest
    ('_' : '_' : rest) -> stripMarkdown rest
    (char : rest) -> char : stripMarkdown rest
    [] -> []

splitLines :: String -> [String]
splitLines input =
  case break (== '\n') input of
    (line, []) -> [line]
    (line, _ : rest) -> line : splitLines rest

styleParagraph :: Int -> String -> [String]
styleParagraph width line =
  case trim line of
    [] -> []
    trimmed@('#' : _) -> map (paint SBold . paint SAccent) (wrapPlain width trimmed)
    trimmed -> wrapPlain width trimmed

composerLines :: App -> Int -> [String]
composerLines app width =
  let inner = max 10 (width - 4)
      (before, after) = splitAt (appCursor app) (appDraft app)
      wrapped = wrapPlain inner (before ++ "▌" ++ after)
      burst = [paint SWarning "  working… type to steer, Ctrl+C to abort" | appStreaming app]
      note = maybe [] (\message -> [paint SDim ("  " ++ clip (max 10 inner) message)]) (appNote app)
      border = replicate (max 4 (width - 5)) '─'
      top = paint SDim ("  ┌" ++ border)
      bottom = paint SDim ("  └" ++ border)
      draftLines = map (\line -> paint SDim "  │ " ++ line) wrapped
      hint = paint SDim "  Enter send · Ctrl+J newline · Ctrl+O thinking · /help commands · PgUp/PgDn scroll"
  in burst ++ [top] ++ draftLines ++ [bottom] ++ note ++ [hint]

renderOverlay :: App -> Overlay -> Int -> Int -> [String]
renderOverlay app overlay width height =
  let boxWidth = min (width - 4) 66
      (title, body) = overlayContent app overlay
      boxHeight = min (height - 2) (max 6 (length body + 2))
      visible = take (boxHeight - 2) body
      borderTop = "┌─ " ++ paint SBold title ++ " " ++ replicate (max 0 (boxWidth - length title - 6)) '─' ++ "┐"
      borderBottom = "└" ++ replicate (boxWidth - 2) '─' ++ "┘"
      innerLines = map (\line -> "│ " ++ padTo (boxWidth - 4) (clipAnsi (boxWidth - 4) line) ++ " │") visible
      blank = "│ " ++ replicate (boxWidth - 4) ' ' ++ " │"
      paddedBody = innerLines ++ replicate (max 0 (boxHeight - 2 - length innerLines)) blank
      box = borderTop : paddedBody ++ [borderBottom]
      leftPad = replicate (max 0 ((width - boxWidth) `div` 2)) ' '
      topPad = replicate (max 0 ((height - length box) `div` 2)) ""
  in topPad ++ map (leftPad ++) box

overlayContent :: App -> Overlay -> (String, [String])
overlayContent app overlay =
  case overlay of
    OModel models selected ->
      ("Select model", modelRows models selected)
    OContext ->
      ("Context", contextBody app)
    OHelp ->
      ("Commands", helpBody)

modelRows :: [ModelChoice] -> Int -> [String]
modelRows [] _ = [paint SDim "Loading models…"]
modelRows models selected =
  map row (zip [0 ..] models)
  where
    row (index, model) =
      let marker = if index == selected then paint SAccent "› " else "  "
          detail = paint SDim ("  " ++ mcProvider model ++ "/" ++ mcId model)
      in marker ++ paint SBold (mcName model) ++ detail

contextBody :: App -> [String]
contextBody app =
  [ "Model       " ++ appModel app
  , "Provider    " ++ appProvider app
  , "Thinking    " ++ appThinking app
  , "Session     " ++ fromMaybe "unnamed" (appSessionName app) ++ "  " ++ appSessionId app
  , "Context     " ++ fmtCount (round (appContextTokens app)) ++ " / " ++ fmtCount (round (appContextWindow app)) ++ "  (" ++ printf1 (contextPercent app) ++ "%)"
  , "Tokens      input " ++ fmtCount (round (appInputTokens app)) ++ " · output " ++ fmtCount (round (appOutputTokens app))
  , "Cost        $" ++ printf "%.2f" (appCost app)
  , "Workspace   " ++ appCwd app
  , ""
  , paint SDim "Esc closes"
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
  let left = paint SDim " " ++ paint SAccent "Eukhe" ++ paint SDim "  " ++ maybe "" (\name -> clip 40 name ++ "  ") (nonEmptyText (appSessionName app))
      right
        | appStreaming app = paint SAccent "streaming "
        | otherwise = paint SSuccess "ready "
      room = max 10 (width - length (stripAnsi right))
  in padTo width (clipAnsi room left ++ right)

stripAnsi :: String -> String
stripAnsi [] = []
stripAnsi ('\ESC' : '[' : rest) = stripAnsi (drop 1 (dropWhile (/= 'm') rest))
stripAnsi (char : rest) = char : stripAnsi rest

clipAnsi :: Int -> String -> String
clipAnsi width input
  | width <= 0 = ""
  | otherwise = go 0 input
  where
    go _ [] = []
    go used ('\ESC' : '[' : rest) =
      let (escapeParams, after) = break (== 'm') rest
      in "\ESC[" ++ escapeParams ++ "m" ++ go used (drop 1 after)
    go used (char : rest)
      | used >= width = []
      | otherwise = char : go (used + 1) rest

padTo :: Int -> String -> String
padTo width input =
  let padding = width - length (stripAnsi input)
  in if padding <= 0 then clipAnsi width input else input ++ replicate padding ' '

wrapPlain :: Int -> String -> [String]
wrapPlain width text
  | width <= 1 = [text]
  | otherwise = concatMap (wrapLine width) (splitLines text)

wrapLine :: Int -> String -> [String]
wrapLine _ [] = [""]
wrapLine width line =
  let (chunk, rest) = takeUpTo width line
  in chunk : case dropWhile (== ' ') rest of
       [] -> []
       remaining -> wrapLine width remaining

takeUpTo :: Int -> String -> (String, String)
takeUpTo width input =
  case splitAt width input of
    (chunk, []) -> (input, "")
    (chunk, rest) ->
      let (beforeSpace, afterSpace) = break (== ' ') (reverse chunk)
      in case afterSpace of
           (' ' : _) | not (null beforeSpace) ->
             (reverse beforeSpace, dropWhile (== ' ') (drop (length beforeSpace + 1) input))
           _ -> (chunk, rest)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

clip :: Int -> String -> String
clip limit input
  | limit <= 0 = ""
  | length input <= limit = input
  | otherwise = take (limit - 1) input ++ "…"

fmtCount :: Int -> String
fmtCount count =
  case dropWhile (\(scale, _) -> fromIntegral count < scale) scales of
    ((scale, unit) : _) -> trimZero (printf "%.1f" (fromIntegral count / scale)) ++ unit
    [] -> show count
  where
    scales :: [(Double, String)]
    scales = [(1000000000, "B"), (1000000, "M"), (1000, "K")]

printf1 :: Double -> String
printf1 value = trimZero (printf "%.1f" value)

trimZero :: String -> String
trimZero value
  | ".0" `isSuffixOf` value = take (length value - 2) value
  | otherwise = value

nonEmpty :: [a] -> Maybe [a]
nonEmpty [] = Nothing
nonEmpty values = Just values

nonEmptyText :: Maybe String -> Maybe String
nonEmptyText (Just value) | not (null value) = Just value
nonEmptyText _ = Nothing
