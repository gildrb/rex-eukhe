module EukheRex.Render
  ( renderScreen
  , sidebarLines
  , programStatusReport
  ) where

import qualified Data.ByteString as BS
import Data.Char (GeneralCategory(..), generalCategory, isControl, isSpace, ord)
import Data.List (dropWhileEnd, isSuffixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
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
  let rows = max 1 (sizeRows size)
      cols = max 1 (sizeCols size)
      (sideWidth, mainWidth) = layout cols externalSidebar
      mainLines = renderMain app mainWidth rows
      side = sideLines app sideWidth rows
      combined = combine side sideWidth mainWidth mainLines
      blank = replicate cols ' '
  in take rows (map (padTo cols) (combined ++ repeat blank))

layout :: Int -> Bool -> (Int, Int)
layout cols externalSidebar
  | externalSidebar || cols < 96 = (0, cols)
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
renderMain app width height
  | width < 40 || height < 8 = renderCompact app width height
  | otherwise =
      let header = renderHeader app width
          rule = paint SDim (replicate width '─')
          status = renderStatus app width
          dock = composerLines app width (height >= 16) (max 1 (height - 10))
          maxBody = max 0 (height - 3)
          fixedDock = take maxBody dock
          transcriptHeight = max 0 (maxBody - length fixedDock)
          transcript = renderTranscript app width transcriptHeight
          overlay = maybe [] (\value -> renderOverlay app value width (max 1 transcriptHeight)) (appOverlay app)
          body = overlay ++ drop (length overlay) transcript
          content = header : rule : take transcriptHeight body ++ fixedDock ++ [status]
      in take height (content ++ repeat (blankLine width))

renderCompact :: App -> Int -> Int -> [String]
renderCompact app width height =
  let header = renderHeader app width
      composer = compactComposer app width
      transcriptHeight = max 0 (height - 2)
      transcript = renderTranscript app width transcriptHeight
  in if height <= 1
       then [header]
       else take height (header : transcript ++ [composer] ++ repeat (blankLine width))

blankLine :: Int -> String
blankLine width = replicate width ' '

renderHeader :: App -> Int -> String
renderHeader app width =
  let right
        | appStreaming app = paint SAccent "● working "
        | otherwise = paint SDim "○ idle "
      modelPart = if width < 40 || null (appModel app) then "" else paint SBold (" " ++ appModel app)
      think = if width < 40 then "" else maybe "" (\level -> paint SDim (" · " ++ level)) (nonEmptyText (Just (appThinking app)))
      sess = if width < 40 then "" else maybe "" (\name -> paint SDim (" · " ++ name)) (appSessionName app)
      left = paint STitle " Eukhe" ++ modelPart ++ think ++ sess
      room = max 0 (width - displayWidth right)
      left' = clipAnsi room left
      gap = max 1 (width - displayWidth left' - displayWidth right)
  in if displayWidth left' + displayWidth right + 1 <= width
       then left' ++ replicate gap ' ' ++ right
       else clipAnsi width left'

renderTranscript :: App -> Int -> Int -> [String]
renderTranscript app width height
  | height <= 0 = []
  | otherwise =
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
      paint SUser "  You" : map ("  " ++) (inlineStyled (max 1 (width - 4)) text) ++ [""]
    EAssistant blocks streaming err aborted ->
      assistantLines app width blocks streaming err aborted
    ETool tool ->
      toolLines width tool
    ENotice text ->
      [paint SDim ("  · " ++ clip (max 1 (width - 4)) text), ""]

assistantLines :: App -> Int -> [Block] -> Bool -> Maybe String -> Bool -> [String]
assistantLines app width blocks streaming err aborted =
  let body = concatMap (renderBlock width) (filter (includeBlock app) blocks)
      errLine = maybe [] (\message -> [paint SError ("  " ++ clip (max 1 (width - 4)) message)]) err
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
      map (\line -> paint SDim ("  Thinking · " ++ line)) (take 6 (wrapPlain (max 1 (width - 4)) text))
    BText text ->
      if all isSpace text
        then []
        else map ("  " ++) (inlineStyled (max 1 (width - 4)) text)

toolLines :: Int -> Tool -> [String]
toolLines width tool =
  let glyph = case toolStatus tool of
        TSRunning -> paint SAccent "◐"
        TSDone -> paint SSuccess "●"
        TSError -> paint SError "✗"
      argsLine = maybe "" (\args -> paint SDim (" " ++ clip 72 args)) (nonEmpty (toolArgs tool))
      headLine = "  " ++ glyph ++ " " ++ paint SBold (toolName tool) ++ argsLine
      outputLines = map ("    " ++) (take 6 (wrapPlain (max 1 (width - 6)) (toolOutput tool)))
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

composerLines :: App -> Int -> Bool -> Int -> [String]
composerLines app width showHint maxDraftLines =
  let inner = max 10 (width - 6)
      draftLines = take maxDraftLines (wrapPlain inner (withCursor app))
      border = replicate (max 0 (width - 4)) '─'
      top = paint SDim ("  ┌" ++ border ++ "┐")
      bottom = paint SDim ("  └" ++ border ++ "┘")
      boxLine line = paint SDim "  │ " ++ padTo inner (clipAnsi inner line) ++ paint SDim " │"
      burst = [paint SWarning ("  " ++ clip (max 1 (width - 2)) "working… type to steer, Ctrl+C to abort") | appStreaming app]
      note = maybe [] (\message -> [paint SDim ("  " ++ clip (max 1 (width - 2)) message)]) (appNote app)
      hintText = if width < 75 then "Enter send · Ctrl+J newline · /help commands" else "Enter send · Ctrl+J newline · Ctrl+O thinking · /help commands · PgUp/PgDn scroll"
      hint = [paint SDim ("  " ++ clip (max 1 (width - 2)) hintText) | showHint]
  in burst ++ [top] ++ map boxLine draftLines ++ [bottom] ++ note ++ hint

compactComposer :: App -> Int -> String
compactComposer app width =
  let inner = max 1 (width - 2)
      (line, _) = takeDisplay inner (withCursor app)
  in paint SAccent "› " ++ clipAnsi inner line

withCursor :: App -> String
withCursor app =
  let (before, after) = splitAt (appCursor app) (appDraft app)
  in before ++ "▌" ++ after

renderOverlay :: App -> Overlay -> Int -> Int -> [String]
renderOverlay app overlay width height
  | width <= 4 || height <= 2 = []
  | otherwise =
      let boxWidth = max 4 (min (width - 4) 66)
          (title, body) = overlayContent app overlay
          visible = take (max 0 (height - 2)) body
          borderCount = max 0 (boxWidth - displayWidth title - 5)
          borderTop = clipAnsi boxWidth ("┌─ " ++ paint SBold title ++ " " ++ replicate borderCount '─' ++ "┐")
          borderBottom = "└" ++ replicate (max 0 (boxWidth - 2)) '─' ++ "┘"
          innerWidth = max 0 (boxWidth - 4)
          innerLines = map (\line -> "│ " ++ padTo innerWidth (clipAnsi innerWidth line) ++ " │") visible
          blank = "│ " ++ replicate innerWidth ' ' ++ " │"
          box = borderTop : innerLines ++ replicate (max 0 (height - 2 - length innerLines)) blank ++ [borderBottom]
          leftPad = replicate (max 0 ((width - boxWidth) `div` 2)) ' '
      in map (leftPad ++) box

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
      room = max 0 (width - displayWidth right)
  in padTo width (clipAnsi room left ++ right)

-- Program Status Protocol (OSC 7501). Reports are key=value pairs with
-- base64 UTF-8 text for free-form fields; a terminal that does not know the
-- sequence ignores it. https://www.superlogical.com/rex/docs/build/program-status
programStatusReport :: App -> String
programStatusReport app
  | appQuit app = "state=clear:app=eukhe-rex"
  | appStreaming app = report "working" "Eukhe is working"
  | otherwise =
      case reverse (appEntries app) of
        (EAssistant _ False (Just _) _ : _) -> report "error" "Eukhe stopped with an error"
        (EAssistant _ False _ True : _) -> report "idle" "Waiting for your message"
        (EAssistant _ False _ False : _) -> report "done" "Eukhe replied"
        (EUser _ : _) -> report "working" "Eukhe is working"
        (ETool tool : _) | toolStatus tool == TSRunning -> report "working" "Eukhe is using a tool"
        _ -> report "idle" "Waiting for your message"
  where
    report state message = "state=" ++ state ++ ":app=eukhe-rex:msg=" ++ base64 message

base64 :: String -> String
base64 input = encode (map fromIntegral (BS.unpack (TE.encodeUtf8 (T.pack input)))) ""
  where
    alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    encode [] acc = reverse acc
    encode [a] acc =
      reverse (b64 (a `div` 4) : b64 ((a `mod` 4) * 16) : '=' : '=' : acc)
    encode [a, b] acc =
      reverse
        ( b64 (a `div` 4)
            : b64 (((a `mod` 4) * 16) + (b `div` 16))
            : b64 ((b `mod` 16) * 4)
            : '='
            : acc
        )
    encode (a : b : c : rest) acc =
      encode rest
        ( b64 (c `mod` 64)
            : b64 (((b `mod` 16) * 4) + (c `div` 64))
            : b64 (((a `mod` 4) * 16) + (b `div` 16))
            : b64 (a `div` 4)
            : acc
        )
    b64 index = alphabet !! index

-- Display width: ANSI escapes and combining marks take no cells; CJK and
-- emoji take two. This keeps padding, wrapping and clipping aligned in every
-- pane width instead of counting bytes or code points.
displayWidth :: String -> Int
displayWidth = go 0 False
  where
    go used _ [] = used
    go used _ ('\ESC' : '[' : rest) =
      let (_, after) = break (== 'm') rest
      in case after of
           [] -> used
           (_ : more) -> go used False more
    go used _ ('\ESC' : ']' : rest) =
      let (_, after) = break (\char -> char == '\BEL' || char == '\ESC') rest
      in case after of
           [] -> used
           ('\BEL' : more) -> go used False more
           ('\ESC' : '\\' : more) -> go used False more
           (_ : more) -> go used False more
    go used previous (char : rest)
      | isZwj char = go used True rest
      | previous = go used False rest
      | otherwise = go (used + charWidth char) False rest

charWidth :: Char -> Int
charWidth char
  | isControl char = 0
  | char `elem` ['\x200B', '\x200C', '\x200D', '\xFE0F'] = 0
  | generalCategory char `elem` [NonSpacingMark, EnclosingMark, Format] = 0
  | isWide char = 2
  | otherwise = 1

isZwj :: Char -> Bool
isZwj = (== '\x200D')

isWide :: Char -> Bool
isWide char =
  let code = ord char
  in (code >= 0x1100 && code <= 0x115F)
      || (code >= 0x2329 && code <= 0x232A)
      || (code >= 0x2E80 && code <= 0xA4CF && code /= 0x303F)
      || (code >= 0xAC00 && code <= 0xD7A3)
      || (code >= 0xF900 && code <= 0xFAFF)
      || (code >= 0xFE10 && code <= 0xFE19)
      || (code >= 0xFE30 && code <= 0xFE6F)
      || (code >= 0xFF00 && code <= 0xFF60)
      || (code >= 0xFFE0 && code <= 0xFFE6)
      || (code >= 0x1F300 && code <= 0x1FAFF)
      || (code >= 0x20000 && code <= 0x3FFFD)

clipAnsi :: Int -> String -> String
clipAnsi width input
  | width <= 0 = ""
  | otherwise = go 0 input
  where
    go _ [] = []
    go used ('\ESC' : '[' : rest) =
      let (escapeParams, after) = break (== 'm') rest
      in "\ESC[" ++ escapeParams ++ "m" ++ case after of
           [] -> []
           (_ : more) -> go used more
    go used (char : rest)
      | used >= width = []
      | otherwise =
          let next = used + charWidth char
          in if next > width then [] else char : go next rest

padTo :: Int -> String -> String
padTo width input =
  let padding = width - displayWidth input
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
  case takeDisplay width input of
    (chunk, []) -> (chunk, [])
    (chunk, rest) ->
      let (beforeSpace, afterSpace) = break (== ' ') (reverse chunk)
      in case afterSpace of
           (' ' : _) | not (null beforeSpace) ->
             (reverse beforeSpace, dropWhile (== ' ') (drop (length beforeSpace + 1) input))
           _ -> (chunk, rest)

takeDisplay :: Int -> String -> (String, String)
takeDisplay width input = go 0 [] input
  where
    go _ acc [] = (reverse acc, [])
    go used acc (char : rest)
      | used + charWidth char > width = (reverse acc, char : rest)
      | otherwise = go (used + charWidth char) (char : acc) rest

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

clip :: Int -> String -> String
clip limit input
  | limit <= 0 = ""
  | displayWidth input <= limit = input
  | otherwise =
      let (chunk, _) = takeDisplay (max 0 (limit - 1)) input
      in chunk ++ "…"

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
