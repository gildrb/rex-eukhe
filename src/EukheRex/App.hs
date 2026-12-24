module EukheRex.App
  ( initialCommands
  , applyRpcFrame
  , handleKey
  , isQuit
  ) where

import Control.Exception (IOException, try)
import Data.Char (isSpace)
import Data.Bits (shiftL, (.|.))
import Data.List (intercalate, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import System.Directory (doesFileExist)

import EukheRex.Json
import EukheRex.Model
import EukheRex.Render (encodeBase64)
import EukheRex.Rpc
import EukheRex.Term (Key(..))
import EukheRex.Tools (ToolView(..), toolHead)

isQuit :: App -> Bool
isQuit = appQuit

initialCommands :: Rpc -> IO ()
initialCommands rpc = mapM_ (\command -> sendCommand rpc command []) ["get_state", "get_messages", "get_session_stats"]

applyRpcFrame :: App -> JValue -> IO App
applyRpcFrame app frame =
  pure $ case frameKind frame of
    Just "response" -> applyResponse app frame
    Just "_parse_error" -> noteApp app ("protocol error: " ++ fromMaybe "?" (strAt ["text"] frame))
    Just "message_start" -> applyMessageStart app frame
    Just "message_update" -> applyMessageUpdate app frame
    Just "message_end" -> applyMessageEnd app frame
    Just "tool_execution_start" -> applyToolStart app frame
    Just "tool_execution_update" -> applyToolUpdate app frame
    Just "tool_execution_end" -> applyToolEnd app frame
    Just "agent_start" -> app { appStreaming = True, appDirty = True }
    Just "agent_end" -> app { appStreaming = False, appDirty = True }
    Just "turn_end" -> maybe app (appendNotice app . ("Error: " ++)) (strAt ["error"] frame)
    Just "session_info_changed" -> app { appSessionName = strAt ["name"] frame, appDirty = True }
    Just "thinking_level_changed" -> app { appThinking = fromMaybe (appThinking app) (strAt ["level"] frame), appDirty = True }
    Just "compaction_start" -> appendNotice app "Compacting context…"
    Just "compaction_end" -> app { appDirty = True }
    Just "auto_retry_start" -> noteApp app ("Retrying: " ++ fromMaybe "request failed" (strAt ["errorMessage"] frame))
    Just "auto_retry_end" -> app { appDirty = True }
    _ -> app

frameKind :: JValue -> Maybe String
frameKind = strAt ["type"]

strAt :: [String] -> JValue -> Maybe String
strAt path value = jAt path value >>= jString

applyResponse :: App -> JValue -> App
applyResponse app frame =
  case strAt ["command"] frame of
    Just "get_state" -> applyState app (field "data" frame)
    Just "get_messages" -> applyMessages app (field "data" frame)
    Just "get_session_stats" -> applyStats app (field "data" frame)
    Just "get_available_models" -> applyModels app (field "data" frame)
    Just "set_model"
      | succeeded frame -> applyModel app (field "data" frame)
      | otherwise -> failed "model change" frame app
    Just "prompt"
      | succeeded frame -> app
      | otherwise -> failed "prompt" frame app
    Just "compact"
      | succeeded frame -> app
      | otherwise -> failed "compact" frame app
    Just "new_session"
      | succeeded frame -> app { appEntries = [], appScroll = 0, appNote = Just "new session", appDirty = True }
      | otherwise -> failed "new session" frame app
    _ -> app

field :: String -> JValue -> JValue
field key value = fromMaybe JNull (jLookup key value)

succeeded :: JValue -> Bool
succeeded frame = jLookup "success" frame == Just (JBool True)

failed :: String -> JValue -> App -> App
failed action frame app =
  noteApp app (action ++ " failed: " ++ fromMaybe "unknown error" (strAt ["error"] frame))

applyState :: App -> JValue -> App
applyState app dataValue =
  let model = fromMaybe JNull (jLookup "model" dataValue)
      actions = fromMaybe JNull (jLookup "sessionActions" dataValue)
  in app
      { appModel = fromMaybe (appModel app) (strAt ["name"] model)
      , appProvider = fromMaybe (appProvider app) (strAt ["provider"] model)
      , appThinking = fromMaybe (appThinking app) (strAt ["thinkingLevel"] dataValue)
      , appStreaming = jLookup "isStreaming" dataValue == Just (JBool True)
      , appSessionId = fromMaybe (appSessionId app) (strAt ["sessionId"] dataValue)
      , appSessionName = strAt ["sessionName"] dataValue
      , appQueued = fromMaybe 0 (jLookup "queuedCount" actions >>= jInt)
      , appDirty = True
      }

applyModel :: App -> JValue -> App
applyModel app model =
  app
    { appModel = fromMaybe (appModel app) (strAt ["name"] model)
    , appProvider = fromMaybe (appProvider app) (strAt ["provider"] model)
    , appNote = Just "model updated"
    , appDirty = True
    }

applyMessages :: App -> JValue -> App
applyMessages app dataValue =
  let messages = fromMaybe [] (jLookup "messages" dataValue >>= jArray)
  in app { appEntries = mapMaybe parseMessage messages, appScroll = 0, appDirty = True }

parseMessage :: JValue -> Maybe Entry
parseMessage message =
  case strAt ["role"] message of
    Just "user" -> Just (EUser (userText (jLookup "content" message)))
    Just "assistant" -> Just (assistantEntry message False)
    Just "toolResult" -> Just (ETool (toolFromResult message))
    _ -> Nothing

assistantEntry :: JValue -> Bool -> Entry
assistantEntry message streaming =
  EAssistant
    (assistantBlocks (jLookup "content" message))
    streaming
    (strAt ["errorMessage"] message)
    (strAt ["stopReason"] message == Just "aborted")

applyStats :: App -> JValue -> App
applyStats app dataValue =
  let context = fromMaybe JNull (jLookup "contextUsage" dataValue)
      tokens = fromMaybe JNull (jLookup "tokens" dataValue)
  in app
      { appContextTokens = numberAt ["tokens"] context
      , appContextWindow = numberAt ["contextWindow"] context
      , appCost = numberAt ["cost"] dataValue
      , appInputTokens = numberAt ["input"] tokens
      , appOutputTokens = numberAt ["output"] tokens
      , appDirty = True
      }

numberAt :: [String] -> JValue -> Double
numberAt path value = fromMaybe 0 (jAt path value >>= jNumber)

applyModels :: App -> JValue -> App
applyModels app dataValue =
  let models = mapMaybe modelChoice (fromMaybe [] (jLookup "models" dataValue >>= jArray))
  in app { appModels = models, appOverlay = Just (OModel models 0), appNote = Nothing, appDirty = True }

modelChoice :: JValue -> Maybe ModelChoice
modelChoice model = do
  provider <- strAt ["provider"] model
  modelId <- strAt ["id"] model
  let name = fromMaybe modelId (strAt ["name"] model)
  pure (ModelChoice provider modelId name)

applyMessageStart :: App -> JValue -> App
applyMessageStart app frame =
  case jLookup "message" frame of
    Just message -> case strAt ["role"] message of
      Just "user" -> appendUserOnce app (userText (jLookup "content" message))
      Just "assistant" -> app { appEntries = appEntries app ++ [assistantEntry message True], appDirty = True, appScroll = 0 }
      Just "toolResult" -> applyToolResultMessage app message
      _ -> app
    Nothing -> app

applyMessageUpdate :: App -> JValue -> App
applyMessageUpdate app frame =
  case jLookup "message" frame >>= strAt ["role"] of
    Just "assistant" ->
      let message = fromMaybe JNull (jLookup "message" frame)
          blocks = assistantBlocks (jLookup "content" message)
          err = strAt ["errorMessage"] message
      in app { appEntries = updateStreaming (appEntries app) blocks err Nothing, appDirty = True }
    _ -> app

applyMessageEnd :: App -> JValue -> App
applyMessageEnd app frame =
  case jLookup "message" frame of
    Just message -> case strAt ["role"] message of
      Just "assistant" ->
        let blocks = assistantBlocks (jLookup "content" message)
            err = strAt ["errorMessage"] message
            aborted = strAt ["stopReason"] message == Just "aborted"
        in app { appEntries = updateStreaming (appEntries app) blocks err (Just aborted), appDirty = True }
      Just "toolResult" -> applyToolResultMessage app message
      _ -> app
    Nothing -> app

applyToolResultMessage :: App -> JValue -> App
applyToolResultMessage app message =
  let tool = toolFromResult message
      entries = case toolId tool of
        "" -> appEntries app ++ [ETool tool]
        identifier -> updateTool (appEntries app) identifier (mergeResult message)
  in app { appEntries = entries, appDirty = True }

toolFromResult :: JValue -> Tool
toolFromResult message =
  let status = statusFromError (jLookup "isError" message == Just (JBool True))
      name = fromMaybe "tool" (strAt ["toolName"] message)
      details = resultDetails JNull message
  in Tool
      { toolId = fromMaybe "" (strAt ["toolCallId"] message)
      , toolName = name
      , toolArgs = JNull
      , toolDetails = details
      , toolStatus = status
      , toolView = decodeToolView status name JNull details
      }

statusFromError :: Bool -> ToolStatus
statusFromError True = Error
statusFromError False = Done

-- Fold a final result message into the entry's running tool: merge the
-- accumulated details with the result's, decode the view once with the
-- frame-decided status.
mergeResult :: JValue -> Tool -> Tool
mergeResult message existing =
  let status = statusFromError (jLookup "isError" message == Just (JBool True))
      details = resultDetails (toolDetails existing) message
  in existing
      { toolDetails = details
      , toolStatus = status
      , toolView = decodeToolView status (toolName existing) (toolArgs existing) details
      }

-- The effective details of a tool call: the prior accumulated object,
-- the result's own `details` fields, and the result's text content
-- under `text` (newest key wins; the presenter layer reads `output`,
-- `text`, or whole-array content from this one value).
resultDetails :: JValue -> JValue -> JValue
resultDetails prior result =
  let resultText = contentText (fromMaybe JNull (jLookup "content" result))
  in mergeJson
      (mergeJson prior (fromMaybe JNull (jLookup "details" result)))
      (if null resultText then JNull else JObj (Map.singleton "text" (JStr resultText)))

mergeJson :: JValue -> JValue -> JValue
mergeJson (JObj old) (JObj new) = JObj (Map.union new old)
mergeJson old JNull = old
mergeJson _ new = new

-- Decode the card once per event: the frame-decided status and the
-- details' cancelled flag fix the view's status until the next event.
decodeToolView :: ToolStatus -> String -> JValue -> JValue -> Maybe ToolView
decodeToolView status name args details =
  fmap (\view -> view { tvStatus = viewStatus }) (toolHead name args details)
  where
    viewStatus
      | fromMaybe False (jBool =<< jLookup "cancelled" details) = Cancelled
      | otherwise = status

updateStreaming :: [Entry] -> [Block] -> Maybe String -> Maybe Bool -> [Entry]
updateStreaming entries blocks err aborted = reverse (go (reverse entries))
  where
    go [] = case aborted of
      Just isAborted -> [EAssistant blocks False err isAborted]
      Nothing -> []
    go (EAssistant _ True _ _ : rest) = EAssistant blocks (aborted == Nothing) err (fromMaybe False aborted) : rest
    go (entry : rest) = entry : go rest

applyToolStart :: App -> JValue -> App
applyToolStart app frame =
  let identifier = fromMaybe "" (strAt ["toolCallId"] frame)
      name = fromMaybe "tool" (strAt ["toolName"] frame)
      args = fromMaybe JNull (jLookup "args" frame)
      tool = Tool
        { toolId = identifier
        , toolName = name
        , toolArgs = args
        , toolDetails = JNull
        , toolStatus = Running
        , toolView = decodeToolView Running name args JNull
        }
  in app { appEntries = appEntries app ++ [ETool tool], appDirty = True, appScroll = 0 }

applyToolUpdate :: App -> JValue -> App
applyToolUpdate app frame =
  let identifier = fromMaybe "" (strAt ["toolCallId"] frame)
      refine tool = case jLookup "partialResult" frame of
        Just partial ->
          let details = resultDetails (toolDetails tool) partial
          in tool
              { toolDetails = details
              , toolView = decodeToolView Running (toolName tool) (toolArgs tool) details
              }
        Nothing -> tool
  in app { appEntries = updateTool (appEntries app) identifier refine, appDirty = True }

applyToolEnd :: App -> JValue -> App
applyToolEnd app frame =
  let identifier = fromMaybe "" (strAt ["toolCallId"] frame)
      refine tool = case jLookup "result" frame of
        Just result ->
          let status = statusFromError (jLookup "isError" frame == Just (JBool True))
              details = resultDetails (toolDetails tool) result
          in tool
              { toolDetails = details
              , toolStatus = status
              , toolView = decodeToolView status (toolName tool) (toolArgs tool) details
              }
        Nothing -> tool
  in app { appEntries = updateTool (appEntries app) identifier refine, appDirty = True }

contentText :: JValue -> String
contentText (JStr text) = text
contentText (JArr blocks) = intercalate "\n" (mapMaybe blockText blocks)
contentText _ = ""

userText :: Maybe JValue -> String
userText content = contentText (fromMaybe JNull content)

blockText :: JValue -> Maybe String
blockText value =
  case strAt ["type"] value of
    Just "text" -> strAt ["text"] value
    Just "thinking" -> strAt ["thinking"] value
    _ -> Nothing

assistantBlocks :: Maybe JValue -> [Block]
assistantBlocks (Just (JStr text)) = [BText text]
assistantBlocks (Just (JArr blocks)) = mapMaybe block blocks
assistantBlocks _ = []

block :: JValue -> Maybe Block
block value =
  case strAt ["type"] value of
    Just "text" -> BText <$> strAt ["text"] value
    Just "thinking" -> BThinking <$> strAt ["thinking"] value
    Just "reasoning" -> BThinking <$> strAt ["text"] value
    _ -> Nothing

updateTool :: [Entry] -> String -> (Tool -> Tool) -> [Entry]
updateTool entries identifier update = map change entries
  where
    change (ETool tool) | toolId tool == identifier = ETool (update tool)
    change entry = entry

appendNotice :: App -> String -> App
appendNotice app text =
  app { appEntries = appEntries app ++ [ENotice text], appDirty = True, appScroll = 0 }

noteApp :: App -> String -> App
noteApp app note = app { appNote = Just note, appDirty = True }

handleKey :: App -> Key -> IO App
handleKey app key =
  case appOverlay app of
    Just overlay -> handleOverlayKey app overlay key
    Nothing -> handleMainKey app key

handleOverlayKey :: App -> Overlay -> Key -> IO App
handleOverlayKey app overlay key =
  case (overlay, key) of
    (_, KEsc) -> pure app { appOverlay = Nothing, appDirty = True }
    (OModel models index, KUp) -> pure app { appOverlay = Just (OModel models (max 0 (index - 1))), appDirty = True }
    (OModel models index, KDown) -> pure app { appOverlay = Just (OModel models (min (length models - 1) (index + 1))), appDirty = True }
    (OModel models index, KEnter) -> selectModel app models index
    (_, KCtrl 'c') -> pure app { appOverlay = Nothing, appDirty = True }
    _ -> pure app

selectModel :: App -> [ModelChoice] -> Int -> IO App
selectModel app models index =
  case drop index models of
    (choice : _) -> do
      _ <- sendCommand (appRpc app) "set_model" [("provider", JStr (mcProvider choice)), ("modelId", JStr (mcId choice))]
      pure app
        { appOverlay = Nothing
        , appModel = mcName choice
        , appProvider = mcProvider choice
        , appDirty = True
        , appNote = Just ("switching to " ++ mcName choice)
        }
    [] -> pure app { appOverlay = Nothing, appDirty = True }

handleMainKey :: App -> Key -> IO App
handleMainKey app key =
  case key of
    KChar char -> pure (editDraft app (insertCharacter char))
    KEnter -> submitDraft app
    KTab -> pure (editDraft app (insertCharacter ' '))
    KBackspace -> pure (removeLastAttachmentOrEdit app)
    KDelete -> pure (editDraft app deleteDraft)
    KLeft -> pure (moveCursor app (-1))
    KRight -> pure (moveCursor app 1)
    KHome -> pure (moveCursorToLine app True)
    KEnd -> pure (moveCursorToLine app False)
    KUp -> pure (historyPrev app)
    KDown -> pure (historyNext app)
    KPageUp -> pure app { appScroll = appScroll app + 10, appDirty = True }
    KPageDown -> pure app { appScroll = max 0 (appScroll app - 10), appDirty = True }
    KEsc -> pure app { appDraft = "", appCursor = 0, appNote = Nothing, appDirty = True }
    KPaste text -> handlePaste app text
    KCtrl 'c' -> handleAbort app
    KCtrl 'd' -> pure app { appQuit = null (appDraft app) }
    KCtrl 'l' -> pure app { appDirty = True }
    KCtrl 'a' -> pure app { appCursor = 0, appDirty = True }
    KCtrl 'e' -> pure app { appCursor = length (appDraft app), appDirty = True }
    KCtrl 'u' -> pure (editDraft app dropBeforeCursor)
    KCtrl 'k' -> pure (editDraft app dropAfterCursor)
    KCtrl 'j' -> pure (editDraft app (insertCharacter '\n'))
    KCtrl 'o' -> pure app { appShowThinking = not (appShowThinking app), appDirty = True }
    KCtrl 'w' -> pure (editDraft app dropTrailingWord)
    _ -> pure app

handleAbort :: App -> IO App
handleAbort app
  | appStreaming app = do
      _ <- sendCommand (appRpc app) "abort" []
      pure app { appNote = Just "aborting…", appDirty = True }
  | otherwise = pure app { appQuit = True }

editDraft :: App -> (String -> Int -> (String, Int)) -> App
editDraft app operation =
  let (draft, cursor) = operation (appDraft app) (appCursor app)
  in app { appDraft = draft, appCursor = cursor, appDirty = True }

insertCharacter :: Char -> String -> Int -> (String, Int)
insertCharacter char draft cursor =
  insertTextDraft (char : "") draft cursor

insertTextDraft :: String -> String -> Int -> (String, Int)
insertTextDraft text draft cursor =
  let (before, after) = splitAt cursor draft
  in (before ++ text ++ after, cursor + length text)

backspaceDraft :: String -> Int -> (String, Int)
backspaceDraft draft cursor =
  case cursor of
    0 -> (draft, 0)
    value -> (removeAt (value - 1) draft, value - 1)

deleteDraft :: String -> Int -> (String, Int)
deleteDraft draft cursor
  | cursor >= length draft = (draft, cursor)
  | otherwise = (removeAt cursor draft, cursor)

dropBeforeCursor :: String -> Int -> (String, Int)
dropBeforeCursor draft cursor = (drop cursor draft, 0)

dropAfterCursor :: String -> Int -> (String, Int)
dropAfterCursor draft cursor = (take cursor draft, cursor)

dropTrailingWord :: String -> Int -> (String, Int)
dropTrailingWord draft cursor =
  let (before, after) = splitAt cursor draft
      kept = reverse (dropWhile (not . isSpace) (reverse (dropWhile isSpace (reverse before))))
  in (kept ++ after, length kept)

removeAt :: Int -> String -> String
removeAt index input =
  case splitAt index input of
    (before, _ : after) -> before ++ after
    (before, []) -> before

moveCursor :: App -> Int -> App
moveCursor app delta =
  app { appCursor = max 0 (min (length (appDraft app)) (appCursor app + delta)), appDirty = True }

moveCursorToLine :: App -> Bool -> App
moveCursorToLine app toStart =
  let (before, after) = splitAt (appCursor app) (appDraft app)
      lineStart = appCursor app - length (takeWhile (/= '\n') (reverse before))
      lineEnd = appCursor app + length (takeWhile (/= '\n') after)
  in app { appCursor = if toStart then lineStart else lineEnd, appDirty = True }

historyPrev :: App -> App
historyPrev app =
  case drop (appHistoryPos app) (appHistory app) of
    (text : _) ->
      app
        { appDraft = text
        , appCursor = length text
        , appHistoryPos = appHistoryPos app + 1
        , appDirty = True
        }
    [] -> app

historyNext :: App -> App
historyNext app =
  case appHistoryPos app of
    0 -> app
    position ->
      let draft = case drop (position - 2) (appHistory app) of
            (text : _) -> text
            [] -> ""
      in app
          { appDraft = draft
          , appCursor = length draft
          , appHistoryPos = position - 1
          , appDirty = True
          }

submitDraft :: App -> IO App
submitDraft app
  | all isSpace (appDraft app) && null (appAttachments app) = pure app
  | otherwise =
      let sent = app
            { appDraft = ""
            , appCursor = 0
            , appHistory = appDraft app : appHistory app
            , appHistoryPos = 0
            , appDirty = True
            }
      in if "/" `isPrefixOf` appDraft app
           then handleSlash sent (appDraft app)
           else sendPrompt sent (appDraft app)

handleSlash :: App -> String -> IO App
handleSlash app text =
  case commandWord text of
    "model" -> do
      _ <- sendCommand (appRpc app) "get_available_models" []
      pure app { appOverlay = Just (OModel [] 0), appNote = Just "loading models…" }
    "context" -> pure app { appOverlay = Just OContext }
    "help" -> pure app { appOverlay = Just OHelp }
    "new" -> sendSimple app "new_session" "starting new session…"
    "compact" -> sendSimple app "compact" "compacting…"
    "clear" -> pure app { appEntries = [], appScroll = 0 }
    "quit" -> pure app { appQuit = True }
    "thinking" -> pure app { appNote = Just ("thinking: " ++ appThinking app) }
    _ -> sendPrompt app text

commandWord :: String -> String
commandWord text = takeWhile (not . isSpace) (drop 1 text)

sendSimple :: App -> String -> String -> IO App
sendSimple app command note = do
  _ <- sendCommand (appRpc app) command []
  pure app { appNote = Just note }

-- | Send the prompt with its attachments folded in once: text chips and
-- vision markers ride the message text, images ride the `images` array
-- (rpc-surface §4: text block first, then image blocks).
sendPrompt :: App -> String -> IO App
sendPrompt app text = do
  let attachments = appAttachments app
      images = imageAttachments attachments
      chips = [chip | ATextChip chip <- attachments, not (all isSpace chip)]
      message = intercalate "\n" ([text | not (all isSpace text)] ++ chips ++ visionMarkers attachments)
      fields =
        ("message", JStr message)
          : [("images", JArr (map imageJson images)) | not (null images)]
          ++ [("streamingBehavior", JStr "steer") | appStreaming app]
  _ <- sendCommand (appRpc app) "prompt" fields
  pure (appendUserOnce app message) { appAttachments = [] }

appendUserOnce :: App -> String -> App
appendUserOnce app message = case reverse (appEntries app) of
  (EUser existing : _) | existing == message -> app
  _ -> app { appEntries = appEntries app ++ [EUser message], appDirty = True, appScroll = 0 }

imageJson :: ImageAttachment -> JValue
imageJson image =
  JObj
    ( Map.fromList
        [ ("type", JStr "image")
        , ("data", JStr (iaData image))
        , ("mimeType", JStr (iaMime image))
        ]
    )


-- Attachments ----------------------------------------------------------------

-- | Backspace on an empty draft removes the last attachment chip
-- (alt+backspace arrives as ESC+DEL, which the key reader collapses to
-- plain backspace, so the empty-draft guard is the disambiguator).
removeLastAttachmentOrEdit :: App -> App
removeLastAttachmentOrEdit app
  | null (appDraft app)
  , (attachment : reversedRest) <- reverse (appAttachments app) =
      app { appAttachments = reverse reversedRest, appNote = Just (removedNote attachment), appDirty = True }
  | otherwise = editDraft app backspaceDraft
  where
    removedNote attachment = case attachment of
      AImage _ -> "image attachment removed"
      ATextChip _ -> "text chip removed"

-- | A bracketed paste becomes an attachment when it is an existing image
-- file path (png/jpeg/webp/gif) or a long text paste (>10 lines or
-- >1000 chars collapses into a text chip, omp's composer rule);
-- everything else types into the draft.
handlePaste :: App -> String -> IO App
handlePaste app text
  | Just path <- imagePathPaste text = do
      loaded <- loadImageAttachment path
      case loaded of
        Just image ->
          pure app
            { appAttachments = appAttachments app ++ [AImage image]
            , appNote = Nothing
            , appDirty = True
            }
        Nothing -> pure (editDraft app (insertTextDraft text))
  | length (lines text) > 10 || length text > 1000 =
      pure app { appAttachments = appAttachments app ++ [ATextChip text], appDirty = True }
  | otherwise = pure (editDraft app (insertTextDraft text))

-- | The paste is an image path when it is one whitespace-free line whose
-- extension names an image format; existence and bytes are checked at
-- load time.
imagePathPaste :: String -> Maybe FilePath
imagePathPaste text = case words text of
  [path] | Just _ <- imageExtension path -> Just path
  _ -> Nothing

imageExtension :: FilePath -> Maybe String
imageExtension path = case [ext | ext <- imageExtensions, ext `isSuffixOf` path] of
  (ext : _) -> Just ext
  [] -> Nothing
  where
    imageExtensions = [".png", ".jpg", ".jpeg", ".webp", ".gif"]

-- | Read the file as a base64 image attachment with dimensions sniffed
-- from the header when the format makes them cheap (PNG, GIF). Nothing
-- for a missing file or a read error: the paste falls back to text.
loadImageAttachment :: FilePath -> IO (Maybe ImageAttachment)
loadImageAttachment path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      readResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      pure $ case (readResult, imageExtension path) of
        (Right bytes, Just ext) ->
          let (width, height) = imageDimensions bytes
          in Just
              ImageAttachment
                { iaData = encodeBase64 bytes
                , iaMime = mimeOf ext
                , iaWidth = width
                , iaHeight = height
                , iaPending = False
                }
        _ -> Nothing

mimeOf :: String -> String
mimeOf ext = case ext of
  ".png" -> "image/png"
  ".jpg" -> "image/jpeg"
  ".jpeg" -> "image/jpeg"
  ".webp" -> "image/webp"
  ".gif" -> "image/gif"
  _ -> "image/png"

pngSignature :: BS.ByteString
pngSignature = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]

gifSignature :: BS.ByteString
gifSignature = BS.pack [0x47, 0x49, 0x46]

-- | PNG carries width/height big-endian at bytes 16-23 (IHDR payload);
-- GIF little-endian at bytes 6-9; anything else stays unknown.
imageDimensions :: BS.ByteString -> (Maybe Int, Maybe Int)
imageDimensions bytes
  | pngSignature `BS.isPrefixOf` bytes, BS.length bytes >= 24 =
      (Just (bigEndian 16), Just (bigEndian 20))
  | gifSignature `BS.isPrefixOf` bytes, BS.length bytes >= 10 =
      (Just (littleEndian 6), Just (littleEndian 8))
  | otherwise = (Nothing, Nothing)
  where
    bigEndian offset =
      BS.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0 (BS.take 4 (BS.drop offset bytes))
    littleEndian offset =
      fromIntegral (BS.index bytes offset)
        .|. shiftL (fromIntegral (BS.index bytes (offset + 1))) 8
