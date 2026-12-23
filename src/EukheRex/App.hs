module EukheRex.App
  ( initialCommands
  , applyRpcFrame
  , handleKey
  , isQuit
  ) where

import Data.Char (isSpace)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, mapMaybe)

import EukheRex.Json
import EukheRex.Model
import EukheRex.Rpc
import EukheRex.Term (Key(..))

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
      Just "user" -> app { appEntries = appEntries app ++ [EUser (userText (jLookup "content" message))], appDirty = True, appScroll = 0 }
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
        identifier -> updateTool (appEntries app) identifier (\existing -> existing { toolOutput = toolOutput tool, toolStatus = toolStatus tool, toolError = toolError tool })
  in app { appEntries = entries, appDirty = True }

toolFromResult :: JValue -> Tool
toolFromResult message =
  let isError = jLookup "isError" message == Just (JBool True)
  in Tool
      { toolId = fromMaybe "" (strAt ["toolCallId"] message)
      , toolName = fromMaybe "tool" (strAt ["toolName"] message)
      , toolArgs = ""
      , toolStatus = statusFromError isError
      , toolOutput = summarizeResult message
      , toolError = isError
      }

statusFromError :: Bool -> ToolStatus
statusFromError True = TSError
statusFromError False = TSDone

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
  let tool = Tool
        { toolId = fromMaybe "" (strAt ["toolCallId"] frame)
        , toolName = fromMaybe "tool" (strAt ["toolName"] frame)
        , toolArgs = maybe "" summarizeArgs (jLookup "args" frame)
        , toolStatus = TSRunning
        , toolOutput = ""
        , toolError = False
        }
  in app { appEntries = appEntries app ++ [ETool tool], appDirty = True, appScroll = 0 }

applyToolUpdate :: App -> JValue -> App
applyToolUpdate app frame =
  let identifier = fromMaybe "" (strAt ["toolCallId"] frame)
      output = maybe (toolOutputOf app identifier) summarizeResult (jLookup "partialResult" frame)
  in app { appEntries = updateTool (appEntries app) identifier (\tool -> tool { toolOutput = output }), appDirty = True }

applyToolEnd :: App -> JValue -> App
applyToolEnd app frame =
  let identifier = fromMaybe "" (strAt ["toolCallId"] frame)
      isError = jLookup "isError" frame == Just (JBool True)
      output = maybe "" summarizeResult (jLookup "result" frame)
  in app
      { appEntries = updateTool (appEntries app) identifier (\tool -> tool { toolOutput = output, toolStatus = statusFromError isError, toolError = isError })
      , appDirty = True
      }

summarizeResult :: JValue -> String
summarizeResult result =
  case jLookup "content" result of
    Just content -> contentText content
    Nothing -> contentText result

contentText :: JValue -> String
contentText (JStr text) = text
contentText (JArr blocks) = intercalateLines (mapMaybe blockText blocks)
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

summarizeArgs :: JValue -> String
summarizeArgs args =
  case mapMaybe lookupKey keys of
    (value : _) -> take 100 value
    [] -> take 80 (compact (encodeJson args))
  where
    keys = ["command", "path", "file_path", "pattern", "query"]
    lookupKey key = jLookup key args >>= jString

compact :: String -> String
compact = map (\char -> if char == '\n' then ' ' else char)

intercalateLines :: [String] -> String
intercalateLines [] = ""
intercalateLines [line] = line
intercalateLines (line : rest) = line ++ "\n" ++ intercalateLines rest

updateTool :: [Entry] -> String -> (Tool -> Tool) -> [Entry]
updateTool entries identifier update = map change entries
  where
    change (ETool tool) | toolId tool == identifier = ETool (update tool)
    change entry = entry

toolOutputOf :: App -> String -> String
toolOutputOf app identifier =
  case [toolOutput tool | ETool tool <- appEntries app, toolId tool == identifier] of
    (output : _) -> output
    [] -> ""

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
    KBackspace -> pure (editDraft app backspaceDraft)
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
    KPaste text -> pure (editDraft app (insertTextDraft text))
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
  | all isSpace (appDraft app) = pure app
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

sendPrompt :: App -> String -> IO App
sendPrompt app text = do
  let fields = ("message", JStr text) : [("streamingBehavior", JStr "steer") | appStreaming app]
  _ <- sendCommand (appRpc app) "prompt" fields
  pure app
