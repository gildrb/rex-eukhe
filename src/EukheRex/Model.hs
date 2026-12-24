module EukheRex.Model
  ( Block(..)
  , ToolStatus(..)
  , Tool(..)
  , Attachment(..)
  , ImageAttachment(..)
  , imageAttachments
  , visionMarkers
  , Entry(..)
  , ModelChoice(..)
  , Overlay(..)
  , App(..)
  , newApp
  ) where

import EukheRex.Json (JValue)
import EukheRex.Rpc (Rpc)
import EukheRex.Tools (ToolStatus(..), ToolView)

data Block
  = BText String
  | BThinking String
  deriving (Eq, Show)

-- Tool lifecycle lives in 'EukheRex.Tools.ToolStatus'; the frame keeps
-- the event-level fact (running/done/error) and the presenter folds it
-- into the card's own status once.

-- | One tool call as the frames delivered it. The 'ToolView' is decoded
-- once (at start, then re-decoded only when a partial or final result
-- merges new details) and carried; rendering never re-parses JSON.
data Tool = Tool
  { toolId :: String
  , toolName :: String
  , toolArgs :: JValue
  , toolDetails :: JValue
  , toolStatus :: ToolStatus
  , toolView :: Maybe ToolView
  }

-- | A pending image attachment: base64 bytes plus the mime and the
-- dimensions when the header format makes them cheap (PNG, GIF).
data ImageAttachment = ImageAttachment
  { iaData :: String
  , iaMime :: String
  , iaWidth :: Maybe Int
  , iaHeight :: Maybe Int
  , iaPending :: Bool
  }
  deriving (Eq, Show)

data Attachment
  = AImage ImageAttachment
  | ATextChip String
  deriving (Eq, Show)

-- | The image attachments a prompt can send, in attachment order.
imageAttachments :: [Attachment] -> [ImageAttachment]
imageAttachments attachments =
  [image | AImage image <- attachments, not (iaPending image)]

-- | Vision markers derived once per attachment list: images number by
-- appearance (omp's `[Image #N, WxH]`), text chips carry none.
visionMarkers :: [Attachment] -> [String]
visionMarkers attachments =
  [marker n image | (n, image) <- numberImages attachments]

-- | Images numbered by appearance, skipping text chips.
numberImages :: [Attachment] -> [(Int, ImageAttachment)]
numberImages = go 1
  where
    go _ [] = []
    go n (AImage image : rest) = (n, image) : go (n + 1) rest
    go n (ATextChip _ : rest) = go n rest

marker :: Int -> ImageAttachment -> String
marker n image = case (iaWidth image, iaHeight image) of
  (Just w, Just h) -> "[Image #" ++ show n ++ ", " ++ show w ++ "x" ++ show h ++ "]"
  _ -> "[Image #" ++ show n ++ "]"

data Entry
  = EUser String
  | EAssistant [Block] Bool (Maybe String) Bool
  | ETool Tool
  | ENotice String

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
  , appAttachments :: [Attachment]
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
  , appAttachments = []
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
