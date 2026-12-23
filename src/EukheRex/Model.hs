module EukheRex.Model
  ( Block(..)
  , ToolStatus(..)
  , Tool(..)
  , Entry(..)
  , ModelChoice(..)
  , Overlay(..)
  , App(..)
  , newApp
  , toolLabel
  ) where

import EukheRex.Rpc (Rpc)

data Block
  = BText String
  | BThinking String
  deriving (Eq, Show)

data ToolStatus
  = TSRunning
  | TSDone
  | TSError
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

toolLabel :: ToolStatus -> String
toolLabel TSRunning = "running"
toolLabel TSDone = "done"
toolLabel TSError = "error"
