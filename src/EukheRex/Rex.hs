module EukheRex.Rex
  ( Rex(..)
  , setupRex
  , updateRexSidebar
  , closeRex
  , runPane
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (catch, try, IOException)
import Control.Monad (when)
import Data.List (partition)
import Text.Read (readMaybe)
import qualified Data.Map.Strict as Map
import System.Directory (doesFileExist, getCurrentDirectory, removeFile, renameFile)
import System.Environment (getExecutablePath, lookupEnv)
import System.Process
import System.Exit (ExitCode(..))
import System.IO
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Process (getProcessID)
import System.Posix.Types (ProcessID)

import EukheRex.Json

data Rex = Rex
  { rexActive :: Bool
  , rexFramePath :: Maybe FilePath
  , rexWidth :: Int
  , rexHeight :: Int
  }

setupRex :: IO Rex
setupRex = do
  session <- lookupEnv "REX_SESSION"
  block <- lookupEnv "REX_BLOCK"
  case (session, block) of
    (Just sid, Just _) | not (null sid) -> do
      exe <- getExecutablePath
      pid <- getProcessID
      cwd <- getCurrentDirectory
      let frame = "/tmp/eukhe-rex-" ++ show pid ++ ".frame"
      let command = [exe, "pane", "--frame", frame, "--width", "32", "--parent", show pid]
          layout = JObj (Map.fromList
            [ ("block", JObj (Map.fromList
                [ ("flavor", JStr "com.superlogical.terminal.shell")
                , ("options", JObj (Map.fromList
                    [ ("command", JArr (map JStr command))
                    , ("shell", JStr "none")
                    , ("cwd", JStr cwd)
                    ]))
                , ("label", JStr "Eukhe context")
                ]))
            ])
          payload = JObj (Map.fromList
            [ ("session_id", JStr sid)
            , ("direction", JStr "horizontal")
            , ("side", JStr "after")
            , ("ratio", JNum 0.78)
            , ("focus", JBool False)
            , ("layout", layout)
            ])
      (code, _, _) <- readProcessWithExitCode "rex" ["api", "call", "session.new_split", encodeJson payload] ""
      if code == ExitSuccess
        then do
          writeFile frame ""
          pure Rex { rexActive = True, rexFramePath = Just frame, rexWidth = 32, rexHeight = 40 }
        else pure Rex { rexActive = False, rexFramePath = Nothing, rexWidth = 0, rexHeight = 0 }
    _ -> pure Rex { rexActive = False, rexFramePath = Nothing, rexWidth = 0, rexHeight = 0 }

updateRexSidebar :: Rex -> [String] -> IO ()
updateRexSidebar rex rows =
  case rexFramePath rex of
    Nothing -> pure ()
    Just path -> do
      let content = unlines rows
          tmp = path ++ ".tmp"
      writeFile tmp content `catch` ignoreIo
      renameFile tmp path `catch` ignoreIo
      pure ()
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()

closeRex :: Rex -> IO ()
closeRex rex =
  case rexFramePath rex of
    Nothing -> pure ()
    Just path -> removeFile path `catch` ignoreIo
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()

runPane :: [String] -> IO ()
runPane args = do
  case parsePaneArgs args of
    Nothing -> hPutStrLn stderr "usage: eukhe-rex pane --frame PATH --parent PID [--width N]"
    Just (frame, parent) -> do
      hSetBuffering stdout NoBuffering
      hSetEncoding stdout utf8
      putStr "\ESC[?1049h\ESC[?25l\ESC[2J\ESC[H"
      hFlush stdout
      let loop lastContent lastStatus missing = do
            alive <- parentAlive parent
            exists <- doesFileExist frame
            if not alive
              then pure ()
              else if not exists
                then do
                  threadDelay 150000
                  if missing > 6 then pure () else loop lastContent lastStatus (missing + 1)
                else do
                  result <- try (readFile frame) :: IO (Either IOException String)
                  let content = either (const "") id result
                      (rows, status) = splitStatusMarker (lines content)
                  when (content /= lastContent) $ do
                    -- Program Status Protocol: the frame's marker line
                    -- becomes the root record, so Rex tab headers and the
                    -- session picker (mobile included) show the state.
                    case status of
                      Just pairs | Just pairs /= lastStatus -> putStr (osc7501 pairs)
                      _ -> pure ()
                    putStr "\ESC[?2026h\ESC[H"
                    mapM_ (\row -> putStr (row ++ "\ESC[K\r\n")) rows
                    putStr "\ESC[0m\ESC[?2026l"
                  hFlush stdout
                  threadDelay 120000
                  loop content status 0
      loop "" Nothing 0 `catch` ignoreIo
      putStr "\ESC[0m\ESC[?25h\ESC[?1049l"
      hFlush stdout
      removeFile frame `catch` ignoreIo
      pure ()
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()

parentAlive :: ProcessID -> IO Bool
parentAlive parent = do
  result <- try (signalProcess nullSignal parent) :: IO (Either IOException ())
  pure (either (const False) (const True) result)

parsePaneArgs :: [String] -> Maybe (FilePath, ProcessID)
parsePaneArgs args = do
  frame <- lookupArg "--frame" args
  parent <- lookupArg "--parent" args
  pid <- readMaybe parent
  pure (frame, pid)
  where
    lookupArg flag (key : value : rest)
      | key == flag = Just value
      | otherwise = lookupArg flag rest
    lookupArg _ _ = Nothing

-- | Split the pane frame into drawable rows and the Program Status
-- Protocol pairs its marker line carries. `sidebarLines` appends the
-- `\SOHpsp:` marker after the visible rows; the pane never draws it.
splitStatusMarker :: [String] -> ([String], Maybe String)
splitStatusMarker rows =
  let (markers, drawable) = partition isMarker rows
  in ( drawable
     , case markers of
         (marker : _) -> Just (drop (length markerPrefix) marker)
         [] -> Nothing
     )
  where
    markerPrefix = "\SOHpsp:"
    isMarker line = take (length markerPrefix) line == markerPrefix

-- | Wrap PSP pairs in the OSC 7501 frame a terminal that does not know
-- the sequence ignores.
osc7501 :: String -> String
osc7501 pairs = "\ESC]7501;" ++ pairs ++ "\ESC\\"
