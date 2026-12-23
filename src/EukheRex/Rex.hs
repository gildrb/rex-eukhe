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
import qualified Data.Map.Strict as Map
import System.Directory (doesFileExist, getCurrentDirectory, removeFile, renameFile)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode(..))
import System.IO
import System.Posix.Process (getProcessID)
import System.Process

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
      let command = [exe, "pane", "--frame", frame, "--width", "32"]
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
  case parseArgs args of
    Nothing -> hPutStrLn stderr "usage: eukhe-rex pane --frame PATH [--width N]"
    Just frame -> do
      hSetBuffering stdout NoBuffering
      hSetEncoding stdout utf8
      putStr "\ESC[?1049h\ESC[?25l\ESC[2J\ESC[H"
      hFlush stdout
      let loop lastContent missing = do
            exists <- doesFileExist frame
            if not exists
              then do
                threadDelay 150000
                if missing > 6 then pure () else loop lastContent (missing + 1)
              else do
                result <- try (readFile frame) :: IO (Either IOException String)
                let content = either (const "") id result
                when (content /= lastContent) $ do
                  let rows = lines content
                  putStr "\ESC[?2026h\ESC[H"
                  mapM_ (\row -> putStr (row ++ "\ESC[K\r\n")) rows
                  putStr "\ESC[0m\ESC[?2026l"
                  hFlush stdout
                threadDelay 120000
                loop content 0
      loop "" 0 `catch` ignoreIo
      putStr "\ESC[0m\ESC[?25h\ESC[?1049l"
      hFlush stdout
      pure ()
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()

parseArgs :: [String] -> Maybe FilePath
parseArgs ("--frame" : path : _) = Just path
parseArgs (_ : rest) = parseArgs rest
parseArgs [] = Nothing
