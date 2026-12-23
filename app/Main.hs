module Main (main) where

import Control.Concurrent.STM (TQueue, atomically, newTQueueIO, orElse, readTQueue)
import Control.Exception (IOException, finally, try)
import Control.Monad (when)
import Data.Maybe (fromMaybe)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs, getProgName)
import System.Timeout (timeout)

import EukheRex.App
import EukheRex.Model (App(..), newApp)
import EukheRex.Render (programStatusReport, renderScreen, sidebarLines)
import EukheRex.Rex
import EukheRex.Rpc
import EukheRex.Term

main :: IO ()
main = do
  args <- getArgs
  prog <- getProgName
  case args of
    ("pane" : rest) -> runPane rest
    ("--help" : _) -> usage prog
    ("-h" : _) -> usage prog
    ("--version" : _) -> putStrLn "eukhe-rex 0.1.0"
    _ -> runApp args

usage :: String -> IO ()
usage prog = do
  putStrLn (prog ++ " — a Rex-native GUI frontend for Eukhe")
  putStrLn ""
  putStrLn ("usage: " ++ prog ++ " [EUKHE ARGS...]")
  putStrLn "       eukhe-rex --no-session"
  putStrLn "       eukhe-rex --resume <session>"
  putStrLn "       eukhe-rex pane --frame PATH"
  putStrLn ""
  putStrLn "Eukhe arguments are passed to the `eukhe --mode rpc` backend."

runApp :: [String] -> IO ()
runApp args = do
  cwd <- getCurrentDirectory
  rpc <- startRpc args
  initialCommands rpc
  rex <- setupRex
  keys <- newTQueueIO
  startKeyReader keys
  let app0 = newApp rpc cwd
  (withUiTerminal (\_ -> loop keys rpc rex Nothing Nothing app0 >> pure ())) `finally` cleanup rpc rex

cleanup :: Rpc -> Rex -> IO ()
cleanup rpc rex = do
  _ <- try (writeOut "\ESC]7501;state=clear:app=eukhe-rex\ESC\\") :: IO (Either IOException ())
  closeRex rex
  stopRpc rpc

loop :: TQueue Key -> Rpc -> Rex -> Maybe Size -> Maybe String -> App -> IO App
loop keys rpc rex lastSize lastStatus app = do
  maybeSize <- querySize
  let size = fromMaybe (Size 24 80) maybeSize
      resized = Just size /= lastSize
      status = programStatusReport app
  when (Just status /= lastStatus) $ writeOut ("\ESC]7501;" ++ status ++ "\ESC\\")
  when (appDirty app || resized) (renderApp app rex size)
  let clean = app { appDirty = False }
  if appQuit clean
    then pure clean
    else do
      mEvent <- timeout 100000 $ atomically $
        (Left <$> readTQueue keys) `orElse` (Right <$> readTQueue (rpcEvents rpc))
      case mEvent of
        Nothing -> loop keys rpc rex (Just size) (Just status) clean
        Just (Left key) -> do
          app' <- handleKey clean key
          loop keys rpc rex (Just size) (Just status) app' { appDirty = True }
        Just (Right Nothing) -> do
          let app' = clean { appQuit = True, appNote = Just "backend disconnected", appDirty = True }
          renderApp app' rex size
          pure app'
        Just (Right (Just frame)) -> do
          app' <- applyRpcFrame clean frame
          loop keys rpc rex (Just size) (Just status) app' { appDirty = True }

renderApp :: App -> Rex -> Size -> IO ()
renderApp app rex size = do
  let external = rexActive rex
      rows = renderScreen app size external
  writeOut "\ESC[?2026h\ESC[0m"
  mapM_ (\(i, row) -> writeOut ("\ESC[" ++ show i ++ ";1H" ++ row ++ "\ESC[K")) (zip [1 :: Int ..] rows)
  writeOut "\ESC[0m\ESC[?2026l"
  flushOut
  when external $ do
    let sideRows = sidebarLines app (max 16 (rexWidth rex - 1)) (sizeRows size)
    updateRexSidebar rex sideRows
  pure ()
