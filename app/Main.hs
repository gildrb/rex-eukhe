module Main (main) where

import Control.Concurrent.STM (TQueue, atomically, newTQueueIO, orElse, readTQueue)
import Control.Exception (finally)
import Control.Monad (when)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs, getProgName)
import System.Timeout (timeout)

import EukheRex.App
import EukheRex.Model (App(..), newApp)
import EukheRex.Render (renderScreen, sidebarLines)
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
  (withUiTerminal (\_ -> loop keys rpc rex app0 >> pure ())) `finally` cleanup rpc rex

cleanup :: Rpc -> Rex -> IO ()
cleanup rpc rex = do
  closeRex rex
  stopRpc rpc

loop :: TQueue Key -> Rpc -> Rex -> App -> IO App
loop keys rpc rex app = do
  let clean = if appDirty app then app { appDirty = False } else app
  when (appDirty app) (renderApp app rex)
  if appQuit app
    then pure clean
    else do
      mEvent <- timeout 100000 $ atomically $
        (Left <$> readTQueue keys) `orElse` (Right <$> readTQueue (rpcEvents rpc))
      case mEvent of
        Nothing -> loop keys rpc rex clean
        Just (Left key) -> do
          app' <- handleKey clean key
          loop keys rpc rex app' { appDirty = True }
        Just (Right Nothing) -> do
          let app' = clean { appQuit = True, appNote = Just "backend disconnected", appDirty = True }
          renderApp app' rex
          pure app'
        Just (Right (Just frame)) -> do
          app' <- applyRpcFrame clean frame
          loop keys rpc rex app' { appDirty = True }

renderApp :: App -> Rex -> IO ()
renderApp app rex = do
  size <- getSize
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
