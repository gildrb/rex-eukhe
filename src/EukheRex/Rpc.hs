module EukheRex.Rpc
  ( Rpc(..)
  , startRpc
  , sendCommand
  , nextEvent
  , stopRpc
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (IOException, try)
import qualified Data.Map.Strict as Map
import Data.IORef
import System.Environment (lookupEnv)
import System.IO
import System.Process

import EukheRex.Json

data Rpc = Rpc
  { rpcIn :: Handle
  , rpcEvents :: TQueue (Maybe JValue)
  , rpcNextId :: IORef Int
  , rpcProcess :: ProcessHandle
  }

startRpc :: [String] -> IO Rpc
startRpc args = do
  bin <- maybe "eukhe" id <$> lookupEnv "EUKHE_BIN"
  (Just hin, Just hout, Just herr, ph) <-
    createProcess (proc bin (["--mode", "rpc"] ++ args))
      { std_in = CreatePipe
      , std_out = CreatePipe
      , std_err = CreatePipe
      }
  hSetBuffering hin LineBuffering
  hSetEncoding hin utf8
  hSetEncoding hout utf8
  events <- newTQueueIO
  _ <- forkIO (readLoop hout events)
  _ <- forkIO (drainErr herr)
  nextId <- newIORef 0
  pure Rpc { rpcIn = hin, rpcEvents = events, rpcNextId = nextId, rpcProcess = ph }

drainErr :: Handle -> IO ()
drainErr h = do
  r <- try (hGetContents h >>= \s -> length s `seq` pure ()) :: IO (Either IOException ())
  either (const (pure ())) pure r

readLoop :: Handle -> TQueue (Maybe JValue) -> IO ()
readLoop h events = go
  where
    go = do
      line <- try (hGetLine h) :: IO (Either IOException String)
      case line of
        Left _ -> atomically (writeTQueue events Nothing)
        Right text ->
          case parseJson text of
            Right val -> do
              atomically (writeTQueue events (Just val))
              go
            Left err -> do
              atomically (writeTQueue events (Just (JObj (Map.fromList [("type", JStr "_parse_error"), ("text", JStr err)]))))
              go

nextEvent :: Rpc -> IO (Maybe JValue)
nextEvent rpc = atomically (readTQueue (rpcEvents rpc))

sendCommand :: Rpc -> String -> [(String, JValue)] -> IO String
sendCommand rpc command fields = do
  n <- atomicModifyIORef' (rpcNextId rpc) (\i -> (i + 1, i + 1))
  let rid = "ui-" ++ show n
      obj = JObj (Map.fromList ([("id", JStr rid), ("type", JStr command)] ++ fields))
  hPutStrLn (rpcIn rpc) (encodeJson obj)
  hFlush (rpcIn rpc)
  pure rid

stopRpc :: Rpc -> IO ()
stopRpc rpc = do
  _ <- try (hClose (rpcIn rpc)) :: IO (Either IOException ())
  _ <- try (terminateProcess (rpcProcess rpc)) :: IO (Either IOException ())
  pure ()
