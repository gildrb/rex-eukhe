{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
module EukheRex.Term
  ( Key(..)
  , Size(..)
  , withUiTerminal
  , querySize
  , startKeyReader
  , writeOut
  , flushOut
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (bracket)
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Char (chr)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Foreign
import Foreign.C.Types
import System.Environment (lookupEnv)
import System.IO
import System.Posix.IO (stdInput, fdRead)
import System.Process

data Key
  = KChar Char
  | KEnter
  | KBackspace
  | KDelete
  | KTab
  | KShiftTab
  | KEsc
  | KUp
  | KDown
  | KLeft
  | KRight
  | KHome
  | KEnd
  | KPageUp
  | KPageDown
  | KCtrl Char
  | KPaste String
  deriving (Eq, Show)

data Size = Size
  { sizeRows :: Int
  , sizeCols :: Int
  } deriving (Eq, Show)

data WinSize = WinSize Word16 Word16 Word16 Word16

instance Storable WinSize where
  sizeOf _ = 8
  alignment _ = 2
  peek ptr = WinSize <$> peekByteOff ptr 0 <*> peekByteOff ptr 2 <*> peekByteOff ptr 4 <*> peekByteOff ptr 6
  poke ptr (WinSize r c x y) = do
    pokeByteOff ptr 0 r
    pokeByteOff ptr 2 c
    pokeByteOff ptr 4 x
    pokeByteOff ptr 6 y

foreign import ccall unsafe "ioctl" c_ioctl :: CInt -> CULong -> Ptr WinSize -> IO CInt

#if defined(darwin_HOST_OS)
tiocgwinsz :: CULong
tiocgwinsz = 0x40087468
#else
tiocgwinsz :: CULong
tiocgwinsz = 0x5413
#endif

querySize :: IO (Maybe Size)
querySize = do
  fromIoctl <- queryIoctl
  case fromIoctl of
    Just size -> pure (Just size)
    Nothing -> do
      fromStty <- queryStty
      case fromStty of
        Just size -> pure (Just size)
        Nothing -> queryEnv

queryIoctl :: IO (Maybe Size)
queryIoctl = alloca $ \ptr -> do
  rc <- c_ioctl 1 tiocgwinsz ptr
  if rc == 0
    then do
      WinSize r c _ _ <- peek ptr
      pure (positiveSize (fromIntegral r) (fromIntegral c))
    else pure Nothing

queryStty :: IO (Maybe Size)
queryStty = do
  text <- runStty ["size"]
  case text of
    Just output -> case words output of
      [r, c] | [(rows, "")] <- reads r, [(cols, "")] <- reads c ->
        pure (positiveSize rows cols)
      _ -> pure Nothing
    Nothing -> pure Nothing

queryEnv :: IO (Maybe Size)
queryEnv = do
  maybeRows <- lookupEnv "LINES"
  maybeCols <- lookupEnv "COLUMNS"
  pure $ do
    rowsText <- maybeRows
    colsText <- maybeCols
    case (reads rowsText, reads colsText) of
      ([(rows, "")], [(cols, "")]) -> positiveSize rows cols
      _ -> Nothing

positiveSize :: Int -> Int -> Maybe Size
positiveSize rows cols
  | rows > 0 && cols > 0 = Just (Size rows cols)
  | otherwise = Nothing

runStty :: [String] -> IO (Maybe String)
runStty args = do
  (_, Just out, _, ph) <- createProcess (proc "stty" args) { std_in = Inherit, std_out = CreatePipe, std_err = NoStream }
  text <- hGetContents out
  _ <- length text `seq` waitForProcess ph
  pure (Just text)

withUiTerminal :: (Maybe Size -> IO a) -> IO a
withUiTerminal action = do
  hSetBuffering stdout NoBuffering
  hSetEncoding stdout utf8
  saved <- runStty ["-g"]
  let restore = do
        writeOut "\ESC[?2004l\ESC[0m\ESC[?25h\ESC[?1049l"
        flushOut
        case saved of
          Just s -> do
            let clean = takeWhile (/= '\n') s
            if null clean then pure () else do
              _ <- runStty [clean]
              pure ()
          Nothing -> pure ()
  bracket
    (do
      _ <- runStty ["raw", "-echo"]
      writeOut "\ESC[?1049h\ESC[?25l\ESC[?2004h\ESC[2J\ESC[H"
      flushOut
      pure Nothing)
    (\_ -> restore)
    action

writeOut :: String -> IO ()
writeOut = putStr

flushOut :: IO ()
flushOut = hFlush stdout

startKeyReader :: TQueue Key -> IO ()
startKeyReader queue = do
  pendingRef <- newIORef []
  genRef <- newIORef (0 :: Int)
  let loop inPaste = do
        (text, n) <- fdRead stdInput 4096
        if n <= 0
          then pure ()
          else do
            g <- atomicModifyIORef' genRef (\x -> (x + 1, x + 1))
            pending <- readIORef pendingRef
            let incoming = map (fromIntegral . fromEnum) text
            let (keys, rest, paste') = drainKeys [] (pending ++ incoming) inPaste
            mapM_ (atomically . writeTQueue queue) keys
            writeIORef pendingRef rest
            when (rest == [27] && paste' == Nothing) $ do
              _ <- forkIO $ do
                threadDelay 50000
                g' <- readIORef genRef
                when (g' == g) $ do
                  p <- atomicModifyIORef' pendingRef (\x -> ([], x))
                  when (p == [27]) (atomically (writeTQueue queue KEsc))
              pure ()
            loop paste'
  _ <- forkIO (loop Nothing)
  pure ()

drainKeys :: [Key] -> [Word8] -> Maybe [Word8] -> ([Key], [Word8], Maybe [Word8])
drainKeys acc bytes pasteState =
  let (keys, rest, paste') = parseBuffer bytes pasteState
  in if null keys && rest == bytes && paste' == pasteState
       then (acc, rest, paste')
       else drainKeys (acc ++ keys) rest paste'

parseBuffer :: [Word8] -> Maybe [Word8] -> ([Key], [Word8], Maybe [Word8])
parseBuffer bytes pasteState =
  case pasteState of
    Just acc ->
      case findPasteEnd bytes of
        Nothing -> ([], [], Just (acc ++ bytes))
        Just (before, after) ->
          let (keys, rest, paste') = parseNormal after
          in (emitPaste (acc ++ before) ++ keys, rest, paste')
    Nothing -> parseNormal bytes

findPasteEnd :: [Word8] -> Maybe ([Word8], [Word8])
findPasteEnd bytes = go [] bytes
  where
    endMarker = [27, 91, 50, 48, 49, 126]
    go _ [] = Nothing
    go acc rest@(b : bs)
      | endMarker `isPrefixOf` rest = Just (reverse acc, drop (length endMarker) rest)
      | otherwise = go (b : acc) bs

emitPaste :: [Word8] -> [Key]
emitPaste bytes =
  let text = TE.decodeUtf8With TEE.lenientDecode (BS.pack bytes)
  in [KPaste (T.unpack text)]

isPrefixOf :: Eq a => [a] -> [a] -> Bool
isPrefixOf [] _ = True
isPrefixOf _ [] = False
isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys

parseNormal :: [Word8] -> ([Key], [Word8], Maybe [Word8])
parseNormal [] = ([], [], Nothing)
parseNormal bytes@(b : rest)
  | b == 27 = parseEscape bytes
  | b == 13 = ([KEnter], rest, Nothing)
  | b == 10 = ([KCtrl 'j'], rest, Nothing)
  | b == 9 = ([KTab], rest, Nothing)
  | b == 127 || b == 8 = ([KBackspace], rest, Nothing)
  | b == 3 = ([KCtrl 'c'], rest, Nothing)
  | b == 4 = ([KCtrl 'd'], rest, Nothing)
  | b == 12 = ([KCtrl 'l'], rest, Nothing)
  | b == 21 = ([KCtrl 'u'], rest, Nothing)
  | b == 23 = ([KCtrl 'w'], rest, Nothing)
  | b == 1 = ([KCtrl 'a'], rest, Nothing)
  | b == 5 = ([KCtrl 'e'], rest, Nothing)
  | b == 11 = ([KCtrl 'k'], rest, Nothing)
  | b >= 1 && b <= 26 = ([KCtrl (chr (fromIntegral (b + 96)))], rest, Nothing)
  | b < 32 = ([], rest, Nothing)
  | b < 128 = ([KChar (chr (fromIntegral b))], rest, Nothing)
  | otherwise =
      let len = utf8Length b
      in if length bytes < len
           then ([], bytes, Nothing)
           else
             let chunk = take len bytes
                 text = TE.decodeUtf8With TEE.lenientDecode (BS.pack chunk)
             in case T.unpack text of
                  (c : _) -> ([KChar c], drop len bytes, Nothing)
                  [] -> ([], drop len bytes, Nothing)

utf8Length :: Word8 -> Int
utf8Length b
  | b < 0x80 = 1
  | b < 0xE0 = 2
  | b < 0xF0 = 3
  | otherwise = 4

parseEscape :: [Word8] -> ([Key], [Word8], Maybe [Word8])
parseEscape [27] = ([], [27], Nothing)
parseEscape (27 : 91 : rest) =
  case break isFinal rest of
    (_, []) -> ([], 27 : 91 : rest, Nothing)
    (params, finalByte : after) ->
      let paramText = map (chr . fromIntegral) params
          key = csiKey paramText (chr (fromIntegral finalByte))
      in case key of
           Just KPageUp -> ([KPageUp], after, Nothing)
           Just KPageDown -> ([KPageDown], after, Nothing)
           Just k -> ([k], after, Nothing)
           Nothing ->
             if paramText == "200" && finalByte == 126
               then parsePasteStart after
               else ([], after, Nothing)
parseEscape (27 : 79 : rest) =
  case rest of
    (c : after) -> (maybe [] (: []) (ss3Key (chr (fromIntegral c))), after, Nothing)
    [] -> ([], [27, 79], Nothing)
parseEscape (27 : _ : rest) = ([], rest, Nothing)
parseEscape bytes = ([], bytes, Nothing)

parsePasteStart :: [Word8] -> ([Key], [Word8], Maybe [Word8])
parsePasteStart [] = ([], [], Just [])
parsePasteStart rest =
  case findPasteEnd rest of
    Nothing -> ([], [], Just rest)
    Just (before, after) ->
      let (keys, leftover, paste') = parseNormal after
      in (emitPaste before ++ keys, leftover, paste')

isFinal :: Word8 -> Bool
isFinal b = b >= 0x40 && b <= 0x7E

csiKey :: String -> Char -> Maybe Key
csiKey params final =
  case (params, final) of
    (_, 'A') -> Just KUp
    (_, 'B') -> Just KDown
    (_, 'C') -> Just KRight
    (_, 'D') -> Just KLeft
    (_, 'H') -> Just KHome
    (_, 'F') -> Just KEnd
    (_, 'Z') -> Just KShiftTab
    ("1", '~') -> Just KHome
    ("7", '~') -> Just KHome
    ("4", '~') -> Just KEnd
    ("8", '~') -> Just KEnd
    ("3", '~') -> Just KDelete
    ("5", '~') -> Just KPageUp
    ("6", '~') -> Just KPageDown
    _ -> Nothing

ss3Key :: Char -> Maybe Key
ss3Key c = case c of
  'A' -> Just KUp
  'B' -> Just KDown
  'C' -> Just KRight
  'D' -> Just KLeft
  'H' -> Just KHome
  'F' -> Just KEnd
  _ -> Nothing
