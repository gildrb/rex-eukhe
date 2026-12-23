module EukheRex.Json
  ( JValue(..)
  , parseJson
  , encodeJson
  , jLookup
  , jAt
  , jString
  , jNumber
  , jInt
  , jBool
  , jArray
  , jObject
  ) where

import Data.Char (chr, isDigit, isHexDigit, ord)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Numeric (readHex, showHex)
import Text.Parsec
import Text.Parsec.String (Parser)

data JValue
  = JNull
  | JBool Bool
  | JNum Double
  | JStr String
  | JArr [JValue]
  | JObj (Map String JValue)
  deriving (Eq, Show)

parseJson :: String -> Either String JValue
parseJson input = case parse (spaces *> value <* spaces <* eof) "" input of
  Left err -> Left (show err)
  Right v -> Right v

value :: Parser JValue
value = choice
  [ string "null" *> pure JNull
  , string "true" *> pure (JBool True)
  , string "false" *> pure (JBool False)
  , JNum <$> number
  , JStr <$> stringLit
  , JArr <$> array
  , JObj . Map.fromList <$> object
  ]

number :: Parser Double
number = do
  neg <- option False (char '-' *> pure True)
  intPart <- many1 digit
  frac <- option "" (char '.' *> ((:) <$> digit <*> many digit))
  expo <- option "" exponentPart
  let text =
        (if neg then "-" else "")
          ++ intPart
          ++ (if null frac then "" else '.' : frac)
          ++ expo
  pure (read text)
  where
    exponentPart = do
      e <- oneOf "eE"
      s <- option "" ((: "") <$> oneOf "+-")
      ds <- many1 digit
      pure (e : s ++ ds)

stringLit :: Parser String
stringLit = char '"' *> many charLit <* char '"'
  where
    charLit = do
      c <- noneOf ['"', '\\']
      pure c
      <|> (char '\\' *> escapeChar)
    escapeChar = do
      c <- anyChar
      case c of
        '"' -> pure '"'
        '\\' -> pure '\\'
        '/' -> pure '/'
        'b' -> pure '\b'
        'f' -> pure '\f'
        'n' -> pure '\n'
        'r' -> pure '\r'
        't' -> pure '\t'
        'u' -> unicodeEscape
        _ -> fail ("bad escape: \\" ++ [c])
    unicodeEscape = do
      hex <- count 4 hexDigit
      case readHex hex of
        [(n, "")] -> pure (chr n)
        _ -> fail "bad unicode escape"

array :: Parser [JValue]
array = char '[' *> spaces *> sepBy (value <* spaces) (char ',' *> spaces) <* char ']'

object :: Parser [(String, JValue)]
object = char '{' *> spaces *> pairs <* char '}'
  where
    pairs = sepBy pair (char ',' *> spaces)
    pair = do
      key <- stringLit
      spaces
      _ <- char ':'
      spaces
      val <- value
      spaces
      pure (key, val)

encodeJson :: JValue -> String
encodeJson JNull = "null"
encodeJson (JBool True) = "true"
encodeJson (JBool False) = "false"
encodeJson (JNum n)
  | isNaN n || isInfinite n = "null"
  | fromIntegral (round n :: Integer) == n = show (round n :: Integer)
  | otherwise = show n
encodeJson (JStr s) = '"' : concatMap escapeChar s ++ "\""
  where
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c
      | ord c < 0x20 = "\\u" ++ pad 4 (showHex (ord c) "")
      | otherwise = [c]
    pad n s = replicate (n - length s) '0' ++ s
encodeJson (JArr xs) = "[" ++ intercalate "," (map encodeJson xs) ++ "]"
encodeJson (JObj m) =
  "{" ++ intercalate "," [encodeJson (JStr k) ++ ":" ++ encodeJson v | (k, v) <- Map.toList m] ++ "}"

jLookup :: String -> JValue -> Maybe JValue
jLookup key (JObj m) = Map.lookup key m
jLookup _ _ = Nothing

jAt :: [String] -> JValue -> Maybe JValue
jAt [] value = Just value
jAt (k : rest) value = jLookup k value >>= jAt rest

jString :: JValue -> Maybe String
jString (JStr s) = Just s
jString _ = Nothing

jNumber :: JValue -> Maybe Double
jNumber (JNum n) = Just n
jNumber _ = Nothing

jInt :: JValue -> Maybe Int
jInt v = round <$> jNumber v

jBool :: JValue -> Maybe Bool
jBool (JBool b) = Just b
jBool _ = Nothing

jArray :: JValue -> Maybe [JValue]
jArray (JArr xs) = Just xs
jArray _ = Nothing

jObject :: JValue -> Maybe (Map String JValue)
jObject (JObj m) = Just m
jObject _ = Nothing
