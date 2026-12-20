module MCP.Json
  ( JValue (..)
  , parseJson
  , encodeJson
  , (.=)
  , jLookup
  , jLookupStr
  , jLookupInt
  , jLookupBool
  , jLookupArr
  , jLookupObj
  , jAsString
  , jAsInt
  , jAsBool
  , jAsArr
  , jAsObj
  , jStrList
  , jMaybe
  , jIntVal
  , jObjClean
  ) where

import PreludeL
import Data.Char (chr, digitToInt, isHexDigit, ord)
import Data.List (find, intersperse)
import Data.Maybe (fromMaybe)
import Numeric (showHex)
import Text.Parsec
import Text.Parsec.String (Parser)

-- | Minimal RFC 8259 JSON representation.
data JValue
  = JNull
  | JBool !Bool
  | JInt !Integer
  | JFloat !Double
  | JStr !String
  | JArr ![JValue]
  | JObj ![(String, JValue)]
  deriving (Show, Eq)

-- ==========================================================================
-- Helpers
-- ==========================================================================

(.=) :: String -> JValue -> (String, JValue)
k .= v = (k, v)
infixr 8 .=

jIntVal :: Integral a => a -> JValue
jIntVal = JInt . toInteger

jMaybe :: (a -> JValue) -> Maybe a -> JValue
jMaybe _ Nothing  = JNull
jMaybe f (Just x) = f x

jObjClean :: [(String, Maybe JValue)] -> JValue
jObjClean kvs = JObj [(k, v) | (k, Just v) <- kvs]

jLookup :: String -> JValue -> Maybe JValue
jLookup key (JObj kvs) = snd <$> find ((== key) . fst) kvs
jLookup _   _          = Nothing

jAsString :: JValue -> Maybe String
jAsString (JStr s) = Just s
jAsString _        = Nothing

jAsInt :: JValue -> Maybe Int
jAsInt (JInt n)   = Just (fromInteger n)
jAsInt (JFloat d) = if fromInteger (round d) == d then Just (round d) else Nothing
jAsInt _          = Nothing

jAsBool :: JValue -> Maybe Bool
jAsBool (JBool b) = Just b
jAsBool _         = Nothing

jAsArr :: JValue -> Maybe [JValue]
jAsArr (JArr xs) = Just xs
jAsArr _         = Nothing

jAsObj :: JValue -> Maybe [(String, JValue)]
jAsObj (JObj kvs) = Just kvs
jAsObj _          = Nothing

jLookupStr :: String -> JValue -> Maybe String
jLookupStr k v = jLookup k v >>= jAsString

jLookupInt :: String -> JValue -> Maybe Int
jLookupInt k v = jLookup k v >>= jAsInt

jLookupBool :: String -> JValue -> Maybe Bool
jLookupBool k v = jLookup k v >>= jAsBool

jLookupArr :: String -> JValue -> Maybe [JValue]
jLookupArr k v = jLookup k v >>= jAsArr

jLookupObj :: String -> JValue -> Maybe JValue
jLookupObj k v = case jLookup k v of
  Just o@(JObj _) -> Just o
  _               -> Nothing

jStrList :: [String] -> JValue
jStrList = JArr . map JStr

-- ==========================================================================
-- Encoder
-- ==========================================================================

encodeJson :: JValue -> String
encodeJson v = encodeS v ""

encodeS :: JValue -> ShowS
encodeS JNull      = showString "null"
encodeS (JBool b)  = showString (if b then "true" else "false")
encodeS (JInt n)   = shows n
encodeS (JFloat d)
  | isNaN d || isInfinite d = showString "null"
  | otherwise               = shows d
encodeS (JStr s)   = encodeStrS s
encodeS (JArr xs)  = showChar '[' . sepByComma (map encodeS xs) . showChar ']'
encodeS (JObj kvs) = showChar '{' . sepByComma (map encodeKV kvs) . showChar '}'
  where
    encodeKV (k, v) = encodeStrS k . showChar ':' . encodeS v

sepByComma :: [ShowS] -> ShowS
sepByComma = foldr (.) id . intersperse (showChar ',')

encodeStrS :: String -> ShowS
encodeStrS s = showChar '"' . foldr ((.) . escapeChar) id s . showChar '"'

escapeChar :: Char -> ShowS
escapeChar '"'  = showString "\\\""
escapeChar '\\' = showString "\\\\"
escapeChar '\b' = showString "\\b"
escapeChar '\f' = showString "\\f"
escapeChar '\n' = showString "\\n"
escapeChar '\r' = showString "\\r"
escapeChar '\t' = showString "\\t"
escapeChar c
  | ord c < 0x20 =
      let h = showHex (ord c) ""
          pad = replicate (4 - length h) '0' ++ h
      in showString ("\\u" ++ pad)
  | otherwise = showChar c

-- ==========================================================================
-- Parser
-- ==========================================================================

parseJson :: String -> Either String JValue
parseJson input = case parse (ws *> pValue <* ws <* eof) "json" input of
  Left err -> Left (show err)
  Right v  -> Right v

ws :: Parser ()
ws = skipMany (oneOf " \t\n\r")

pValue :: Parser JValue
pValue = choice
  [ pObject
  , pArray
  , JStr <$> pString
  , pNumber
  , JBool True  <$ try (string "true")
  , JBool False <$ try (string "false")
  , JNull       <$ try (string "null")
  ]

pObject :: Parser JValue
pObject = between (char '{' *> ws) (char '}') $ do
  kvs <- pKV `sepBy` (ws *> char ',' *> ws)
  return (JObj kvs)
  where
    pKV = do
      k <- pString
      ws
      _ <- char ':'
      ws
      v <- pValue
      ws
      return (k, v)

pArray :: Parser JValue
pArray = between (char '[' *> ws) (char ']') $ do
  xs <- (pValue <* ws) `sepBy` (char ',' *> ws)
  return (JArr xs)

pString :: Parser String
pString = between (char '"') (char '"') pChars
  where
    pChars = many pChar >>= decodeSurrogates
    pChar = do
      c <- noneOf "\""
      if c == '\\' then pEscape else return c
    pEscape = choice
      [ '"'  <$ char '"'
      , '\\' <$ char '\\'
      , '/'  <$ char '/'
      , '\b' <$ char 'b'
      , '\f' <$ char 'f'
      , '\n' <$ char 'n'
      , '\r' <$ char 'r'
      , '\t' <$ char 't'
      , pUnicodeEscape
      ]
    pUnicodeEscape = do
      _ <- char 'u'
      ds <- count 4 (satisfy isHexDigit)
      let code = foldl (\acc d -> acc * 16 + digitToInt d) 0 ds
      return (chr code)

    -- Combine UTF-16 surrogate pairs from \uD800-\uDBFF followed by \uDC00-\uDFFF
    decodeSurrogates [] = return []
    decodeSurrogates (c1:c2:rest)
      | ord c1 >= 0xD800 && ord c1 <= 0xDBFF && ord c2 >= 0xDC00 && ord c2 <= 0xDFFF =
          let hi = ord c1 - 0xD800
              lo = ord c2 - 0xDC00
              cp = 0x10000 + hi * 0x400 + lo
          in (chr cp :) <$> decodeSurrogates rest
    decodeSurrogates (c:rest) = (c :) <$> decodeSurrogates rest

pNumber :: Parser JValue
pNumber = do
  sign <- option "" (string "-")
  intPart <- choice
    [ string "0"
    , (:) <$> oneOf "123456789" <*> many digit
    ]
  fracPart <- option "" ((:) <$> char '.' <*> many1 digit)
  expPart <- option "" $ do
    e <- oneOf "eE"
    s <- option "" (string "+" <|> string "-")
    ds <- many1 digit
    return (e : s ++ ds)
  let raw = sign ++ intPart ++ fracPart ++ expPart
  if null fracPart && null expPart
    then case reads raw of
      [(n, "")] -> return (JInt n)
      _         -> fail ("invalid integer: " ++ raw)
    else case reads raw of
      [(d, "")] -> return (JFloat d)
      _         -> fail ("invalid float: " ++ raw)
