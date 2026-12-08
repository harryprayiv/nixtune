-- | JSON, read and written. Only what the analysis stage needs: the
-- extractor writes its findings as one JSON document (Analyse), this
-- turns that into a value and finds things in it by name, and the part
-- of the document the catalog keeps (Sound.kept) is written back out
-- for the database.
--
-- WHY HERE AND NOT A LIBRARY. The catalog depends on nothing outside
-- GHC's own libraries (Psql says why), and JSON is two pages of code.
--
-- It is lenient where the extractor is: a number written as nan or inf,
-- which JSON does not have and a program printing floats may write, is
-- read as null. Anything else that is not JSON is no value at all.
module Nixtune.Catalog.Json
  ( Value (..)
  , parse
  , at
  , number
  , text
  , numbers
  , render
  ) where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import Data.Char (chr, isAlpha, isDigit, isHexDigit, isSpace, toLower)
import Data.Word (Word8)
import Numeric (readHex, showFFloat, showHex)

data Value
  = Object ![(ByteString, Value)]
  | Array ![Value]
  | String !ByteString
  | Number !Double
  | Bool !Bool
  | Null
  deriving stock (Eq, Show)

-- | A whole document: one value and nothing after it but space.
parse :: ByteString -> Maybe Value
parse input = case value (skip input) of
  Just (v, rest) | B.null (skip rest) -> Just v
  _ -> Nothing

skip :: ByteString -> ByteString
skip = B.dropWhile isSpace

value :: ByteString -> Maybe (Value, ByteString)
value input = case B.uncons input of
  Just ('{', rest) -> members [] (skip rest)
  Just ('[', rest) -> items [] (skip rest)
  Just ('"', rest) -> (\(s, after) -> (String s, after)) <$> string rest
  Just (c, _)
    | isAlpha c -> word input
    | c == '-', Just (d, _) <- B.uncons (B.drop 1 input), isAlpha d -> (\(_, after) -> (Null, after)) <$> word (B.drop 1 input)
    | isDigit c || c == '-' -> numeral input
  _ -> Nothing

-- | true, false, null, and the words a float is printed as when it is
-- not a number.
word :: ByteString -> Maybe (Value, ByteString)
word input =
  let (letters, rest) = B.span isAlpha input
   in case B.map toLower letters of
        "true" -> Just (Bool True, rest)
        "false" -> Just (Bool False, rest)
        "null" -> Just (Null, rest)
        w | w `elem` [ "nan", "inf", "infinity" ] -> Just (Null, rest)
        _ -> Nothing

numeral :: ByteString -> Maybe (Value, ByteString)
numeral input =
  let (digits, rest) = B.span (`elem` ("+-0123456789.eE" :: String)) input
      -- Haskell reads 1.0e-3 and 12, and wants a digit either side of
      -- a point, which JSON does too.
      asRead = case B.unpack digits of
        '-' : more -> reads more >>= \(d, left) -> [ (negate d, left) ]
        more -> reads more
   in case asRead of
        [ (d, "") ] -> Just (Number d, rest)
        _ -> Nothing

-- | The rest of a string, after its opening quote.
string :: ByteString -> Maybe (ByteString, ByteString)
string = go []
  where
    go done input =
      let (plain, rest) = B.break (\c -> c == '"' || c == '\\') input
       in case B.uncons rest of
            Just ('"', after) -> Just (BS.concat (reverse (plain : done)), after)
            Just ('\\', after) -> case B.uncons after of
              Just ('u', hex)
                | B.length hex >= 4
                , B.all isHexDigit (B.take 4 hex)
                , [ (code, "") ] <- readHex (B.unpack (B.take 4 hex)) ->
                    go (utf8 code : plain : done) (B.drop 4 hex)
              Just (c, more) -> go (B.singleton (unescape c) : plain : done) more
              Nothing -> Nothing
            _ -> Nothing
    unescape = \case
      'n' -> '\n'
      't' -> '\t'
      'r' -> '\r'
      'b' -> '\b'
      'f' -> '\f'
      c -> c

-- | One code point as UTF-8. Half of a surrogate pair, which only a
-- character outside the basic plane needs, is written as a question
-- mark: no name the catalog looks for has one.
utf8 :: Int -> ByteString
utf8 code
  | code < 0x80 = B.singleton (chr code)
  | code < 0x800 = BS.pack [ byte (0xC0 .|. (code `shiftR` 6)), tail' code ]
  | code >= 0xD800 && code <= 0xDFFF = "?"
  | otherwise = BS.pack [ byte (0xE0 .|. (code `shiftR` 12)), tail' (code `shiftR` 6), tail' code ]
  where
    byte :: Int -> Word8
    byte = fromIntegral
    tail' n = byte (0x80 .|. (n .&. 0x3F))

members :: [(ByteString, Value)] -> ByteString -> Maybe (Value, ByteString)
members done input = case B.uncons input of
  Just ('}', rest) | null done -> Just (Object [], rest)
  Just ('"', rest) -> do
    (name, after) <- string rest
    (':', afterColon) <- B.uncons (skip after)
    (v, afterValue) <- value (skip afterColon)
    let done' = (name, v) : done
    case B.uncons (skip afterValue) of
      Just (',', more) -> members done' (skip more)
      Just ('}', more) -> Just (Object (reverse done'), more)
      _ -> Nothing
  _ -> Nothing

items :: [Value] -> ByteString -> Maybe (Value, ByteString)
items done input = case B.uncons input of
  Just (']', rest) | null done -> Just (Array [], rest)
  _ -> do
    (v, after) <- value input
    let done' = v : done
    case B.uncons (skip after) of
      Just (',', more) -> items done' (skip more)
      Just (']', more) -> Just (Array (reverse done'), more)
      _ -> Nothing

-- | The value at a path of names, each inside the one before.
at :: [ByteString] -> Value -> Maybe Value
at [] v = Just v
at (name : rest) (Object fields) = lookup name fields >>= at rest
at _ _ = Nothing

-- | A number that is one: not missing, and neither infinite nor the
-- result of a division of nothing by nothing.
number :: Value -> Maybe Double
number = \case
  Number d | not (isNaN d || isInfinite d) -> Just d
  _ -> Nothing

text :: Value -> Maybe ByteString
text = \case
  String s -> Just s
  _ -> Nothing

-- | A list all of whose items are numbers.
numbers :: Value -> Maybe [Double]
numbers = \case
  Array vs -> traverse number vs
  _ -> Nothing

-- | A value as JSON, on one line. A number is written to six
-- significant figures, or to the unit when it has more than six before
-- the point, which is more than any measurement here is good for, and
-- one that is no number at all (a NaN, an infinity) as null,
-- because JSON has no way to write it. A string is written byte for
-- byte as it was read, with what JSON requires escaped.
render :: Value -> ByteString
render = \case
  Null -> "null"
  Bool True -> "true"
  Bool False -> "false"
  Number d
    | isNaN d || isInfinite d -> "null"
    | d == fromInteger (round d) && abs d < 1e15 -> B.pack (show (round d :: Integer))
    | otherwise -> B.pack (sixFigures d)
  String t -> quoted t
  Array vs -> "[" <> B.intercalate "," (map render vs) <> "]"
  Object ms -> "{" <> B.intercalate "," [ quoted k <> ":" <> render v | (k, v) <- ms ] <> "}"
  where
    quoted t = "\"" <> B.concatMap escape t <> "\""
    escape c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _ | c < ' ' -> B.pack ("\\u" <> replicate (4 - length (showHex (fromEnum c) "")) '0' <> showHex (fromEnum c) "")
        | otherwise -> B.singleton c
    -- Six significant figures, as 0.00123457 or 1.23457e-9, without the
    -- noughts a fixed number of places would leave on the end.
    sixFigures d =
      let e = floor (logBase 10 (abs d)) :: Int
       in if e >= -5 && e < 15
            then trim (fixed (max 0 (5 - e)) d)
            else let m = d / (10 ^^ e) in trim (fixed 5 m) <> "e" <> show e
    fixed places d = showFFloat (Just places) d ""
    trim t = if '.' `elem` t then stripDot (reverse (dropWhile (== '0') (reverse t))) else t
    stripDot t = if not (null t) && last t == '.' then init t else t
