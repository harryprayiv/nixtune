-- | JSON, read. Only what the analysis stage needs: the extractor
-- writes its findings as one JSON document (Analyse), and this turns
-- that into a value and finds things in it by name.
--
-- WHY HERE AND NOT A LIBRARY. The catalog depends on nothing outside
-- GHC's own libraries (Psql says why), and reading JSON is a page of
-- code. It reads; nothing here writes JSON.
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
  ) where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import Data.Char (chr, isAlpha, isDigit, isHexDigit, isSpace, toLower)
import Data.Word (Word8)
import Numeric (readHex)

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
