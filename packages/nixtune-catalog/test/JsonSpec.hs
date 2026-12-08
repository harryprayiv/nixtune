module JsonSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Json
import Test.Hspec
import Test.QuickCheck (Gen, choose, elements, forAll, frequency, listOf, oneof, property, resize, sized)

-- | Any value, of a modest size, its numbers such as six figures hold
-- exactly and its strings of any bytes at all.
anyValue :: Gen Value
anyValue = sized go
  where
    go n
      | n <= 1 = leaf
      | otherwise = frequency [ (2, leaf), (1, Array <$> resize 4 (listOf (go (n `div` 3)))), (1, Object <$> resize 4 (listOf ((,) <$> str <*> go (n `div` 3)))) ]
    leaf = oneof [ pure Null, Bool <$> elements [ True, False ], Number <$> num, String <$> str ]
    num = oneof [ fromIntegral <$> choose (-100000, 100000 :: Int), (/ 1000) . fromIntegral <$> choose (-99999, 99999 :: Int), elements [ 0, 1.5e-7, -2.25e20, 123456 ] ]
    str = B.pack <$> resize 8 (listOf (elements "ab \"\\\n\t\r\1\233/{}[]:,"))

spec :: Spec
spec = describe "JSON" $ do
  it "writes what it reads back as the same value" $
    property $ forAll anyValue $ \v -> parse (render v) == Just v
  it "writes on one line, a number to six figures or to the unit, and what is no number as null" $ do
    render (Object [ ("a", Array [ Number 1, Number (-2.5), Number 0.000123456789, Number 1234567.891, Number 3.0e-9 ]), ("b", String "x\ny\"z"), ("n", Null), ("t", Bool True) ])
      `shouldBe` "{\"a\":[1,-2.5,0.000123457,1234568,3e-9],\"b\":\"x\\ny\\\"z\",\"n\":null,\"t\":true}"
    render (Array [ Number (0 / 0), Number (1 / 0) ]) `shouldBe` "[null,null]"
  it "reads objects, arrays, strings, numbers, true, false and null" $
    parse "{ \"a\": [1, -2.5, 3e2, 1.5E-1], \"b\": {\"c\": \"d\"}, \"t\": true, \"f\": false, \"n\": null, \"e\": [], \"o\": {} }"
      `shouldBe` Just
        ( Object
            [ ("a", Array [ Number 1, Number (-2.5), Number 300, Number 0.15 ])
            , ("b", Object [ ("c", String "d") ])
            , ("t", Bool True)
            , ("f", Bool False)
            , ("n", Null)
            , ("e", Array [])
            , ("o", Object [])
            ]
        )
  it "reads a string's escapes, and a \\u escape as UTF-8" $
    parse "\"a\\\"b\\\\c\\nd\\u00e9\\u266a\"" `shouldBe` Just (String "a\"b\\c\nd\195\169\226\153\170")
  it "reads nan and inf, which a program printing floats may write, as null" $
    parse "[nan, -nan, inf, -inf, NaN, Infinity, -Infinity]" `shouldBe` Just (Array (replicate 7 Null))
  it "reads nothing from what is not JSON" $
    mapM_ (\t -> parse t `shouldBe` Nothing) [ "", "{", "[1,]", "{\"a\" 1}", "{\"a\":1} x", "\"open", "tru", "1.", "[1 2]", "{,}" ]
  it "finds a value by a path of names" $ do
    let doc = parse "{\"rhythm\": {\"bpm\": 120.5}, \"tonal\": {\"key_key\": \"A\"}}"
    (doc >>= at [ "rhythm", "bpm" ] >>= number) `shouldBe` Just 120.5
    (doc >>= at [ "tonal", "key_key" ] >>= text) `shouldBe` Just "A"
    (doc >>= at [ "tonal", "missing" ]) `shouldBe` Nothing
    (doc >>= at [ "rhythm", "bpm", "deeper" ]) `shouldBe` Nothing
  it "takes a list of numbers only when every item is one" $ do
    (parse "[1, 2.5]" >>= numbers) `shouldBe` Just [ 1, 2.5 ]
    (parse "[1, nan]" >>= numbers) `shouldBe` Nothing
    (parse "[1, \"2\"]" >>= numbers) `shouldBe` Nothing
