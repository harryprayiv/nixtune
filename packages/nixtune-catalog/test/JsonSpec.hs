module JsonSpec (spec) where

import Nixtune.Catalog.Json
import Test.Hspec

spec :: Spec
spec = describe "reading JSON" $ do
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
