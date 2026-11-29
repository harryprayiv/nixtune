-- | The two laws and the envelopes that carry them.
module FadesSpec (spec) where

import Nixtune.Deck.Fades
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  it "keeps the room's power steady through a crossfade" $ property $ \(Positive (n :: Int)) ->
    let len = n + 1
        coming = fadeTo Crossfade 0 1 0 len
        going = fadeTo Crossfade 1 0 0 len
     in all (\f -> abs (gainAt coming f ^ (2 :: Int) + gainAt going f ^ (2 :: Int) - 1) < 1.0e-9) [0 .. len]

  it "reaches its end exactly and stays there" $ do
    let e = fadeTo Solo 1 0 100 320
    gainAt e 100 `shouldBe` 1
    gainAt e 420 `shouldBe` 0
    gainAt e 9999 `shouldBe` 0
    envelopeDone e 420 `shouldBe` True
    envelopeDone e 419 `shouldBe` False

  it "fades alone so the loudness falls evenly" $ do
    let e = fadeTo Solo 1 0 0 1000
    -- Half way, half as loud: amplitude 0.5^(5/3).
    abs (gainAt e 500 - 0.5 ** (5 / 3)) `shouldSatisfy` (< 1.0e-9)

  it "turns a fade around from the gain it has, under either law" $ property $ \(Small (i :: Int)) (Positive n) ->
    let g = fromIntegral (abs i `mod` 1001) / 1000
     in all
          (\law -> abs (gainAt (fadeTo law g 0 7 (n + 1)) 7 - g) < 1.0e-9 && abs (gainAt (fadeTo law g 1 7 (n + 1)) 7 - g) < 1.0e-9)
          [Crossfade, Solo]

  it "says which way it goes" $ do
    envelopeRises (fadeTo Crossfade 0 1 0 10) 5 `shouldBe` True
    envelopeRises (fadeTo Crossfade 0 1 0 10) 10 `shouldBe` False
    envelopeFalls (fadeTo Crossfade 1 0 0 10) `shouldBe` True
    envelopeFalls steady `shouldBe` False
