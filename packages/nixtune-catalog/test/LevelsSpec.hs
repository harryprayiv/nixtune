module LevelsSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Data.Either (isLeft)
import Nixtune.Catalog.Levels
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | What ffmpeg 6 prints for a file, less the lines nothing reads.
printed :: [String] -> B.ByteString
printed figures =
  B.pack . unlines $
    [ "Input #0, flac, from 'a.flac':"
    , "  Stream #0:0: Audio: flac, 44100 Hz, stereo, s16"
    , "[Parsed_astats_0 @ 0x55b2a8975800] Overall"
    , "[Parsed_astats_0 @ 0x55b2a8975800] DC offset: 0.000000"
    ]
      <> map ("[Parsed_astats_0 @ 0x55b2a8975800] " <>) figures
      <> [ "[Parsed_astats_0 @ 0x55b2a8975800] Number of samples: 264600" ]

spec :: Spec
spec = describe "a file's level over its noise floor" $ do
  it "reads the level, the noise floor and the peak ffmpeg prints, and takes one from the other" $ do
    let l = levelsFrom (printed [ "Peak level dB: -0.300000", "RMS level dB: -18.250000", "RMS peak dB: -9.000000", "Noise floor dB: -71.500000", "Noise floor count: 12.000000" ])
    fmap (\x -> (rms x, noise x, top x, rmsPeak x)) l `shouldBe` Right (-18.25, Just (-71.5), -0.3, Just (-9))
    fmap snr l `shouldBe` Right (Just 53.25)
  it "has no noise figure for a file with digital silence in it, and still has the rest" $ do
    let l = levelsFrom (printed [ "Peak level dB: -1.000000", "RMS level dB: -20.000000", "Noise floor dB: -inf" ])
    fmap (\x -> (rms x, noise x, top x)) l `shouldBe` Right (-20, Nothing, -1)
    fmap snr l `shouldBe` Right Nothing
  it "does not take the RMS peak for the RMS level, nor the noise floor's count for the floor" $ do
    let l = levelsFrom (printed [ "RMS peak dB: -3.000000", "RMS level dB: -22.000000", "Peak level dB: -2.000000", "Noise floor count: 99.000000", "Noise floor dB: -60.000000" ])
    fmap (\x -> (rms x, noise x, top x, rmsPeak x)) l `shouldBe` Right (-22, Just (-60), -2, Just (-3))
  it "keeps the rest of what ffmpeg says of the file, and takes no key for the tail of a longer one" $ do
    let l = levelsFrom (printed [ "DC offset: 0.000120", "Peak level dB: -2.000000", "RMS level dB: -22.000000", "RMS peak dB: -3.000000", "RMS trough dB: -64.500000", "Flat factor: 1.250000", "Peak count: 7.000000", "Abs Peak count: 9.000000", "Noise floor dB: -60.000000", "Entropy: 0.812345", "Bit depth: 16/24/24/24" ])
    fmap (\x -> (rmsTrough x, flat x, peakCount x, entropy x, dcOffset x, bits x)) l `shouldBe` Right (Just (-64.5), Just 1.25, Just 7, Just 0.812345, Just 0.00012, Just "16/24/24/24")
    -- An ffmpeg that prints fewer of them leaves those out and still reads the file.
    fmap (\x -> (flat x, bits x, entropy x)) (levelsFrom (printed [ "Peak level dB: -2.000000", "RMS level dB: -22.000000" ])) `shouldBe` Right (Nothing, Nothing, Nothing)
  it "says why when the file is silent or ffmpeg printed no figures" $ do
    levelsFrom (printed [ "Peak level dB: -inf", "RMS level dB: -inf", "Noise floor dB: -inf" ]) `shouldBe` Left "the file is silent"
    levelsFrom "Input #0, flac, from 'a.flac':\n" `shouldSatisfy` isLeft
  it "reads one file's first audio stream, all channels together, and writes nothing" $ do
    arguments "/music/a b.flac" `shouldBe` [ "-hide_banner", "-nostdin", "-v", "info", "-i", "/music/a b.flac", "-map", "0:a:0", "-af", "astats=measure_perchannel=none", "-f", "null", "-" ]
