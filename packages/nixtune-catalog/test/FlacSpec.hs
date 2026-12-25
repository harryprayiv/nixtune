module FlacSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Flac
import System.Directory (getTemporaryDirectory, removeFile)
import System.Posix.Process (getProcessID)
import Test.Hspec

-- | The first 42 bytes of a FLAC: the marker, a STREAMINFO block's
-- header, its ten bytes of block sizes, eight of format and length,
-- and the MD5 of the decoded audio.
start :: B.ByteString -> B.ByteString
start md5 = "fLaC" <> B.pack [ '\x80', '\0', '\0', '\34' ] <> B.replicate 10 '\1' <> "\x0a\xc4\x42\xf0\0\1\0\0" <> md5

spec :: Spec
spec = describe "what a FLAC says its decoded audio is" $ do
  it "is its format, its length and its MD5, in hex" $
    pcmKeyFrom (start "0123456789abcdef" <> "frames") `shouldBe` Just "0ac442f00001000030313233343536373839616263646566"
  it "is the same for two files that differ only after the first block, and not for another MD5" $ do
    pcmKeyFrom (start "0123456789abcdef" <> "one encoding") `shouldBe` pcmKeyFrom (start "0123456789abcdef" <> "another")
    pcmKeyFrom (start "0123456789abcdef") `shouldNotBe` pcmKeyFrom (start "0123456789abcdeX")
  it "is nothing where the encoder wrote no MD5, for a file that is not a FLAC, and for one cut short" $ do
    pcmKeyFrom (start (B.replicate 16 '\0')) `shouldBe` Nothing
    pcmKeyFrom ("ID3\4\0\0\0\0\0\0" <> B.replicate 40 'x') `shouldBe` Nothing
    pcmKeyFrom (B.take 30 (start "0123456789abcdef")) `shouldBe` Nothing
  it "is read from a file, past an ID3 tag some programs put first" $ do
    pid <- getProcessID
    tmp <- getTemporaryDirectory
    let file = tmp <> "/nixtune-flac-test-" <> show pid
    -- A tag of 300 bytes: the length is four bytes of seven bits each.
    B.writeFile file ("ID3\4\0\0\0\0\2\44" <> B.replicate 300 't' <> start "0123456789abcdef" <> "frames")
    tagged <- pcmKey file
    B.writeFile file (start "0123456789abcdef" <> "frames")
    plain <- pcmKey file
    B.writeFile file "not a flac at all"
    other <- pcmKey file
    removeFile file
    (tagged, plain, other) `shouldBe` (Just "0ac442f00001000030313233343536373839616263646566", Just "0ac442f00001000030313233343536373839616263646566", Nothing)
    pcmKey (file <> "-not-there") `shouldReturn` Nothing
