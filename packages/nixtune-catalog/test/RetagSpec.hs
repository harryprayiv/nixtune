module RetagSpec (spec) where

import Nixtune.Catalog.Retag
import Test.Hspec

spec :: Spec
spec = describe "writing a file out again with new tags" $ do
  it "copies every stream as it is and says what kind of file to write, the name ending in .tmp" $
    retagArgs "flac" "/q/a.flac" "/r/b.flac.tmp" [ ("title", "So What"), ("MUSICBRAINZ_ALBUMID", "") ]
      `shouldBe` [ "-v", "error", "-nostdin", "-y", "-i", "/q/a.flac", "-map", "0", "-c", "copy", "-map_metadata", "0", "-metadata", "title=So What", "-metadata", "MUSICBRAINZ_ALBUMID=", "-f", "flac", "/r/b.flac.tmp" ]
  it "writes an Ogg file's tags on its audio stream, where it keeps them" $
    retagArgs "opus" "a.opus" "b.tmp" [ ("title", "x") ]
      `shouldBe` [ "-v", "error", "-nostdin", "-y", "-i", "a.opus", "-map", "0", "-c", "copy", "-map_metadata", "0", "-map_metadata:s:a:0", "0:s:a:0", "-metadata:s:a:0", "title=x", "-f", "opus", "b.tmp" ]
  it "writes ID3 2.4 into an MP3, and no line break into any tag" $
    retagArgs "mp3" "a.mp3" "b.tmp" [ ("title", "one\ntwo") ]
      `shouldBe` [ "-v", "error", "-nostdin", "-y", "-i", "a.mp3", "-map", "0", "-c", "copy", "-map_metadata", "0", "-id3v2_version", "4", "-metadata", "title=onetwo", "-f", "mp3", "b.tmp" ]
  it "knows the kinds of file it writes by their extension" $
    map formatOf [ "FLAC", "mp3", "oga", "opus", "m4a" ] `shouldBe` [ Just "flac", Just "mp3", Just "ogg", Just "opus", Nothing ]
  it "writes nothing for a kind of file it does not know" $
    retag "/nowhere/ffmpeg" "a.m4a" "b.tmp" [] `shouldReturn` Left "tags are not written to this kind of file"
