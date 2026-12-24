module ReportSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Report
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.Posix.Process (getProcessID)
import Test.Hspec

report :: Report
report =
  Report
    { files = [ ("probed", 70123), ("found", 412), ("gone", 3) ]
    , sound = [ ("analysed", 1200), ("waiting", 68000) ]
    , wanted = [ ("arrived", 2) ]
    , checked = [ ("verified", 61000), ("suspect", 3100) ]
    , work = [ ("sounds", 80696), ("levels_measured", 4200) ]
    , pace = 5
    , lastPass = Just 1796140800
    , written = 1796144400
    }

spec :: Spec
spec = describe "the status file" $ do
  let ls = B.lines (render report)
      value name = [ B.drop (B.length name + 1) l | l <- ls, (name <> " ") `B.isPrefixOf` l ]
  it "has every stage and every state, with 0 for one that has no rows" $ do
    map (\s -> value ("nixtune_catalog_files{stage=\"" <> s <> "\"}")) stages `shouldBe` [ [ "412" ], [ "70123" ], [ "0" ], [ "3" ] ]
    map (\s -> value ("nixtune_catalog_sound{state=\"" <> s <> "\"}")) sounds `shouldBe` [ [ "68000" ], [ "1200" ], [ "0" ], [ "0" ] ]
    map (\s -> value ("nixtune_catalog_wanted{state=\"" <> s <> "\"}")) wants `shouldBe` [ [ "0" ], [ "0" ], [ "2" ], [ "0" ] ]
    map (\s -> value ("nixtune_catalog_verdict{verdict=\"" <> s <> "\"}")) [ "verified", "plausible", "suspect", "unchecked", "untagged" ] `shouldBe` [ [ "61000" ], [ "0" ], [ "3100" ], [ "0" ], [ "0" ] ]
  it "says how far each slower job has got, with 0 for one that has not begun" $ do
    value "nixtune_catalog_work{what=\"sounds\"}" `shouldBe` [ "80696" ]
    value "nixtune_catalog_work{what=\"levels_measured\"}" `shouldBe` [ "4200" ]
    value "nixtune_catalog_work{what=\"new_held\"}" `shouldBe` [ "0" ]
    length [ () | l <- ls, "nixtune_catalog_work{" `B.isPrefixOf` l ] `shouldBe` length jobs
  it "says the pace, the last whole pass and when it was written" $ do
    value "nixtune_catalog_pace_percent" `shouldBe` [ "5" ]
    value "nixtune_catalog_last_pass_timestamp_seconds" `shouldBe` [ "1796140800" ]
    value "nixtune_catalog_written_timestamp_seconds" `shouldBe` [ "1796144400" ]
  it "says 0 for the last pass when none has finished" $
    [ l | l <- B.lines (render report { lastPass = Nothing }), "nixtune_catalog_last_pass_timestamp_seconds " `B.isPrefixOf` l ] `shouldBe` [ "nixtune_catalog_last_pass_timestamp_seconds 0" ]
  it "is lines Prometheus reads: a comment, or a name, perhaps a label, and a whole number" $ do
    let ok l = "# HELP " `B.isPrefixOf` l || "# TYPE " `B.isPrefixOf` l || sample l
        sample l = case B.words l of
          [ name, n ] -> "nixtune_catalog_" `B.isPrefixOf` name && not (B.null n) && B.all (`elem` ['0' .. '9']) n
          _ -> False
    filter (not . ok) ls `shouldBe` []
  it "never reports a count below nothing" $
    [ l | l <- B.lines (render report { files = [ ("found", -4) ] }), "{stage=\"found\"}" `B.isInfixOf` l ] `shouldBe` [ "nixtune_catalog_files{stage=\"found\"} 0" ]
  it "is written whole, leaving nothing beside it, and says why when it cannot be" $ do
    tmp <- getTemporaryDirectory
    pid <- getProcessID
    let path = tmp <> "/nixtune-catalog-report-" <> show pid <> ".prom"
    write path report `shouldReturn` Nothing
    B.readFile path `shouldReturn` render report
    doesFileExist (path <> ".tmp") `shouldReturn` False
    removeFile path
    problem <- write "/nonexistent-directory/status.prom" report
    problem `shouldSatisfy` maybe False (\m -> take 7 m == "status:")