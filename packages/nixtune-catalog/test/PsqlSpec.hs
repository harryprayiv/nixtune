module PsqlSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Psql (copyLine, uncopyLine)
import Test.Hspec
import Test.QuickCheck

-- | Any bytes but NUL, which PostgreSQL text cannot hold, weighted
-- toward the ones COPY has to escape.
field :: Gen (Maybe B.ByteString)
field = frequency [ (1, pure Nothing), (6, Just . B.pack <$> listOf (frequency [ (3, elements "\\\t\n\r'\";N."), (5, choose ('\1', '\255')) ])) ]

spec :: Spec
spec = describe "COPY's text format" $ do
  it "writes an absent value, a tab, a line end and a backslash so that none can end a field or a row" $
    copyLine [ Just "a\tb", Nothing, Just "c\nd\\e\r", Just "\\N", Just "\\." ] `shouldBe` "a\\tb\t\\N\tc\\nd\\\\e\\r\t\\\\N\t\\\\."
  it "never writes a raw tab, line end or the end-of-data mark inside a field" $ property $ forAll (listOf1 field) $ \row ->
    let line = copyLine row in B.count '\n' line == 0 && B.count '\r' line == 0 && B.count '\t' line == length row - 1 && line /= "\\."
  it "reads back exactly what it wrote" $ property $ forAll (listOf1 field) $ \row ->
    uncopyLine (copyLine row) == row
