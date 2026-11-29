-- | The deck's tests.
module Main (main) where

import EngineSpec qualified
import ConductorSpec qualified
import MixerSpec qualified
import RequestsSpec qualified
import ShapeSpec qualified
import Test.Hspec
import TranslateSpec qualified

main :: IO ()
main = hspec $ do
  describe "Shape" ShapeSpec.spec
  describe "Requests" RequestsSpec.spec
  describe "Translate" TranslateSpec.spec
  describe "Mixer" MixerSpec.spec
  describe "Engine" EngineSpec.spec
  describe "Conductor" ConductorSpec.spec
