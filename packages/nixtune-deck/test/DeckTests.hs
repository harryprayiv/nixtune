-- | The deck's tests.
module Main (main) where

import ConductorSpec qualified
import CurvesSpec qualified
import EngineSpec qualified
import FadesSpec qualified
import LevelSpec qualified
import MixerSpec qualified
import MpdLinkSpec qualified
import MuteSpec qualified
import RequestsSpec qualified
import Test.Hspec
import TranslateSpec qualified

main :: IO ()
main = hspec $ do
  describe "Curves" CurvesSpec.spec
  describe "Fades" FadesSpec.spec
  describe "Level" LevelSpec.spec
  describe "Requests" RequestsSpec.spec
  describe "Translate" TranslateSpec.spec
  describe "Mixer" MixerSpec.spec
  describe "Engine" EngineSpec.spec
  describe "Timed levels and mutes" MuteSpec.spec
  describe "Conductor" ConductorSpec.spec
  describe "MpdLink" MpdLinkSpec.spec