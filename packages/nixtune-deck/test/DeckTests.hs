-- | The deck's tests.
module Main (main) where

import ConductorSpec qualified
import CurvesSpec qualified
import EngineSpec qualified
import FadesSpec qualified
import GroupSpec qualified
import LevelSpec qualified
import LyricsSpec qualified
import MixerSpec qualified
import MpdLinkSpec qualified
import MuteSpec qualified
import PlaylistsSpec qualified
import RequestsSpec qualified
import RoomDoorSpec qualified
import ScrobbleSpec qualified
import SharedPlaylistsSpec qualified
import StreamOutSpec qualified
import Test.Hspec
import TranslateSpec qualified

main :: IO ()
main = hspec $ do
  describe "Curves" CurvesSpec.spec
  describe "Fades" FadesSpec.spec
  describe "Level" LevelSpec.spec
  describe "Requests" RequestsSpec.spec
  describe "Listens for ListenBrainz" ScrobbleSpec.spec
  describe "Lyrics from LRCLIB" LyricsSpec.spec
  describe "Translate" TranslateSpec.spec
  describe "Mixer" MixerSpec.spec
  describe "Engine" EngineSpec.spec
  describe "Timed levels and mutes" MuteSpec.spec
  describe "A room in a group" GroupSpec.spec
  describe "The room's stream" StreamOutSpec.spec
  describe "Conductor" ConductorSpec.spec
  describe "The room's door" RoomDoorSpec.spec
  describe "Saved playlists kept on the index" PlaylistsSpec.spec
  describe "Saved playlists through the Conductor" SharedPlaylistsSpec.spec
  describe "MpdLink" MpdLinkSpec.spec
