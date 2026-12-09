-- | What the catalog knows of the tracks in the queue and of the one
-- | that is playing: tempo, key, composer and the rest of a Canon.Fact.
-- | The queue's rows show a key and a tempo from it, the mark between
-- | two rows whose keys mix is worked out from it, and the panel beside
-- | the queue shows all of it for the track that is playing (NowView).
-- |
-- | The catalog is asked about the files by name, in one request, when
-- | the set of files changes (Canon.about). Nothing waits on the answer:
-- | a row is drawn without a key until it comes, and for good on a host
-- | with no catalog or a catalog that has not analysed the recording.
module Facts
  ( refresh
  , said
  , factOf
  , forget
  ) where

import Prelude

import Canon (Fact)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), joinWith, split)
import Control.Monad.State (gets)
import Flow (Command(..), Flow, change, emit)
import Types (State, isStream)

-- | The most files one request asks about: the catalog's largest reply.
most :: Int
most = 4000

-- | The files to ask about: every file in the queue and the one that
-- | is playing, each once, in order of name.
wanted :: State -> Array String
wanted st =
  Array.take most
    ( map NonEmpty.head
        ( Array.group
            ( Array.sort
                ( Array.filter (not <<< isStream)
                    (map _.file st.queue <> Array.fromFoldable (map _.file st.current))
                )
            )
        )
    )

-- | Whether every one of `some` is among `all`, both in order and
-- | without repeats. One walk down the two.
within :: Array String -> Array String -> Boolean
within some all = go 0 0
  where
  go i j = case Array.index some i, Array.index all j of
    Nothing, _ -> true
    Just _, Nothing -> false
    Just a, Just b -> case compare a b of
      EQ -> go (i + 1) (j + 1)
      GT -> go i (j + 1)
      LT -> false

-- | Ask the catalog about the queue's files, unless every one of them
-- | was among the files it was last asked about. Called when the queue
-- | or the current track has been read. A queue that has only lost
-- | rows (consume takes one at the end of every track) asks nothing,
-- | and so draws nothing again for an answer it already has. An answer
-- | about a set of files that has since grown is dropped, because the
-- | request for the new set is already out.
refresh :: Flow Unit
refresh = do
  st <- gets _.state
  let
    files = wanted st
    sign = joinWith "\n" files
  case st.caps >>= _.catalogPath of
    Just path | not (Array.null files) && not (within files (split (Pattern "\n") st.knownFor)) -> do
      change _ { knownFor = sign }
      emit (AskAbout path files sign)
    _ -> pure unit

-- | The catalog's answer about the files named by `sign`, or its
-- | silence. An answer about a set of files that has since grown is
-- | dropped, because the request for the new set is already out. Not
-- | answered: the same files are asked about again the next time the
-- | queue is read.
said :: String -> Maybe (Array { file :: String, fact :: Fact }) -> Flow Unit
said sign got = do
  now <- gets _.state.knownFor
  when (now == sign) case got of
    Just rows -> change _ { known = Array.sortWith _.file rows }
    Nothing -> change _ { knownFor = "" }

-- | Forget what was asked, so the next `refresh` asks again: for when
-- | the catalog may know more than it did (the view was opened again).
forget :: Flow Unit
forget = change _ { knownFor = "" }

-- | What the catalog said of one file. The rows are in order of file,
-- | so this is a binary search: a queue of some hundreds of rows looks
-- | every one of them up on every draw.
factOf :: State -> String -> Maybe Fact
factOf st file = go 0 (Array.length st.known - 1)
  where
  go lo hi
    | lo > hi = Nothing
    | otherwise =
        let
          mid = (lo + hi) / 2
        in
          case Array.index st.known mid of
            Nothing -> Nothing
            Just r -> case compare file r.file of
              EQ -> Just r.fact
              LT -> go lo (mid - 1)
              GT -> go (mid + 1) hi
