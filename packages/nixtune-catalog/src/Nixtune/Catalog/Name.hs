-- | What a file is called in the library, from its tags.
--
-- Two names are made here, and both are ports of what the owner ran by
-- hand before (2026-12-24): a file naming script in MusicBrainz Picard,
-- and a shell script, music.sh, that copied Picard's output into the
-- library.
--
-- THE FIRST NAME is Picard's script, to the letter:
--
--   AlbumArtist/Album (Year)/NN [Artist_Album] Title ~uid.ext
--   AlbumArtist/Album (Year)/DD_NN [Artist_Album] Title ~uid.ext   more than one disc
--   AlbumArtist/Artist_Title ~uid.ext                              no album
--
-- where uid is the first eight characters of the MusicBrainz recording
-- id, AlbumArtist falls back to Artist, "(Year)" is there when the
-- file has a date, and the characters / : < > ! @ # ^ & | are taken
-- out of the artist, album and title.
--
-- Three things Picard does around a naming script are done here too,
-- because the names already in the library were made with them:
--
--   * Before the script runs, Picard replaces every "/" in every tag
--     with "_". So AC/DC is filed as AC_DC, and the script's own
--     removal of "/" never finds one.
--   * After it, each part of the path loses the spaces at its ends,
--     and a part that begins with "." begins with "_" instead.
--   * The extension is put in lower case.
--
-- `nixtune-catalog names` makes this name for every file the catalog
-- has and counts how many are called exactly that in the library, so
-- how faithful the port is can be read off the owner's own 80,000
-- files (Shelve.namesChecked).
--
-- A file with no recording id, no title or no artist is given no name.
-- Picard would have written a name with a hole in it; music.sh would
-- then have passed the file over for not ending in "~" and eight hex
-- digits. Here the reason is said and the file stays where it is.
--
-- THE SECOND NAME is music.sh's: the first name, without a " (1)" a
-- file manager added, and with "_~" and the checksum of the whole file
-- before the extension.
module Nixtune.Catalog.Name
  ( Tagged (..)
  , Named (..)
  , taggedFrom
  , named
  , inPattern
  , shelfName
  , Fit (..)
  , fit
  , totalDiscsFrom
  ) where

import Data.ByteString (ByteString)
import Data.Char (isDigit, isHexDigit, isSpace)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Nixtune.Catalog.Probe (Facts (..), leadingNumber)

-- | The tags the name is made from.
data Tagged = Tagged
  { tAlbumArtist, tArtist, tAlbum, tTitle, tDate, tRecording :: !(Maybe Text)
  , tTrack, tDisc, tTotalDiscs :: !(Maybe Int)
  , tExt :: !Text
  -- ^ without the dot
  }
  deriving stock (Eq, Show)

-- | A name: the directories under the library's root, and the file.
data Named = Named
  { nDirs :: ![Text]
  , nFile :: !Text
  }
  deriving stock (Eq, Show)

-- | How many discs, from a tag that says so or from "1/2" in the disc
-- number, which is where ID3 and MP4 keep it.
totalDiscsFrom :: Maybe ByteString -> Maybe ByteString -> Maybe Int
totalDiscsFrom total discTag = case total >>= leadingNumber of
  Just n -> Just n
  Nothing -> discTag >>= (\v -> case T.breakOn "/" (text v) of
    (_, rest) | Just r <- T.stripPrefix "/" rest -> leadingNumber (encodeUtf8 r)
    _ -> Nothing)

text :: ByteString -> Text
text = either (const "") id . decodeUtf8'

-- | The tags of a probed file, for naming it.
taggedFrom :: Facts -> FilePath -> Tagged
taggedFrom f path =
  Tagged
    { tAlbumArtist = text <$> albumArtist f
    , tArtist = text <$> artist f
    , tAlbum = text <$> album f
    , tTitle = text <$> title f
    , tDate = text <$> date f
    , tRecording = text <$> mbRecording f
    , tTrack = track f
    , tDisc = disc f
    , tTotalDiscs = totalDiscsFrom (tag [ "totaldiscs", "disctotal" ]) (tag [ "disc", "discnumber" ])
    , tExt = T.takeWhileEnd (/= '.') (T.pack path)
    }
  where
    tag names = listToMaybe (mapMaybe (`lookup` tags f) names)

-- | A tag that says something.
said :: Maybe Text -> Maybe Text
said v = case v of
  Just t | not (T.null (T.strip t)) -> Just t
  _ -> Nothing

-- | What Picard does to every tag before a naming script sees it.
picards :: Text -> Text
picards = T.replace "/" "_"

-- | The script's own cleaning of the artist, the album and the title.
safe :: Text -> Text
safe = T.filter (`notElem` ("/:<>!@#^&|" :: String))

-- | What Picard does to each part of the path after the script.
part :: Text -> Text
part p = case T.uncons stripped of
  Just ('.', rest) -> T.cons '_' rest
  _ -> stripped
  where
    stripped = T.strip (T.filter (`notElem` ("\0\t\n" :: String)) p)

two :: Int -> Text
two n = let s = T.pack (show n) in T.replicate (2 - T.length s) "0" <> s

-- | The longest name a directory entry can have, in bytes.
longest :: Int
longest = 255

-- | Picard's name for a file, or why it has none.
named :: Tagged -> Either String Named
named t = do
  recording <- maybe (Left "it has no MusicBrainz recording id in its tags") Right (said (tRecording t))
  let uid = T.take 8 recording
  if T.length uid == 8 && T.all isHexDigit uid then Right () else Left "its MusicBrainz recording id is not an id"
  titleSaid <- maybe (Left "it has no title in its tags") Right (said (tTitle t))
  let artistSaid = said (tArtist t)
  folderSaid <- maybe (Left "it has no artist in its tags") Right (case said (tAlbumArtist t) of
    Just a -> Just a
    Nothing -> artistSaid)
  if T.null (tExt t) then Left "its name has no extension" else Right ()
  let clean = safe . picards
      artistName = clean (fromMaybe "" artistSaid)
      titleName = clean titleSaid
      end = " ~" <> uid <> "." <> T.toLower (tExt t)
      name = case said (tAlbum t) of
        Nothing -> Named [ clean folderSaid ] (artistName <> "_" <> titleName <> end)
        Just a ->
          let albumName = clean a
              -- Picard's $year: the year of a date that starts with
              -- one, and nothing of a date that does not.
              year d = let y = T.takeWhile isDigit (T.strip d) in if T.length y == 4 then y else ""
              folder = case said (tDate t) of
                Just d -> albumName <> " (" <> year d <> ")"
                Nothing -> albumName
              discs = case (tTotalDiscs t, tDisc t) of
                (Just n, d) | n > 1 -> maybe "" two d <> "_"
                _ -> ""
              number = maybe "" two (tTrack t)
           in Named [ clean folderSaid, folder ] (discs <> number <> " [" <> artistName <> "_" <> albumName <> "] " <> titleName <> end)
      tidy = Named (map part (nDirs name)) (part (nFile name))
  if any T.null (nDirs tidy)
    then Left "its artist or album is nothing but characters a name cannot have"
    else Right ()
  if any ((> longest - 20) . bytes) (nFile tidy : nDirs tidy)
    then Left "its name would be longer than a file name can be"
    else Right tidy
  where
    bytes = sum . map (\c -> if c < '\x80' then 1 else if c < '\x800' then 2 else if c < '\x10000' then 3 else 4 :: Int) . T.unpack

-- | A stem without a "(1)" at its end: what is before the bracket.
unnumbered :: Text -> Maybe Text
unnumbered stem = do
  r <- T.stripSuffix ")" stem
  let (digits, rest) = T.span isDigit (T.reverse r)
  if T.null digits then Nothing else T.reverse <$> T.stripPrefix "(" rest

-- | A name as its stem and its extension, when it has both.
split :: Text -> Maybe (Text, Text)
split name = case T.breakOnEnd "." name of
  (withDot, ext) | T.length withDot > 1, not (T.null ext) -> Just (T.dropEnd 1 withDot, ext)
  _ -> Nothing

endsInId :: Text -> Bool
endsInId s = T.length s >= 9 && T.all isHexDigit (T.takeEnd 8 s) && T.index s (T.length s - 9) == '~'

-- | Whether music.sh takes a file: its name ends in "~", eight hex
-- digits, perhaps a "(1)" after any spaces, and an extension.
inPattern :: Text -> Bool
inPattern name = case split name of
  Just (stem, _) -> endsInId stem || maybe False (endsInId . T.dropWhileEnd isSpace) (unnumbered stem)
  Nothing -> False

-- | music.sh's name for a file whose whole-file checksum is `crc`:
-- " (1)" off the end, and "_~crc" before the extension.
shelfName :: Text -> Text -> Text
shelfName crc name = case split name of
  Just (stem, ext) -> fromMaybe stem (unnumbered stem >>= T.stripSuffix " ") <> "_~" <> crc <> "." <> ext
  Nothing -> name <> "_~" <> crc

-- | How a file already in the library is named, set against the name
-- its tags would give it now.
data Fit
  = Same
  | OtherFolder !Text
  | OtherName !Text
  -- ^ with the name the tags give
  | Unnamed !String
  | NotShelved
  -- ^ its name does not end in "_~" and a checksum, so it was not
  -- put there by music.sh
  deriving stock (Eq, Show)

-- | Set a file's path under the library's root against its tags.
fit :: Tagged -> Text -> Fit
fit t rel = case split file of
  Just (stem, ext)
    | T.length stem > 10
    , endsInId stem
    , T.index stem (T.length stem - 10) == '_' ->
        case named t of
          Left why -> Unnamed why
          Right n
            | nDirs n /= dirs -> OtherFolder (whole n)
            | nFile n /= T.dropEnd 10 stem <> "." <> ext -> OtherName (whole n)
            | otherwise -> Same
  _ -> NotShelved
  where
    pieces = T.splitOn "/" rel
    dirs = init pieces
    file = last pieces
    whole n = T.intercalate "/" (nDirs n <> [ nFile n ])
