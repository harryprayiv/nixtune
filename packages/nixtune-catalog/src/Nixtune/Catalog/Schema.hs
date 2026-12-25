-- | The catalog's tables, as the SQL that makes them. Every statement
-- can be run again on a database that already has them.
--
--   files    one row for each audio file ever seen under a root, with
--            the stage it is at: found (seen, not read yet), probed,
--            failed (the probe could not read it), gone (no longer
--            there). A row is never deleted, so what was known about a
--            file is still known when the NAS comes back.
--   tracks   what a probed file is: the tags the catalog has columns
--            for, the format, and the audio id.
--   tags     every tag of every probed file, by normal name.
--   sound    what an analysis found in a recording: tempo, key, and the
--            rest of Sound.Traits, or why it could not be analysed. One
--            row for each audio id, not for each file, so two copies of
--            one rip are analysed once and a retag is not analysed
--            again (Catalog, the ANALYSE stage).
--   wanted   tracks somebody wants that the library lacks, and how far
--            the fetch command has got with each (Catalog, rule Fetch).
--   prints   a recording's fingerprint, in both its forms (Print), or
--            why none could be made. One row for each audio id.
--   asked    that AcoustID has been asked what a sound is, and
--   heard_as what it answered: the recordings it has that sound linked
--            to, each with the score of the match (Ask).
--   recordings  what MusicBrainz says a recording id in the tags stands
--            for: its length, its title, the editors' note, and the id
--            it answers to now if it has been merged (Ask).
--   albums   what MusicBrainz says of a release group in the tags: the
--            year the album first came out and how many tracks it had
--            then (Ask.firstPressed), and
--   pressings every release of it, with how many tracks each disc has.
--            Together they say whether a track is on the album as it
--            first came out or is something a later edition added
--            (Api, /v1/extras).
--   twins    how alike two sounds are that are tagged as one recording
--            (Print.likeness), each pair once, the lesser id first.
--   verdicts whether each file is believably the recording its tags
--            say, and why (Verdict). Written again from the tables
--            above on every pass, so it never holds anything they do
--            not.
--   shelved  what became of each new file that was to be put into the
--            library (Shelve): shelved, a duplicate, the same sound as
--            a library file under other bytes, held in the queue
--            for want of tags, or failed, and why.
--   meta     the schema's version and the walk counter.
module Nixtune.Catalog.Schema
  ( schema
  , version
  , albumsWantedTable
  ) where

import Data.ByteString (ByteString)

version :: Int
version = 1

schema :: [ByteString]
schema =
  [ "create table if not exists meta (key text primary key, value text not null)"
  , "insert into meta (key, value) values ('schema', '1') on conflict (key) do nothing"
  , "insert into meta (key, value) values ('walk', '0') on conflict (key) do nothing"
  , "create table if not exists files (\
    \ path text primary key,\
    \ root text not null,\
    \ rel text not null,\
    \ size bigint not null,\
    \ mtime bigint not null,\
    \ name_crc text,\
    \ stage text not null check (stage in ('found', 'probed', 'failed', 'gone')),\
    \ error text,\
    \ seen_walk bigint not null,\
    \ first_seen timestamptz not null default now(),\
    \ probed_at timestamptz)"
  , "create index if not exists files_stage on files (stage)"
  , "create index if not exists files_name_crc on files (name_crc)"
  -- What the api looks a file up by (Api): its path under its root,
  -- which is the name a player's MPD has for it.
  , "create index if not exists files_rel on files (rel)"
  , "create table if not exists tracks (\
    \ path text primary key references files (path) on delete cascade,\
    \ audio_id text not null,\
    \ title text, artist text, album_artist text, album text,\
    \ date text, original_date text, genre text,\
    \ disc integer, track integer,\
    \ duration_ms integer, codec text, sample_rate integer, bits integer, channels integer, bit_rate integer,\
    \ mb_recording text, mb_track text, mb_release text, mb_release_group text,\
    \ mb_artist text, mb_album_artist text, isrc text)"
  , "create index if not exists tracks_audio_id on tracks (audio_id)"
  , "create index if not exists tracks_mb_recording on tracks (mb_recording)"
  , "create index if not exists tracks_mb_release_group on tracks (mb_release_group)"
  -- A track's place in its edition is reckoned from the other tracks
  -- of the same release (Api.placeSql), for every row of a page that
  -- asks for marks. Without this each such row read the whole table.
  , "create index if not exists tracks_mb_release on tracks (mb_release)"
  , "create index if not exists tracks_album on tracks (album_artist, album, disc, track)"
  , "create index if not exists tracks_isrc on tracks (isrc)"
  , "create table if not exists tags (\
    \ path text not null references files (path) on delete cascade,\
    \ key text not null,\
    \ value text not null,\
    \ primary key (path, key))"
  , "create index if not exists tags_key_value on tags (key, left(value, 200))"
  , "create table if not exists sound (\
    \ audio_id text primary key,\
    \ state text not null check (state in ('analysed', 'failed')),\
    \ error text,\
    \ bpm real, key text, scale text, camelot text, wheel smallint, minor boolean,\
    \ key_strength real, loudness real, danceability real, dynamics real,\
    \ timbre real[],\
    \ analysed_at timestamptz not null default now())"
  -- What version 2 of the analysis added (Sound.analysisVersion). A
  -- row from before it has analysis 1 and none of the rest, and is
  -- analysed again in its turn. `tried_at` is when a recording was last
  -- put through the analysis, whether or not that worked: a recording
  -- with an earlier analysis whose new one fails keeps the earlier one
  -- and is not tried again for thirty days.
  , "alter table sound add column if not exists analysis smallint not null default 1"
  , "alter table sound add column if not exists tried_at timestamptz"
  , "alter table sound add column if not exists lufs real"
  , "alter table sound add column if not exists lra real"
  , "alter table sound add column if not exists peak real"
  , "alter table sound add column if not exists seconds real"
  , "alter table sound add column if not exists lead real"
  , "alter table sound add column if not exists tail real"
  , "alter table sound add column if not exists loud_in real"
  , "alter table sound add column if not exists loud_out real"
  , "alter table sound add column if not exists profile real[]"
  , "alter table sound add column if not exists onset_rate real"
  , "alter table sound add column if not exists brightness real"
  , "alter table sound add column if not exists detail jsonb"
  -- Which way of choosing among the extractor's estimates of the key
  -- this row's key was chosen by (Sound.keyRule).
  , "alter table sound add column if not exists key_rule smallint not null default 0"
  , "create index if not exists sound_lufs on sound (lufs)"
  , "create index if not exists sound_bpm on sound (bpm)"
  , "create index if not exists sound_wheel on sound (wheel, minor)"
  , "create table if not exists wanted (\
    \ id bigserial primary key,\
    \ mb_recording text, isrc text, artist text, title text, album text,\
    \ source text not null default 'hand',\
    \ source_ref text not null default '',\
    \ state text not null default 'wanted' check (state in ('wanted', 'asked', 'arrived', 'failed')),\
    \ tries integer not null default 0,\
    \ note text,\
    \ added_at timestamptz not null default now(),\
    \ asked_at timestamptz)"
  , "create unique index if not exists wanted_once on wanted (source, source_ref, coalesce(mb_recording, ''), coalesce(isrc, ''), coalesce(artist, ''), coalesce(title, ''))"
  , "create table if not exists prints (\
    \ audio_id text primary key,\
    \ state text not null check (state in ('printed', 'failed')),\
    \ error text,\
    \ seconds integer,\
    \ compact text,\
    \ frames integer[],\
    \ printed_at timestamptz not null default now())"
  , "create table if not exists asked (\
    \ audio_id text primary key,\
    \ state text not null check (state in ('answered', 'failed')),\
    \ error text,\
    \ asked_at timestamptz not null default now())"
  -- A sound AcoustID knows with no recording linked to it is a row
  -- with an empty mb_recording.
  , "create table if not exists heard_as (\
    \ audio_id text not null,\
    \ acoustid text not null,\
    \ mb_recording text not null,\
    \ score real not null,\
    \ seconds real, title text, artist text, sources integer,\
    \ primary key (audio_id, acoustid, mb_recording))"
  , "create index if not exists heard_as_recording on heard_as (mb_recording)"
  , "create table if not exists recordings (\
    \ mb_recording text primary key,\
    \ state text not null check (state in ('known', 'unknown', 'failed')),\
    \ now_id text,\
    \ length_ms integer, title text, note text,\
    \ error text,\
    \ asked_at timestamptz not null default now())"
  -- What MusicBrainz says of a release group in the tags: the year it
  -- first came out and how many tracks it had then (Ask.firstPressed).
  , "create table if not exists albums (\
    \ mb_release_group text primary key,\
    \ state text not null check (state in ('known', 'unknown', 'failed')),\
    \ first_year integer, tracks integer,\
    \ error text,\
    \ asked_at timestamptz not null default now())"
  -- Every release of those groups, with how many tracks each of its
  -- discs has, in order: where a track falls in its own edition.
  , "create table if not exists pressings (\
    \ mb_release text primary key,\
    \ mb_release_group text not null,\
    \ date text, official boolean not null,\
    \ media integer[] not null)"
  , "create index if not exists pressings_group on pressings (mb_release_group)"
  -- The release groups a page has asked about that MusicBrainz has not
  -- been asked about yet (Api, /v1/extras). They are asked before
  -- anything else and taken out when they have been (Verify).
  , albumsWantedTable
  -- How far a sound stands over its own noise floor (Levels), for
  -- every sound: `rms`, `noise` and
  -- `peak` in dB below full scale. `noise` is null where the file has
  -- digital silence in it and so no floor to measure.
  , "create table if not exists levels (\
    \ audio_id text primary key,\
    \ state text not null check (state in ('measured', 'failed')),\
    \ error text,\
    \ rms real, noise real, peak real,\
    \ measured_at timestamptz not null default now())"
  -- The rest of what ffmpeg says of the file as a whole (Levels).
  , "alter table levels add column if not exists rms_peak real"
  , "alter table levels add column if not exists rms_trough real"
  , "alter table levels add column if not exists flat real"
  , "alter table levels add column if not exists peak_count real"
  , "alter table levels add column if not exists entropy real"
  , "alter table levels add column if not exists dc_offset real"
  , "alter table levels add column if not exists bits text"
  , "create table if not exists twins (\
    \ a text not null,\
    \ b text not null,\
    \ likeness real,\
    \ primary key (a, b))"
  , "create index if not exists twins_b on twins (b)"
  , "create table if not exists verdicts (\
    \ path text primary key references files (path) on delete cascade,\
    \ verdict text not null check (verdict in ('verified', 'plausible', 'suspect', 'unchecked', 'untagged')),\
    \ reasons text not null default '',\
    \ judged_at timestamptz not null default now())"
  , "create index if not exists verdicts_verdict on verdicts (verdict)"
  -- Whether a suspect's sound is against its tags, or only its length
  -- (Verdict.bySound).
  , "alter table verdicts add column if not exists by_sound boolean not null default false"
  -- `path` is where the file was found: in the queue for one held
  -- there, in the renamed directory for the rest.
  , "create table if not exists shelved (\
    \ path text primary key,\
    \ came_from text,\
    \ state text not null check (state in ('shelved', 'duplicate', 'held', 'failed')),\
    \ reason text not null default '',\
    \ shelved_as text,\
    \ crc text,\
    \ at timestamptz not null default now())"
  , "create index if not exists shelved_state on shelved (state)"
  -- same_sound was added to the states after the table was first made.
  , "alter table shelved drop constraint if exists shelved_state_check"
  , "alter table shelved add constraint shelved_state_check check (state in ('shelved', 'duplicate', 'same_sound', 'held', 'failed'))"
  ]
-- | The table of albums a page is waiting to hear about. By itself as
-- well as in `schema`, because the api writes to it and may be started
-- before the service that makes the rest has run.
albumsWantedTable :: ByteString
albumsWantedTable =
  "create table if not exists albums_wanted (\
  \ mb_release_group text primary key,\
  \ wanted_at timestamptz not null default now())"
