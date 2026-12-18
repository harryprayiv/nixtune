module VerdictSpec (spec) where

import Nixtune.Catalog.Verdict
import Test.Hspec
import Test.QuickCheck

studio, other :: Evidence -> Evidence
studio e = e { sounded = Sounded [ ("r1", 0.97) ] }
other e = e { sounded = Sounded [ ("r9", 0.97), ("r8", 0.95) ] }

-- | A file of 4:11 tagged as r1, with nobody asked.
bare :: Evidence
bare = Evidence (Just "r1") (Just 251000) NotAsked Unasked 0 0 False

known :: Int -> Evidence -> Evidence
known ms e = e { recorded = Recorded "r1" (Just ms) }

verdictOf :: Evidence -> Verdict
verdictOf = fst . judge

spec :: Spec
spec = describe "the verdict" $ do
  it "is untagged with no recording id, whatever else is known" $ do
    verdictOf bare { tagged = Nothing } `shouldBe` Untagged
    verdictOf (studio (known 251000 bare)) { tagged = Just "" } `shouldBe` Untagged
  it "is unchecked until a witness has been asked" $
    judge bare `shouldBe` (Unchecked, [])
  it "is verified when the length agrees, AcoustID agrees and no twin differs" $ do
    judge (studio (known 252500 bare)) `shouldBe` (Verified, [])
    verdictOf (studio (known 252500 bare)) { alike = 2 } `shouldBe` Verified
  it "is suspect when the file runs much longer than the recording, even with AcoustID agreeing" $ do
    let (v, why) = judge (studio (known 251000 bare { fileMs = Just 312000 }))
    v `shouldBe` Suspect
    why `shouldBe` [ "it runs 5:12 and the recording it is tagged as runs 4:11" ]
  it "tells a suspect whose sound is against its tags from one doubted on its length alone, by judge's own reasons" $ do
    let against = bySound . snd . judge
    -- Length only: AcoustID agreeing, unknown or not asked.
    against (studio (known 251000 bare { fileMs = Just 312000 })) `shouldBe` False
    against (known 251000 bare { fileMs = Just 312000 }) `shouldBe` False
    against (known 251000 bare { fileMs = Just 312000, sounded = Sounded [] }) `shouldBe` False
    -- Sound: AcoustID names another recording, the twins disagree, no such recording.
    against (other (known 258000 bare)) `shouldBe` True
    against (other (known 251000 bare { fileMs = Just 312000 })) `shouldBe` True
    against (studio (known 251000 bare)) { alike = 0, unlike = 3 } `shouldBe` True
    against (studio bare { recorded = NoSuch }) `shouldBe` True
    bySound [] `shouldBe` False
  it "is suspect when MusicBrainz knows no recording with the id" $
    verdictOf (studio bare { recorded = NoSuch }) `shouldBe` Suspect
  it "is plausible when only the length has spoken, and it agrees" $ do
    let (v, why) = judge (known 251000 bare)
    v `shouldBe` Plausible
    why `shouldBe` [ "AcoustID has not been asked about this sound" ]
  it "is plausible when AcoustID does not know the sound" $ do
    verdictOf (known 251000 bare) { sounded = Sounded [] } `shouldBe` Plausible
    verdictOf (known 251000 bare) { sounded = Sounded [ ("r9", 0.5) ] } `shouldBe` Plausible
    verdictOf (known 251000 bare) { sounded = Sounded [ ("", 0.99) ] } `shouldBe` Plausible
  it "is plausible when AcoustID names other recordings and the length agrees" $
    verdictOf (other (known 251000 bare)) `shouldBe` Plausible
  it "is suspect when AcoustID names other recordings and the length does not agree" $ do
    verdictOf (other (known 258000 bare)) `shouldBe` Suspect
    verdictOf (other bare { recorded = Recorded "r1" Nothing }) `shouldBe` Suspect
    verdictOf (other bare) `shouldBe` Suspect
  it "takes the id a merged recording answers to now as the tagged one" $
    verdictOf (bare { recorded = Recorded "r9" (Just 251000), sounded = Sounded [ ("r9", 0.9) ] }) `shouldBe` Verified
  it "says nothing either way for a length between close and far" $ do
    let (v, why) = judge (studio (known 258000 bare))
    v `shouldBe` Plausible
    why `shouldBe` [ "its length is 7 s from the recording's, which is neither close nor far" ]
  it "allows a long recording more seconds than a short one" $ do
    verdictOf (studio bare { fileMs = Just 1209000, recorded = Recorded "r1" (Just 1200000) }) `shouldBe` Verified
    verdictOf (studio bare { fileMs = Just 69000, recorded = Recorded "r1" (Just 60000) }) `shouldBe` Plausible
    -- Eleven seconds on a minute differs, which with AcoustID agreeing
    -- is no longer enough. Thirty-one is far off, which is.
    verdictOf (studio bare { fileMs = Just 71000, recorded = Recorded "r1" (Just 60000) }) `shouldBe` Plausible
    verdictOf (studio bare { fileMs = Just 91000, recorded = Recorded "r1" (Just 60000) }) `shouldBe` Suspect
  it "is suspect for the one sound that is unlike the others tagged as its recording" $ do
    let (v, why) = judge (studio (known 251000 bare)) { alike = 0, unlike = 3 }
    v `shouldBe` Suspect
    why `shouldBe` [ "it sounds unlike 3 of the 3 other sounds tagged as this recording" ]
  it "does not hold one odd twin against the others" $
    verdictOf (studio (known 251000 bare)) { alike = 2, unlike = 1 } `shouldBe` Verified
  it "does not choose between two sounds that differ: both are plausible, with the reason" $ do
    let (v, why) = judge (studio (known 251000 bare)) { alike = 0, unlike = 1 }
    v `shouldBe` Plausible
    why `shouldBe` [ "one other sound is tagged as this recording and the two are different performances, so one of them is mistagged" ]
  describe "a length that differs and is not far off (the owner's suspects, 2026-12-18)" $ do
    -- 101 Strings, Gigi: 4:06 against 3:53, and nothing else known.
    it "does not make a file suspect by itself" $ do
      let (v, why) = judge (known 233000 bare { fileMs = Just 246000 })
      v `shouldBe` Plausible
      why `shouldBe` [ "it runs 4:06 and the recording it is tagged as runs 3:53", "AcoustID has not been asked about this sound" ]
    -- Amy Winehouse, I Heard Love Is Blind: 2:27 against 2:10, and
    -- AcoustID knows the sound as the take from the Concorde.
    it "does with AcoustID knowing the sound as something else" $
      verdictOf (other (known 130000 bare { fileMs = Just 147000 })) `shouldBe` Suspect
    it "does with the one other file tagged as the recording being another performance" $
      verdictOf (studio (known 130000 bare { fileMs = Just 147000 })) { unlike = 1 } `shouldBe` Suspect
    -- Bjork, Where Is the Line: 0:08 against 4:41. Bruford, Feels Good
    -- to Me: 47:12 against 3:54.
    it "still does by itself when it is far off: thirty seconds, or a fifth" $ do
      verdictOf (known 281000 bare { fileMs = Just 8000 }) `shouldBe` Suspect
      verdictOf (studio (known 234000 bare { fileMs = Just 2832000 })) `shouldBe` Suspect
      verdictOf (known 251000 bare { fileMs = Just (251000 + far 251000 + 1) }) `shouldBe` Suspect
      verdictOf (known 251000 bare { fileMs = Just (251000 + far 251000) }) `shouldBe` Plausible
      map far [ 60000, 150000, 600000 ] `shouldBe` [ 30000, 30000, 120000 ]
  describe "AcoustID knowing the sound under another id with the file's own title" $ do
    -- Benny Goodman, Undecided, known as Benny Goodman and His
    -- Orchestra's Undecided, 4 s from the recording's length.
    it "is not the sound being against the tags" $ do
      let (v, why) = judge (other (known 251000 bare { fileMs = Just 258000 })) { namesake = True }
      v `shouldBe` Plausible
      why `shouldBe` [ "its length is 7 s from the recording's, which is neither close nor far", "AcoustID knows this sound under another id with the same title" ]
      bySound why `shouldBe` False
      -- Without the title it was suspect, and still is.
      verdictOf (other (known 251000 bare { fileMs = Just 258000 })) `shouldBe` Suspect
    it "does not make a file verified, and does not save one whose length is far off" $ do
      verdictOf (other (known 251000 bare)) { namesake = True } `shouldBe` Plausible
      verdictOf (other (known 251000 bare { fileMs = Just 312000 })) { namesake = True } `shouldBe` Suspect
    it "takes two titles for one by their letters and digits, and keeps what stands in brackets" $ do
      sameTitle "Don\226\128\153t Leave the Light On Baby" "Don't Leave the Light on Baby" `shouldBe` True
      sameTitle "Qu\195\169 Onda Guero" "Qu\195\169 Onda Guero" `shouldBe` True
      sameTitle "Opus 1/2" "Opus 1/2 (1996 Remastered)" `shouldBe` False
      sameTitle "Body and Soul" "Body and Soul (take 2)" `shouldBe` False
      sameTitle "I Heard Love Is Blind" "I Heard Love Is Blind (live at the Concorde, Brighton)" `shouldBe` False
      sameTitle "Rosa Morena" "Melossa" `shouldBe` False
      sameTitle "" "" `shouldBe` False
  it "is never verified with a reason, and never suspect without one" $
    property $ \(file, theirs, s, a, u, n) ->
      let e = Evidence (Just "r1") (Just (abs file)) (Recorded "r1" (Just (abs theirs))) (Sounded [ ("r1", abs s / (1 + abs s)) ]) (abs a) (abs u) n
          (v, why) = judge e
       in (v /= Verified || null why) && (v /= Suspect || not (null why))
  it "writes a length as minutes and seconds" $
    map clock [ 0, 59499, 59500, 247000, 3600000 ] `shouldBe` [ "0:00", "0:59", "1:00", "4:07", "60:00" ]
  it "names every verdict once" $
    verdicts `shouldBe` [ "verified", "plausible", "suspect", "unchecked", "untagged" ]
