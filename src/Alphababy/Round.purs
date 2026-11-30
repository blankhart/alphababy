module Alphababy.Round
  ( Theme(..)
  , allThemes
  , themeNoun
  , RoundKind(..)
  , PlannedBall
  , Plan
  , planLesson
  , planParty
  , WritingMode(..)
  , WritingPlan
  , planWriting
  , BuildingTheme(..)
  , BuildingPlan
  , planBuilding
  , ReadingPlan
  , planReading
  , Activity(..)
  , ActivityOptions
  , planActivity
  , writingChance
  , chooseTheme
  , praise
  ) where

import Prelude

import Alphababy.Content (Face(..), Label, PictureWord, Skill, SkillId(..), WritingRival, WritingTask)
import Alphababy.Content as Content
import Alphababy.Progress (Progress)
import Alphababy.Progress as Progress
import Alphababy.Random (Gen)
import Alphababy.Random as Random
import Alphababy.Settings (WordGames)
import Alphababy.Strokes (Template)
import Alphababy.Strokes as Strokes
import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmptyArray
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.String.Pattern (Pattern(..))
import Data.Traversable (for, sequence, traverse)
import Data.Tuple (Tuple(..))

-- | How the balls look and move.
data Theme
  = Bubbles
  | Balloons
  | Stars
  | Hearts

derive instance Eq Theme

allThemes :: NonEmptyArray Theme
allThemes = NonEmptyArray.cons' Bubbles [ Balloons, Stars, Hearts ]

themeNoun :: Theme -> String
themeNoun = case _ of
  Bubbles -> "bubbles"
  Balloons -> "balloons"
  Stars -> "stars"
  Hearts -> "hearts"

data RoundKind
  = Lesson Skill
  | Party

type PlannedBall = { label :: Label, target :: Boolean }

type Plan =
  { kind :: RoundKind
  , theme :: Theme
  , balls :: Array PlannedBall
  , prompt :: String
  , reminder :: String
  , finale :: String
  }

chooseTheme :: Maybe Theme -> Gen Theme
chooseTheme previous = do
  let
    others = NonEmptyArray.filter (\t -> Just t /= previous) allThemes
  maybe (Random.pick allThemes) Random.pick (NonEmptyArray.fromArray others)

praise :: NonEmptyArray String
praise = NonEmptyArray.cons' "Yay!"
  [ "Great job!", "You got it!", "Sparkly!", "Wonderful!", "Hooray!", "Super!", "Magical!", "Beautiful!", "Yes!", "Amazing!" ]

-- | Builds a round for `skill`. Difficulty follows mastery: a skill she is
-- | just meeting gets few balls and mostly unrelated distractors; a mastered
-- | one gets more balls and more look-alikes. `skills` supplies the
-- | distractor pool (everything else in the same group).
planLesson :: Array Skill -> Progress -> Maybe Theme -> Skill -> Gen Plan
planLesson skills progress previousTheme skill = do
  theme <- chooseTheme previousTheme
  let
    difficulty = maybe 0.0 _.mastery (Progress.statsFor skill.id progress)
    targetKeys = map _.key (NonEmptyArray.toArray skill.targets)
    usable l = not (Array.elem l.key targetKeys) && not (Array.elem l.key skill.avoid)
    siblings = Array.filter (\s -> s.group == skill.group && s.id /= skill.id) skills
    pool = Array.nubByEq (\a b -> a.key == b.key) $ Array.filter usable $
      Array.concatMap (\s -> NonEmptyArray.toArray s.targets <> s.confusables) siblings
    lookAlikes = Array.filter usable skill.confusables
    kinds = min 4 (NonEmptyArray.length skill.targets)
  extra <- Random.int 0 1
  let
    nTargets = min 5 (max kinds (2 + extra + if difficulty >= 0.5 then 1 else 0))
  nDistractors <- Random.int (3 + Int.round (difficulty * 3.0)) (5 + Int.round (difficulty * 3.0))
  targets <- chooseTargets nTargets skill.targets
  distractors <- chooseDistractors nDistractors (0.25 + 0.5 * difficulty) lookAlikes pool
  balls <- Random.shuffle
    (map (\label -> { label, target: true }) targets <> map (\label -> { label, target: false }) distractors)
  pure
    { kind: Lesson skill
    , theme
    , balls
    , prompt: skill.prompt
    , reminder: skill.reminder
    , finale: skill.finale
    }

-- | Distinct targets where the skill has enough of them, otherwise repeats,
-- | always showing every kind of target at least once.
chooseTargets :: Int -> NonEmptyArray Label -> Gen (Array Label)
chooseTargets n targets = do
  shuffled <- Random.shuffle (NonEmptyArray.toArray targets)
  let
    k = Array.length shuffled
  pure (Array.mapMaybe (\i -> Array.index shuffled (i `mod` k)) (Array.range 0 (max n 1 - 1)))

chooseDistractors :: Int -> Number -> Array Label -> Array Label -> Gen (Array Label)
chooseDistractors n lookAlikeRate lookAlikes pool = do
  shuffledPool <- Random.shuffle pool
  shuffledLookAlikes <- Random.shuffle lookAlikes
  picks <- sequence (Array.replicate n (Random.chance lookAlikeRate))
  let
    fromLookAlikes = Array.length (Array.filter identity picks) `min` Array.length shuffledLookAlikes
    chosen = Array.take fromLookAlikes shuffledLookAlikes <> Array.take (n - fromLookAlikes) shuffledPool
    fallback = if Array.null shuffledPool then shuffledLookAlikes else shuffledPool
  -- A small pool (e.g. only two sibling skills) repeats distractors rather
  -- than leaving the screen nearly empty.
  padding <- sequence (Array.replicate (n - Array.length chosen) (Random.pickOr placeholder fallback))
  pure (if Array.null fallback then chosen else chosen <> padding)
  where
  placeholder = { key: "p:star", face: Picture "⭐", spoken: "a star" }

-- | A reward round: every ball is a sticker and every tap is right.
planParty :: Maybe Theme -> Gen Plan
planParty previousTheme = do
  theme <- chooseTheme previousTheme
  n <- Random.int 10 13
  faces <- sequence (Array.replicate n (Random.pick Content.stickers))
  pure
    { kind: Party
    , theme
    , balls: map (\emoji -> { label: { key: "party:" <> emoji, face: Picture emoji, spoken: "" }, target: true }) faces
    , prompt: "Sparkle party! Pop all the " <> themeNoun theme <> "!"
    , reminder: "Pop them all!"
    , finale: "What a sparkly party!"
    }

-- Writing --------------------------------------------------------------------

data WritingMode
  = Tracing
  | Freehand

derive instance Eq WritingMode

-- | A round of tracing or writing one letter or digit. `showModel` is
-- | whether a model to copy stays on screen while writing freehand.
type WritingPlan =
  { skill :: Skill
  , task :: WritingTask
  , template :: Template
  , rivals :: Array (Tuple WritingRival Template)
  , mode :: WritingMode
  , showModel :: Boolean
  , prompt :: String
  }

-- | Plans a writing round for a skill she has already met in a finding
-- | round. She traces until tracing goes well, then writes freehand, first
-- | with a model to copy and then, once she writes it well, from memory.
planWriting :: Progress -> Skill -> Maybe WritingPlan
planWriting progress skill = do
  stats <- Progress.statsFor skill.id progress
  task <- Content.writingTask skill
  template <- Strokes.template task.glyph
  if stats.rounds < 1 then Nothing
  else do
    let
      mode = if Progress.canWrite stats then Freehand else Tracing
      showModel = stats.writing < 0.8
    pure
      { skill
      , task
      , template
      , rivals: Array.mapMaybe (\r -> map (Tuple r) (Strokes.template r.glyph)) task.rivals
      , mode
      , showModel
      , prompt: case mode of
          Tracing -> Content.tracePrompt task
          Freehand -> Content.writePrompt showModel task
      }

data BuildingTheme
  = Potions
  | Train
  | Rocket
  | Garden
  | Treasure

derive instance Eq BuildingTheme

type BuildingPlan =
  { theme :: BuildingTheme
  , word :: String
  , picture :: String
  , letters :: Array String
  , tiles :: Array String
  , prompt :: String
  }

planBuilding :: BuildingTheme -> Array Skill -> Gen (Maybe BuildingPlan)
planBuilding theme enabled = do
  let
    words = enabledWords enabled Content.buildingWords
    preferredLength = case theme of
      Potions -> 3
      Train -> 4
      Rocket -> 4
      Garden -> 3
      Treasure -> 4
    preferred = Array.filter (\entry -> CodeUnits.length entry.word == preferredLength) words
    pool = if Array.null preferred then words else preferred
  for (NonEmptyArray.fromArray pool) \choices -> do
    { word, picture } <- Random.pick choices
    let
      letters = map CodeUnits.singleton (CodeUnits.toCharArray word)
      needed = Array.nub letters
      -- Use unambiguous consonants. Alternate spellings of the same sound
      -- (c/k/q, s/c, g/j, etc.) and dialect-sensitive vowels stay out of the tray.
      candidates = [ "b", "d", "f", "l", "m", "n", "r", "t", "w" ]
      distractors = Array.difference candidates needed
      job = case theme of
        Potions -> "Fill the potion bottles to help the dragon. "
        Train -> "Fill the cars to send the train on its way. "
        Rocket -> "Fill the fuel cells to launch the rocket. "
        Garden -> "Fill the pots to grow the flowers. "
        Treasure -> "Fill the locks to open the treasure chest. "
    extras <- map (Array.take 2) (Random.shuffle distractors)
    tiles <- Random.shuffle (needed <> extras)
    pure { theme, word, picture, letters, tiles, prompt: job <> "Tap the letters in order to spell " <> word <> ". " <> word <> "." }

type ReadingPlan =
  { target :: PictureWord
  , choices :: Array PictureWord
  }

-- | Rotate across all five short vowels. If a vowel has no enabled words,
-- | use those still available. Other pictures can appear as unlabelled choices.
planReading :: Int -> Array Skill -> Gen (Maybe ReadingPlan)
planReading roundIndex enabled = do
  let
    words = enabledWords enabled Content.readingWords
    vowel = Array.index Content.shortVowels (roundIndex `mod` Array.length Content.shortVowels)
    preferred = maybe [] (\(Tuple letter _) -> Array.filter (String.contains (Pattern letter) <<< _.word) words) vowel
    pool = if Array.null preferred then words else preferred
  for (NonEmptyArray.fromArray pool) \targets -> do
    target <- Random.pick targets
    shuffled <- Random.shuffle (Array.filter (\entry -> entry.picture /= target.picture && entry.word /= target.word && Content.clearPicture entry) Content.readingWords)
    let
      others = Array.nubByEq (\a b -> a.picture == b.picture) shuffled
      -- Prioritize near spellings and shared beginnings or endings so one
      -- letter alone rarely identifies the answer.
      close = Array.take 4 (Array.filter (Content.differsByOne target.word <<< _.word) others)
      afterClose = Array.difference others close
      related = Array.take (4 - Array.length close) (Array.filter (sharesWordEdge target.word <<< _.word) afterClose)
      similar = close <> related
      distractors = similar <> Array.take (7 - Array.length similar) (Array.difference afterClose related)
    choices <- Random.shuffle (Array.cons target distractors)
    pure { target, choices }

sharesWordEdge :: String -> String -> Boolean
sharesWordEdge target word =
  CodeUnits.take 1 target == CodeUnits.take 1 word || CodeUnits.takeRight 2 target == CodeUnits.takeRight 2 word

enabledWords :: Array Skill -> Array PictureWord -> Array PictureWord
enabledWords enabled =
  let
    ids = map _.id enabled
  in
    Array.filter (\entry -> Array.elem (SkillId ("word:" <> entry.word)) ids)

data Activity
  = Hunt Plan
  | Draw WritingPlan
  | Build BuildingPlan
  | Read ReadingPlan

type ActivityOptions = { writing :: Boolean, wordGames :: WordGames }

-- | How often a skill that can be written gets a writing round.
writingChance :: Number
writingChance = 0.6

-- | Word games have set places in the rotation. Disabled or unavailable games
-- | fall back to adaptive practice. The tenth round is always a party.
planActivity :: ActivityOptions -> Array Skill -> Progress -> Maybe Theme -> Gen (Maybe Activity)
planActivity options enabled progress lastTheme
  | Progress.isPartyRound progress && not (Array.null enabled) = map (Just <<< Hunt) (planParty lastTheme)
  | otherwise =
      case progress.rounds `mod` 10 of
        1 | options.wordGames.pictureMatch -> readOrPractice (2 * block)
        3 | options.wordGames.building -> buildOrPractice (2 * block)
        5 | options.wordGames.pictureMatch -> readOrPractice (2 * block + 1)
        7 | options.wordGames.building -> buildOrPractice (2 * block + 1)
        _ -> practice
      where
      block = progress.rounds / 10

      readOrPractice index = planReading index enabled >>= maybe practice (pure <<< Just <<< Read)

      buildOrPractice index =
        planBuilding (buildingThemeAt index) enabled >>= maybe practice (pure <<< Just <<< Build)

      practice = do
        skill <- Progress.chooseSkill enabled progress
        write <- Random.chance writingChance
        flip traverse skill \s -> case planWriting progress s of
          Just plan | options.writing && write -> pure (Draw plan)
          _ -> map Hunt (planLesson enabled progress lastTheme s)

buildingThemeAt :: Int -> BuildingTheme
buildingThemeAt index =
  maybe Potions identity (Array.index themes (index `mod` Array.length themes))
  where
  themes = [ Potions, Train, Rocket, Garden, Treasure ]
