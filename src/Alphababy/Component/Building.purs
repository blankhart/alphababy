module Alphababy.Component.Building
  ( Input
  , Output(..)
  , Query
  , component
  ) where

import Prelude

import Alphababy.Capability.Sound (Audio)
import Alphababy.Capability.Sound as Sound
import Alphababy.Capability.Speech (SpeechOptions)
import Alphababy.Capability.Speech as Speech
import Alphababy.Chimes as Chimes
import Alphababy.Component.Hold as Hold
import Alphababy.Content as Content
import Alphababy.Random as Random
import Alphababy.Round (BuildingPlan, BuildingTheme(..))
import Alphababy.Round as Round
import Alphababy.UI.Word as WordUI
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Halogen.Subscription as HS
import Type.Proxy (Proxy(..))
import Web.Event.Event (EventType(..))

type Input =
  { plan :: BuildingPlan
  , speech :: SpeechOptions
  , audio :: Maybe Audio
  , seed :: Int
  , greeting :: String
  }

data Output
  = Finished Boolean
  | Quit

data Query :: Type -> Type
data Query a

type State =
  { input :: Input
  , filled :: Set Int
  , wrong :: Maybe String
  , misses :: Int
  , hint :: Maybe Int
  , firstTry :: Boolean
  , hintTimer :: Maybe H.ForkId
  , status :: String
  }

data Action
  = Initialize
  | Pick String
  | ClearMistake String
  | Repeat
  | Finish
  | Exit

type Slots = (hold :: H.Slot Hold.Query Hold.Output Unit)

component :: forall m. MonadAff m => H.Component Query Input Output m
component = H.mkComponent
  { initialState: \input ->
      { input
      , filled: Set.empty
      , wrong: Nothing
      , misses: 0
      , hint: Nothing
      , firstTry: true
      , hintTimer: Nothing
      , status: ""
      }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state =
  HH.main
    [ HP.classes (map H.ClassName ([ "game", "word-game", "word-builder", scene.className ] <> if complete then [ "is-complete" ] else []))
    ]
    [ HH.header [ HP.class_ (H.ClassName "word-heading") ]
        [ HH.h1_ [ HH.text scene.title ]
        , HH.p_ [ HH.text "Tap the letters that spell the word." ]
        ]
    , HH.div [ HP.class_ (H.ClassName "word-stage") ]
        [ HH.div [ HP.class_ (H.ClassName "word-stage-top") ]
            [ HH.button
                [ HP.class_ (H.ClassName "word-clue")
                , ARIA.label ("Hear the word " <> plan.word)
                , HP.title "Hear the word"
                , HP.disabled complete
                , HE.onClick \_ -> Repeat
                ]
                [ HH.span [ ARIA.hidden "true" ] [ HH.text plan.picture ]
                , HH.span [ HP.class_ (H.ClassName "word-clue-speak"), ARIA.hidden "true" ] [ HH.text "🔊" ]
                ]
            , sceneArt plan.theme complete
            ]
        , HH.div [ HP.class_ (H.ClassName "word-platform") ]
            [ HH.div
                [ HP.class_ (H.ClassName "word-pieces")
                , HP.attr (HH.AttrName "role") "group"
                , ARIA.label "Word slots"
                ]
                (Array.mapWithIndex (piece state) plan.letters <> engine)
            ]
        ]
    , HH.div
        [ HP.class_ (H.ClassName "word-tiles")
        , HP.attr (HH.AttrName "role") "group"
        , ARIA.label "Letter choices"
        ]
        (map tile plan.tiles)
    , HH.div [ HP.class_ (H.ClassName "word-status"), ARIA.live "polite" ] [ HH.text state.status ]
    , WordUI.speakButton "Say it again" complete Repeat
    , HH.slot (Proxy :: _ "hold") unit Hold.component { label: "✕", title: "Hold to go home" } (const Exit)
    ]
  where
  plan = state.input.plan
  complete = completed state
  scene = themeDetails plan.theme
  engine =
    if plan.theme == Train then
      [ HH.span [ HP.class_ (H.ClassName "word-engine"), ARIA.hidden "true" ] [] ]
    else []

  tile letter =
    HH.button
      [ HP.classes
          ( map H.ClassName
              ( [ "word-tile" ]
                  <> (if state.wrong == Just letter then [ "is-wrong" ] else [])
                  <> (if (state.hint >>= Array.index plan.letters) == Just letter then [ "is-hint" ] else [])
              )
          )
      , HP.disabled (complete || (Array.elem letter plan.letters && openSlot (_ == letter) state == Nothing))
      , HE.onClick (const (Pick letter))
      , HE.handler (EventType "animationend") (const (ClearMistake letter))
      ]
      [ HH.text letter ]

piece :: forall w i. State -> Int -> String -> HH.HTML w i
piece state index letter =
  HH.div
    [ HP.classes
        ( map H.ClassName
            ( [ "word-piece" ]
                <> (if filled then [ "is-filled" ] else [])
                <> (if state.hint == Just index then [ "is-hint" ] else [])
            )
        )
    , HP.attr (HH.AttrName "role") "img"
    , ARIA.label ("Slot " <> show (index + 1) <> if filled then ", " <> letter else ", empty")
    ]
    [ HH.span [ HP.class_ (H.ClassName "word-piece-glyph") ] [ HH.text (if filled then letter else "") ]
    , if filled && state.input.plan.theme == Garden then
        HH.span [ HP.class_ (H.ClassName "word-flower"), ARIA.hidden "true" ]
          [ HH.text (maybe "" identity (Array.index [ "🌼", "🌷", "🌻", "🌺" ] index)) ]
      else HH.text ""
    , if filled then WordUI.sparkles else HH.text ""
    ]
  where
  filled = Set.member index state.filled

themeDetails :: BuildingTheme -> { title :: String, className :: String, success :: String }
themeDetails = case _ of
  Potions -> { title: "Potion Words", className: "word-potions", success: "The dragon feels better!" }
  Train -> { title: "Word Train", className: "word-train", success: "There goes the train!" }
  Rocket -> { title: "Rocket Launch", className: "word-rocket", success: "Blast off!" }
  Garden -> { title: "Flower Garden", className: "word-garden", success: "Look at the flowers grow!" }
  Treasure -> { title: "Treasure Chest", className: "word-treasure", success: "You opened the treasure chest!" }

sceneArt :: forall w i. BuildingTheme -> Boolean -> HH.HTML w i
sceneArt theme complete = case theme of
  Potions ->
    HH.div
      [ HP.class_ (H.ClassName (if complete then "word-dragon is-well" else "word-dragon"))
      , HP.attr (HH.AttrName "role") "img"
      , ARIA.label (if complete then "The baby dragon feels better" else "The baby dragon feels sick")
      ]
      [ portrait "dragon-sick", portrait "dragon-well" ]
  Rocket ->
    HH.div [ HP.class_ (H.ClassName "word-rocket-art"), ARIA.hidden "true" ]
      [ HH.span [ HP.class_ (H.ClassName "rocket-hull") ] []
      , HH.span [ HP.class_ (H.ClassName "rocket-fins") ] []
      , HH.span [ HP.class_ (H.ClassName "rocket-fire") ] []
      ]
  Treasure ->
    HH.div [ HP.class_ (H.ClassName "word-chest-art"), ARIA.hidden "true" ]
      [ HH.span [ HP.class_ (H.ClassName "word-chest-coins") ] [ HH.text "🪙✨" ]
      , HH.span [ HP.class_ (H.ClassName "word-chest-lid") ] []
      ]
  _ -> HH.text ""
  where
  portrait name =
    HH.img
      [ HP.class_ (H.ClassName name)
      , HP.src ("./word-building/" <> name <> ".png")
      , HP.alt ""
      ]

completed :: State -> Boolean
completed state = Set.size state.filled == Array.length state.input.plan.letters

openSlot :: (String -> Boolean) -> State -> Maybe Int
openSlot matches state = Array.findIndex identity
  (Array.mapWithIndex (\index letter -> matches letter && not (Set.member index state.filled)) state.input.plan.letters)

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action Slots Output m Unit
handleAction = case _ of
  Initialize -> do
    state <- H.get
    say (state.input.greeting <> state.input.plan.prompt)
    startHintTimer
  Repeat -> do
    state <- H.get
    unless (completed state) do
      case state.hint >>= Array.index state.input.plan.letters of
        Just letter -> say ("The word is " <> state.input.plan.word <> ". " <> hintLine letter)
        Nothing -> say state.input.plan.prompt
      startHintTimer
  Exit -> do
    liftEffect Speech.cancel
    H.raise Quit
  Finish -> do
    firstTry <- H.gets _.firstTry
    H.raise (Finished firstTry)
  Pick letter -> do
    state <- H.get
    unless (completed state) do
      case openSlot (_ == letter) state of
        Just index -> place index letter
        Nothing | not (Array.elem letter state.input.plan.letters) -> do
          H.modify_ _
            { wrong = Just letter, misses = state.misses + 1, firstTry = false, status = "Try a different letter." }
          playSound Chimes.mistake
          if state.misses > 0 || isJust state.hint then do
            stopHintTimer
            current <- H.get
            for_ (openSlot (const true) current) giveHint
          else do
            say ("Try a different letter. The word is " <> state.input.plan.word <> ".")
            startHintTimer
        _ -> pure unit
  ClearMistake letter -> do
    wrong <- H.gets _.wrong
    when (wrong == Just letter) (H.modify_ _ { wrong = Nothing })

place :: forall m. MonadAff m => Int -> String -> H.HalogenM State Action Slots Output m Unit
place index letter = do
  state <- H.get
  let
    filled = Set.insert index state.filled
    complete = Set.size filled == Array.length state.input.plan.letters
    status =
      if complete then "You spelled " <> state.input.plan.word <> "!"
      else letter <> " fits in slot " <> show (index + 1) <> "."
  H.modify_ _ { filled = filled, wrong = Nothing, misses = 0, hint = Nothing, status = status }
  playSound (Chimes.found (Set.size state.filled))
  if complete then do
    stopHintTimer
    { emitter, listener } <- liftEffect HS.create
    -- Dispatch completion outside the fork, which is killed when App removes this screen.
    void $ H.subscribe (Finish <$ emitter)
    void $ H.fork (celebrate (HS.notify listener unit))
  else do
    say (Content.letterName letter <> "!")
    startHintTimer

startHintTimer :: forall m. MonadAff m => H.HalogenM State Action Slots Output m Unit
startHintTimer = do
  stopHintTimer
  state <- H.get
  unless (completed state || isJust state.hint) do
    timer <- H.fork do
      H.liftAff (delay (Milliseconds 12000.0))
      H.modify_ _ { hintTimer = Nothing }
      current <- H.get
      for_ (openSlot (const true) current) giveHint
    H.modify_ _ { hintTimer = Just timer }

stopHintTimer :: forall m. MonadAff m => H.HalogenM State Action Slots Output m Unit
stopHintTimer = do
  timer <- H.gets _.hintTimer
  for_ timer H.kill
  H.modify_ _ { hintTimer = Nothing }

hintLine :: String -> String
hintLine letter = "Try tapping " <> Content.letterName letter <> "."

giveHint :: forall m. MonadAff m => Int -> H.HalogenM State Action Slots Output m Unit
giveHint index = do
  state <- H.get
  for_ (Array.index state.input.plan.letters index) \letter -> do
    H.modify_ _ { hint = Just index, firstTry = false, status = "Try " <> letter <> " in slot " <> show (index + 1) <> "." }
    say (hintLine letter)

celebrate :: forall m. MonadAff m => Effect Unit -> H.HalogenM State Action Slots Output m Unit
celebrate finish = do
  state <- H.get
  let
    plan = state.input.plan
    praise = Random.evalGen (Random.pick Round.praise) (Random.mkSeed state.input.seed)
    result = (themeDetails plan.theme).success
  H.liftAff (delay (Milliseconds 240.0))
  playSound Chimes.fanfare
  H.liftAff (Speech.speak state.input.speech (praise <> " You spelled " <> plan.word <> "! " <> result))
  H.liftAff (delay (Milliseconds 1400.0))
  liftEffect finish

say :: forall m. MonadAff m => String -> H.HalogenM State Action Slots Output m Unit
say line = do
  speech <- H.gets _.input.speech
  liftEffect (Speech.say speech line)

playSound :: forall m. MonadAff m => Array Sound.Note -> H.HalogenM State Action Slots Output m Unit
playSound notes = do
  audio <- H.gets _.input.audio
  for_ audio \engine -> liftEffect (Sound.play engine notes)
