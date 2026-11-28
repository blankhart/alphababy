module Alphababy.Component.Reading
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
import Alphababy.Random as Random
import Alphababy.Round (ReadingPlan)
import Alphababy.Round as Round
import Alphababy.UI.Word as WordUI
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Data.Time.Duration (Milliseconds(..))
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

type Input =
  { plan :: ReadingPlan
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
  , wrong :: Maybe String
  , hinted :: Boolean
  , complete :: Boolean
  }

data Action
  = Initialize
  | Pick String
  | Repeat
  | Finish
  | Exit

type Slots = (hold :: H.Slot Hold.Query Hold.Output Unit)

prompt :: String
prompt = "Read the word, then tap the picture that matches."

hint :: String
hint = "Start at the beginning. Say the sounds, then slide them together."

component :: forall m. MonadAff m => H.Component Query Input Output m
component = H.mkComponent
  { initialState: \input -> { input, wrong: Nothing, hinted: false, complete: false }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state =
  HH.main
    [ HP.class_ (H.ClassName "game word-game word-reader") ]
    [ HH.header [ HP.class_ (H.ClassName "word-heading") ]
        [ HH.h1_ [ HH.text "Read and Match" ]
        , HH.p_ [ HH.text "Read the word. Tap its picture." ]
        ]
    , HH.div
        [ HP.class_ (H.ClassName "word-stage") ]
        [ HH.h2
            [ HP.class_ (H.ClassName (if state.hinted && not state.complete then "read-word is-hint" else "read-word")) ]
            [ HH.span_ [ HH.text onset ], HH.text (CodeUnits.drop (CodeUnits.length onset) word) ]
        ]
    , HH.div
        [ HP.class_ (H.ClassName "reading-pictures")
        , HP.attr (HH.AttrName "role") "group"
        , ARIA.label "Picture choices"
        ]
        (map pictureCard plan.choices)
    , HH.div [ HP.class_ (H.ClassName "word-status"), ARIA.live "polite" ] [ HH.text status ]
    , WordUI.speakButton "Repeat instructions" state.complete Repeat
    , HH.slot (Proxy :: _ "hold") unit Hold.component { label: "✕", title: "Hold to go home" } (const Exit)
    ]
  where
  plan = state.input.plan
  word = plan.target.word
  onset = if CodeUnits.take 2 word == "sh" then "sh" else CodeUnits.take 1 word
  status
    | state.complete = "You read " <> word <> "!"
    | state.wrong /= Nothing = "Try another picture." <> if state.hinted then " " <> hint else ""
    | state.hinted = hint
    | otherwise = ""

  pictureCard choice =
    let
      right = state.complete && choice.word == word
      wrong = not state.complete && state.wrong == Just choice.word
      classes = [ "reading-picture" ] <> (if right then [ "is-right" ] else []) <> (if wrong then [ "is-wrong" ] else [])
    in
      HH.button
        [ HP.classes (map H.ClassName classes)
        , HP.disabled state.complete
        , ARIA.label choice.word
        , HE.onClick \_ -> Pick choice.word
        ]
        [ HH.span [ ARIA.hidden "true" ] [ HH.text choice.picture ]
        , if right then WordUI.sparkles else HH.text ""
        ]

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action Slots Output m Unit
handleAction = case _ of
  Initialize -> do
    state <- H.get
    say (state.input.greeting <> prompt)
    void $ H.fork do
      H.liftAff (delay (Milliseconds 12000.0))
      done <- H.gets _.complete
      unless done do
        H.modify_ _ { hinted = true }
        say hint
  Repeat -> do
    state <- H.get
    unless state.complete (say (if state.hinted then hint else prompt))
  Exit -> do
    liftEffect Speech.cancel
    H.raise Quit
  Finish -> do
    state <- H.get
    H.raise (Finished (state.wrong == Nothing && not state.hinted))
  Pick choice -> do
    state <- H.get
    unless state.complete $
      if choice == state.input.plan.target.word then do
        H.modify_ _ { complete = true }
        playSound (Chimes.found 0)
        { emitter, listener } <- liftEffect HS.create
        -- The completion action can finish even when its screen is removed.
        void $ H.subscribe (Finish <$ emitter)
        void $ H.fork do
          let
            praise = Random.evalGen (Random.pick Round.praise) (Random.mkSeed state.input.seed)
          H.liftAff (delay (Milliseconds 240.0))
          playSound Chimes.fanfare
          H.liftAff (Speech.speak state.input.speech (praise <> " You read " <> choice <> "!"))
          H.liftAff (delay (Milliseconds 650.0))
          liftEffect (HS.notify listener unit)
      else do
        H.modify_ _ { wrong = Just choice }
        playSound Chimes.mistake
        say ("Try another picture. " <> if state.hinted then hint else prompt)

say :: forall m. MonadAff m => String -> H.HalogenM State Action Slots Output m Unit
say line = do
  speech <- H.gets _.input.speech
  liftEffect (Speech.say speech line)

playSound :: forall m. MonadAff m => Array Sound.Note -> H.HalogenM State Action Slots Output m Unit
playSound notes = do
  audio <- H.gets _.input.audio
  for_ audio \engine -> liftEffect (Sound.play engine notes)
