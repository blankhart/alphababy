module Alphababy.Component.Building
  ( Input
  , Output(..)
  , Query
  , component
  ) where

import Prelude

import Alphababy.Capability.Pointer (Point)
import Alphababy.Capability.Pointer as Pointer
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
import Web.Event.Event (Event, EventType(..))
import Web.HTML.HTMLElement as HTMLElement
import Web.UIEvent.MouseEvent as MouseEvent
import Web.UIEvent.UIEvent as UIEvent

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

foreign import slotAt :: Point -> Effect Int

type Drag =
  { pointer :: Int
  , letter :: String
  , point :: Point
  , hover :: Int
  }

type State =
  { input :: Input
  , drag :: Maybe Drag
  , selected :: Maybe String
  , filled :: Set Int
  , wrong :: Maybe { index :: Int, letter :: String }
  , misses :: Int
  , hint :: Maybe Int
  , firstTry :: Boolean
  , hintTimer :: Maybe H.ForkId
  , status :: String
  }

data Action
  = Initialize
  | StartDrag String Event
  | MoveDrag Event
  | DropDrag Event
  | CancelDrag Event
  | SelectLetter String
  | UseSlot Int
  | Repeat
  | Finish
  | Exit

type Slots = (hold :: H.Slot Hold.Query Hold.Output Unit)

component :: forall m. MonadAff m => H.Component Query Input Output m
component = H.mkComponent
  { initialState: \input ->
      { input
      , drag: Nothing
      , selected: Nothing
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
    , HE.handler (EventType "pointermove") MoveDrag
    , HE.handler (EventType "pointerup") DropDrag
    , HE.handler (EventType "pointercancel") CancelDrag
    , HE.handler (EventType "lostpointercapture") CancelDrag
    ]
    [ HH.header [ HP.class_ (H.ClassName "word-heading") ]
        [ HH.h1_ [ HH.text scene.title ]
        , HH.p_ [ HH.text "Drag each letter to its spot." ]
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
    , maybe (HH.text "") dragTile state.drag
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
                  <> (if map _.letter state.wrong == Just letter then [ "is-wrong" ] else [])
                  <> (if (state.hint >>= Array.index plan.letters) == Just letter then [ "is-hint" ] else [])
                  <> (if map _.letter state.drag == Just letter then [ "is-dragging" ] else [])
              )
          )
      , HP.ref (tileRef letter)
      , HP.disabled complete
      , ARIA.pressed (show (state.selected == Just letter))
      , HE.handler (EventType "pointerdown") (StartDrag letter)
      , HE.handler' (EventType "click") (keyboardClick (SelectLetter letter))
      ]
      [ HH.text letter ]

dragTile :: forall w i. Drag -> HH.HTML w i
dragTile drag =
  HH.div
    [ HP.class_ (H.ClassName "word-tile word-drag-tile")
    , HP.style ("left:" <> show drag.point.x <> "px; top:" <> show drag.point.y <> "px")
    , ARIA.hidden "true"
    ]
    [ HH.text drag.letter ]

piece :: forall w. State -> Int -> String -> HH.HTML w Action
piece state index letter =
  HH.button
    [ HP.classes
        ( map H.ClassName
            ( [ "word-piece" ]
                <> (if filled then [ "is-filled" ] else [])
                <> (if state.hint == Just index then [ "is-hint" ] else [])
                <> (if map _.hover state.drag == Just index && not filled then [ "is-hovered" ] else [])
                <> (if map _.index state.wrong == Just index then [ "is-wrong" ] else [])
            )
        )
    , HP.ref (slotRef index)
    , HP.attr (HH.AttrName "data-word-slot") (show index)
    , ARIA.label ("Slot " <> show (index + 1) <> if filled then ", " <> letter else ", empty")
    , HP.disabled filled
    , HE.handler' (EventType "click") (keyboardClick (UseSlot index))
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

keyboardClick :: Action -> Event -> Maybe Action
keyboardClick action event = do
  click <- MouseEvent.fromEvent event
  if UIEvent.detail (MouseEvent.toUIEvent click) == 0 then Just action else Nothing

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

tileRef :: String -> H.RefLabel
tileRef letter = H.RefLabel ("tile-" <> letter)

slotRef :: Int -> H.RefLabel
slotRef index = H.RefLabel ("slot-" <> show index)

completed :: State -> Boolean
completed state = Set.size state.filled == Array.length state.input.plan.letters

emptySlot :: State -> Maybe Int
emptySlot state = Array.findIndex (not <<< flip Set.member state.filled)
  (Array.range 0 (Array.length state.input.plan.letters - 1))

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
  StartDrag letter event -> do
    state <- H.get
    unless (completed state || isJust state.drag) do
      captured <- liftEffect (Pointer.capturePrimary event)
      when captured do
        H.modify_ _
          { drag = Just { pointer: Pointer.pointerId event, letter, point: Pointer.position event, hover: -1 }
          , selected = Nothing
          , wrong = Nothing
          }
        stopHintTimer
  MoveDrag event -> withDrag event \drag -> do
    let
      point = Pointer.position event
    hover <- liftEffect (slotAt point)
    H.modify_ _ { drag = Just (drag { point = point, hover = hover }) }
  DropDrag event -> withDrag event \drag -> do
    H.modify_ _ { drag = Nothing }
    index <- liftEffect (slotAt (Pointer.position event))
    place index drag.letter
  CancelDrag event -> withDrag event \_ -> do
    H.modify_ _ { drag = Nothing }
    startHintTimer
  SelectLetter letter -> do
    state <- H.get
    unless (isJust state.drag) do
      for_ (emptySlot state) \index -> do
        H.modify_ _ { selected = Just letter, wrong = Nothing, status = letter <> " picked up. Choose an empty slot." }
        focus (slotRef index)
  UseSlot index -> do
    state <- H.get
    for_ state.selected \letter -> do
      H.modify_ _ { selected = Nothing }
      place index letter
      done <- H.gets completed
      unless done (focus (tileRef letter))

withDrag
  :: forall m
   . MonadAff m
  => Event
  -> (Drag -> H.HalogenM State Action Slots Output m Unit)
  -> H.HalogenM State Action Slots Output m Unit
withDrag event action = do
  drag <- H.gets _.drag
  for_ drag \active -> when (active.pointer == Pointer.pointerId event) (action active)

focus :: forall m. MonadAff m => H.RefLabel -> H.HalogenM State Action Slots Output m Unit
focus ref = H.getHTMLElementRef ref >>= flip for_ (liftEffect <<< HTMLElement.focus)

place :: forall m. MonadAff m => Int -> String -> H.HalogenM State Action Slots Output m Unit
place index letter = do
  state <- H.get
  case Array.index state.input.plan.letters index of
    Just expected | not (Set.member index state.filled) -> do
      stopHintTimer
      if letter == expected then do
        let
          filled = Set.insert index state.filled
          complete = Set.size filled == Array.length state.input.plan.letters
          status =
            if complete then "You spelled " <> state.input.plan.word <> "!"
            else letter <> " fits in slot " <> show (index + 1) <> "."
        H.modify_ _ { filled = filled, wrong = Nothing, misses = 0, hint = Nothing, status = status }
        playSound (Chimes.found (Set.size state.filled))
        if complete then do
          { emitter, listener } <- liftEffect HS.create
          -- Dispatch completion outside the fork, which is killed when App removes this screen.
          void $ H.subscribe (Finish <$ emitter)
          void $ H.fork (celebrate (HS.notify listener unit))
        else do
          say (Content.letterName letter <> "!")
          startHintTimer
      else do
        H.modify_ _
          { wrong = Just { index, letter }, misses = state.misses + 1, firstTry = false, status = "That letter doesn't fit there." }
        playSound Chimes.mistake
        if state.misses > 0 || isJust state.hint then giveHint index
        else do
          say ("That letter doesn't fit there. The word is " <> state.input.plan.word <> ".")
          startHintTimer
    _ -> startHintTimer

startHintTimer :: forall m. MonadAff m => H.HalogenM State Action Slots Output m Unit
startHintTimer = do
  stopHintTimer
  state <- H.get
  unless (completed state || isJust state.hint) do
    timer <- H.fork do
      H.liftAff (delay (Milliseconds 12000.0))
      H.modify_ _ { hintTimer = Nothing }
      current <- H.get
      for_ (emptySlot current) giveHint
    H.modify_ _ { hintTimer = Just timer }

stopHintTimer :: forall m. MonadAff m => H.HalogenM State Action Slots Output m Unit
stopHintTimer = do
  timer <- H.gets _.hintTimer
  for_ timer H.kill
  H.modify_ _ { hintTimer = Nothing }

hintLine :: String -> String
hintLine letter = "Try " <> Content.letterName letter <> " in the glowing spot."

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
