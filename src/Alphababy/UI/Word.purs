module Alphababy.UI.Word (speakButton, sparkles) where

import Prelude

import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA

speakButton :: forall w i. String -> Boolean -> i -> HH.HTML w i
speakButton label disabled action =
  HH.button
    [ HP.class_ (H.ClassName "hud-speak")
    , HP.title label
    , ARIA.label label
    , HP.disabled disabled
    , HE.onClick (const action)
    ]
    [ HH.text "🔊" ]

sparkles :: forall w i. HH.HTML w i
sparkles =
  HH.span [ HP.class_ (H.ClassName "word-sparkles"), ARIA.hidden "true" ]
    [ HH.span_ [ HH.text "✦" ], HH.span_ [ HH.text "✦" ], HH.span_ [ HH.text "✧" ] ]
