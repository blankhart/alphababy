module Main (main) where

import Prelude

import Alphababy.Component.App as App
import Effect (Effect)
import Screamer (mount)

main :: Effect Unit
main = void $ mount "body" App.component
