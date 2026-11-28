module Alphababy.Capability.Pointer
  ( Point
  , pointerId
  , position
  , positions
  , capturePrimary
  ) where

import Effect (Effect)
import Web.Event.Event (Event)

type Point = { x :: Number, y :: Number }

-- | Identifies the finger (or mouse or pen) behind a pointer event.
foreign import pointerId :: Event -> Int

foreign import position :: Event -> Point

-- | Where the pointer has been since the previous event, in CSS pixels
-- | relative to the viewport, oldest first.
foreign import positions :: Event -> Array Point

-- | Keep receiving movement and release after the primary pointer leaves the tile.
foreign import capturePrimary :: Event -> Effect Boolean
