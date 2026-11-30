module Alphababy.Capability.Pointer
  ( Point
  , pointerId
  , position
  , capturePrimary
  , positions
  ) where

import Effect (Effect)
import Web.Event.Event (Event)

type Point = { x :: Number, y :: Number }

-- | Identifies the finger (or mouse or pen) behind a pointer event.
foreign import pointerId :: Event -> Int

-- | Viewport coordinates in CSS pixels.
foreign import position :: Event -> Point

-- | Keeps a primary drag routed to the element until release or cancellation.
foreign import capturePrimary :: Event -> Effect Boolean

-- | Where the pointer has been since the previous event, in CSS pixels
-- | relative to the viewport, oldest first.
foreign import positions :: Event -> Array Point
