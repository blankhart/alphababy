module Alphababy.Capability.Tasks (scopedTasks) where

import Prelude

import Data.Either (either)
import Data.Foldable (for_)
import Data.Map as Map
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff as Aff
import Effect.Class (liftEffect)
import Effect.Exception (throwException)
import Effect.Ref as Ref
import Screamer (Owned, onCleanup)

-- | Start work synchronously through its first asynchronous step. Leaving
-- | the owning screen cancels outstanding speech, timers and celebrations.
scopedTasks :: Owned (Aff Unit -> Effect (Effect Unit))
scopedTasks = do
  pending <- liftEffect (Ref.new Map.empty)
  counter <- liftEffect (Ref.new 0)
  let
    cancel = Aff.launchAff_ <<< Aff.killFiber (Aff.error "Screen closed")
  onCleanup do
    fibers <- Ref.read pending
    Ref.write Map.empty pending
    for_ fibers cancel
  pure \action -> do
    id <- Ref.modify (_ + 1) counter
    fiber <- Aff.launchSuspendedAff action
    Ref.modify_ (Map.insert id fiber) pending
    Aff.runAff_
      ( \result -> do
          fibers <- Ref.read pending
          when (Map.member id fibers) do
            Ref.modify_ (Map.delete id) pending
            either throwException pure result
      )
      (Aff.joinFiber fiber)
    pure do
      fibers <- Ref.read pending
      for_ (Map.lookup id fibers) \active -> do
        Ref.modify_ (Map.delete id) pending
        cancel active
