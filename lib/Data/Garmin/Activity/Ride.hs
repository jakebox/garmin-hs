module Data.Garmin.Activity.Ride (Ride (..)) where

import Data.Aeson (FromJSON (..))
import Data.Garmin.Activity.Core

data Ride = Ride
  { rideMeta :: Meta
  , rideCore :: Core
  , rideMovement :: Movement
  }
  deriving (Show, Eq)

instance FromJSON Ride where
  parseJSON = withDetail "Ride" $ \meta s _ ->
    Ride meta <$> parseCore s <*> parseMovement s
