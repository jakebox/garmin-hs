{-# LANGUAGE OverloadedStrings #-}

-- | Domain types for Garmin activities, decoded from the detail endpoint.
-- Sports without a dedicated type decode to 'Other' with the raw JSON, so a
-- new sport never breaks decoding.
module Data.Garmin.Activity
  ( ActivityDetail (..)
  , module Data.Garmin.Activity.Core
  , module Data.Garmin.Activity.Run
  , module Data.Garmin.Activity.Walk
  , module Data.Garmin.Activity.Hike
  , module Data.Garmin.Activity.Units
  , module Data.Garmin.Activity.Yoga
  , module Data.Garmin.Activity.Ride
  ) where

import Data.Aeson (FromJSON (..), Value, withObject, (.:))
import Data.Garmin.Activity.Core
import Data.Garmin.Activity.Hike
import Data.Garmin.Activity.Ride
import Data.Garmin.Activity.Run
import Data.Garmin.Activity.Units
import Data.Garmin.Activity.Walk
import Data.Garmin.Activity.Yoga
import Data.Text (Text)

data ActivityDetail
  = IsRun Run
  | IsWalk Walk
  | IsHike Hike
  | IsYoga Yoga
  | IsRide Ride
  | Other Value
  deriving (Show, Eq)

instance FromJSON ActivityDetail where
  parseJSON v = do
    key <- withObject "activity" (\o -> o .: "activityTypeDTO" >>= (.: "typeKey")) v
    case key :: Text of
      "running" -> IsRun <$> parseJSON v
      "trail_running" -> IsRun <$> parseJSON v
      "walking" -> IsWalk <$> parseJSON v
      "hiking" -> IsHike <$> parseJSON v
      "yoga" -> IsYoga <$> parseJSON v
      "cycling" -> IsRide <$> parseJSON v
      "road_cycling" -> IsRide <$> parseJSON v
      _ -> pure (Other v)
