{-# LANGUAGE OverloadedStrings #-}

module Data.Garmin.Activity.Hike (Hike (..)) where

import Data.Aeson (FromJSON (..), (.:?))
import Data.Garmin.Activity.Core
import Data.Garmin.Activity.Units

data Hike = Hike
  { hikeMeta :: Meta
  , hikeCore :: Core
  , hikeMovement :: Movement
  , hikeAvgCadence :: Maybe StepsPerMinute
  , hikeSteps :: Maybe Steps
  }
  deriving (Show, Eq)

instance FromJSON Hike where
  parseJSON = withDetail "Hike" $ \meta s _ ->
    Hike meta
      <$> parseCore s
      <*> parseMovement s
      <*> s .:? "averageRunCadence"
      <*> s .:? "steps"
