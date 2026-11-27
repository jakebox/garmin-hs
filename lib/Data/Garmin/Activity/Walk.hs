{-# LANGUAGE OverloadedStrings #-}

module Data.Garmin.Activity.Walk (Walk (..)) where

import Data.Aeson (FromJSON (..), (.:?))
import Data.Garmin.Activity.Core
import Data.Garmin.Activity.Units

data Walk = Walk
  { walkMeta :: Meta
  , walkCore :: Core
  , walkMovement :: Movement
  , walkAvgCadence :: Maybe StepsPerMinute
  , walkMaxCadence :: Maybe StepsPerMinute
  , walkSteps :: Maybe Steps
  }
  deriving (Show, Eq)

instance FromJSON Walk where
  parseJSON = withDetail "Walk" $ \meta s _ ->
    Walk meta
      <$> parseCore s
      <*> parseMovement s
      <*> s .:? "averageRunCadence"
      <*> s .:? "maxRunCadence"
      <*> s .:? "steps"
