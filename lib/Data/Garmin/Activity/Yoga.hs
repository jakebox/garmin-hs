{-# LANGUAGE OverloadedStrings #-}

module Data.Garmin.Activity.Yoga (Yoga (..)) where

import Data.Aeson (FromJSON (..), (.:?))
import Data.Garmin.Activity.Core

data Yoga = Yoga
  { yogaMeta :: Meta
  , yogaCore :: Core
  , yogaActiveSets :: Maybe Int
  , yogaStartStress :: Maybe Double
  , yogaEndStress :: Maybe Double
  , yogaAvgStress :: Maybe Double
  , yogaMaxStress :: Maybe Double
  , yogaAvgRespiration :: Maybe Double -- ^ breaths per minute
  , yogaMinRespiration :: Maybe Double
  , yogaMaxRespiration :: Maybe Double
  }
  deriving (Show, Eq)

instance FromJSON Yoga where
  parseJSON = withDetail "Yoga" $ \meta s _ ->
    Yoga meta
      <$> parseCore s
      <*> s .:? "activeSets"
      <*> s .:? "startStress"
      <*> s .:? "endStress"
      <*> s .:? "avgStress"
      <*> s .:? "maxStress"
      <*> s .:? "avgRespirationRate"
      <*> s .:? "minRespirationRate"
      <*> s .:? "maxRespirationRate"
