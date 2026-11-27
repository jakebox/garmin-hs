{-# LANGUAGE OverloadedStrings #-}

module Data.Garmin.Activity.Run (Run (..), Split (..), SplitKind (..)) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Garmin.Activity.Core
import Data.Garmin.Activity.Units
import Data.Time (NominalDiffTime)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

data Run = Run
  { runMeta :: Meta
  , runCore :: Core
  , runMovement :: Movement
  , runAvgCadence :: Maybe StepsPerMinute
  , runMaxCadence :: Maybe StepsPerMinute
  , runStrideLength :: Maybe Centimeters
  , runSteps :: Maybe Steps
  , runSplits :: [Split]
  }
  deriving (Show, Eq)

data Split = Split
  { splitKind :: SplitKind
  , splitCount :: Int
  , splitDistance :: Meters
  , splitDuration :: NominalDiffTime
  , splitAvgHR :: Maybe Bpm
  , splitAvgCadence :: Maybe StepsPerMinute
  }
  deriving (Show, Eq)

data SplitKind = RunSplit | WalkSplit | StandSplit | OtherSplit Text
  deriving (Show, Eq)

instance FromJSON SplitKind where
  parseJSON v = kind <$> parseJSON v
    where
      kind :: Text -> SplitKind
      kind "RWD_RUN" = RunSplit
      kind "RWD_WALK" = WalkSplit
      kind "RWD_STAND" = StandSplit
      kind t = OtherSplit t

instance FromJSON Split where
  parseJSON = withObject "Split" $ \o ->
    Split
      <$> o .: "splitType"
      <*> o .: "noOfSplits"
      <*> o .: "distance"
      <*> o .: "duration"
      <*> o .:? "averageHR"
      <*> o .:? "averageRunCadence"

instance FromJSON Run where
  parseJSON = withDetail "Run" $ \meta s top ->
    Run meta
      <$> parseCore s
      <*> parseMovement s
      <*> s .:? "averageRunCadence"
      <*> s .:? "maxRunCadence"
      <*> s .:? "strideLength"
      <*> s .:? "steps"
      <*> (fromMaybe [] <$> top .:? "splitSummaries")
