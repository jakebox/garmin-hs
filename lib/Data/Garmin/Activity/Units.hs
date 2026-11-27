{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Data.Garmin.Activity.Units
  ( Meters (..)
  , MetersPerSecond (..)
  , Centimeters (..)
  , Kilocalories (..)
  , StepsPerMinute (..)
  , Bpm (..)
  , Steps (..)
  , TrainingEffect (..)
  ) where

import Data.Aeson (FromJSON (..), Value)
import Data.Aeson.Types (Parser)

newtype Meters = Meters Double
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON)

newtype MetersPerSecond = MetersPerSecond Double
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON)

newtype Centimeters = Centimeters Double
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON)

newtype Kilocalories = Kilocalories Double
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON)

newtype StepsPerMinute = StepsPerMinute Double
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON)

-- | Garmin's 0.0 to 5.0 aerobic/anaerobic training effect score.
newtype TrainingEffect = TrainingEffect Double
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON)

-- | Whole beats per minute. The API sends @150.0@, so decode via 'Double'.
newtype Bpm = Bpm Int
  deriving stock (Show)
  deriving newtype (Eq, Ord)

instance FromJSON Bpm where
  parseJSON = fmap Bpm . roundedInt

newtype Steps = Steps Int
  deriving stock (Show)
  deriving newtype (Eq, Ord)

instance FromJSON Steps where
  parseJSON = fmap Steps . roundedInt

roundedInt :: Value -> Parser Int
roundedInt v = round <$> (parseJSON v :: Parser Double)
