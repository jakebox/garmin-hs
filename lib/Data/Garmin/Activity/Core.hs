{-# LANGUAGE OverloadedStrings #-}

module Data.Garmin.Activity.Core
  ( Meta (..)
  , Core (..)
  , HeartRate (..)
  , Training (..)
  , Movement (..)
  , LatLon (..)
  , withDetail
  , parseCore
  , parseMovement
  ) where

import Data.Aeson (Object, Value, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Garmin.Activity.Units
import Data.Text (Text)
import Data.Time (LocalTime, NominalDiffTime, UTCTime, localTimeToUTC, utc)

data Meta = Meta
  { metaId :: Int
  , metaName :: Text
  , metaTypeKey :: Text
  , metaTimeZone :: Maybe Text
  , metaLocation :: Maybe Text
  }
  deriving (Show, Eq)

data HeartRate = HeartRate
  { hrAvg :: Bpm
  , hrMax :: Bpm
  , hrMin :: Maybe Bpm
  }
  deriving (Show, Eq)

data Training = Training
  { trainEffect :: TrainingEffect
  , trainLoad :: Maybe Double
  , trainLabel :: Maybe Text
  }
  deriving (Show, Eq)

data Core = Core
  { coreStartLocal :: LocalTime
  , coreStart :: UTCTime
  , coreDuration :: NominalDiffTime
  , coreMovingDuration :: Maybe NominalDiffTime
  , coreCalories :: Maybe Kilocalories
  , coreHeartRate :: Maybe HeartRate
  , coreTraining :: Maybe Training
  }
  deriving (Show, Eq)

data LatLon = LatLon {lat :: Double, lon :: Double}
  deriving (Show, Eq)

data Movement = Movement
  { moveDistance :: Meters
  , moveAvgSpeed :: MetersPerSecond
  , moveMaxSpeed :: Maybe MetersPerSecond
  , moveElevationGain :: Maybe Meters
  , moveElevationLoss :: Maybe Meters
  , moveStart :: Maybe LatLon
  , moveEnd :: Maybe LatLon
  }
  deriving (Show, Eq)

-- | Run a parser over the detail response: identity, the @summaryDTO@
-- object, and the top-level object (for sport-specific extras like splits).
withDetail :: String -> (Meta -> Object -> Object -> Parser a) -> Value -> Parser a
withDetail name f = withObject name $ \top -> do
  ty <- top .: "activityTypeDTO"
  meta <-
    Meta
      <$> top .: "activityId"
      <*> top .: "activityName"
      <*> ty .: "typeKey"
      <*> (traverse (.: "timeZone") =<< top .:? "timeZoneUnitDTO")
      <*> top .:? "locationName"
  summary <- top .: "summaryDTO"
  f meta summary top

parseCore :: Object -> Parser Core
parseCore s =
  Core
    <$> s .: "startTimeLocal"
    <*> (localTimeToUTC utc <$> s .: "startTimeGMT")
    <*> s .: "duration"
    <*> s .:? "movingDuration"
    <*> s .:? "calories"
    <*> heartRate
    <*> (traverse training =<< s .:? "trainingEffect")
  where
    heartRate = do
      a <- s .:? "averageHR"
      m <- s .:? "maxHR"
      n <- s .:? "minHR"
      pure (HeartRate <$> a <*> m <*> pure n)
    training e = Training e <$> s .:? "activityTrainingLoad" <*> s .:? "trainingEffectLabel"

parseMovement :: Object -> Parser Movement
parseMovement s =
  Movement
    <$> s .: "distance"
    <*> s .: "averageSpeed"
    <*> s .:? "maxSpeed"
    <*> s .:? "elevationGain"
    <*> s .:? "elevationLoss"
    <*> latLon "startLatitude" "startLongitude"
    <*> latLon "endLatitude" "endLongitude"
  where
    latLon a b = (\x y -> LatLon <$> x <*> y) <$> s .:? a <*> s .:? b
