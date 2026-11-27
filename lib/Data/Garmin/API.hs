{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | Types for the Garmin Connect API.
-- Lots of this is currently best-guess where I don't have
-- activites to reference from.
module Data.Garmin.API where

import Data.Aeson
  ( FromJSON (..)
  , Options (..)
  , ToJSON (..)
  , defaultOptions
  , genericParseJSON
  , genericToJSON
  )
import Data.Char (toLower)
import Data.Text (Text)
import GHC.Generics (Generic)
import Servant.API (Get, Header, JSON, PlainText, Post, QueryParam, (:>))

------------------------------------------------------------------------------
-- Helpers

-- | Aeson options for types whose Haskell fields carry a @n@-character prefix
-- (e.g. @tiTypeId@ maps to the JSON key @typeId@). The prefix avoids record
-- field name clashes within this module.
prefixOptions :: Int -> Options
prefixOptions n = defaultOptions {fieldLabelModifier = lowerFirst . drop n}
  where
    lowerFirst [] = []
    lowerFirst (c : cs) = toLower c : cs

------------------------------------------------------------------------------
-- Activity

data Activity = Activity
  { activityId :: Int
  , activityName :: Text
  , description :: Maybe Text
  , startTimeLocal :: Text
  , startTimeGMT :: Text
  , activityType :: TypeInfo
  , eventType :: Maybe TypeInfo
  , comments :: Maybe [ActivityComment]
  , isFavorite :: Maybe Bool
  , isPR :: Maybe Bool
  , isAutoCalcCalories :: Maybe Bool
  , isParent :: Maybe Bool
  , parentId :: Maybe Int
  , distance :: Maybe Double
  , duration :: Double
  , elapsedDuration :: Maybe Double
  , movingDuration :: Maybe Double
  , elevationGain :: Maybe Double
  , elevationLoss :: Maybe Double
  , averageSpeed :: Maybe Double
  , maxSpeed :: Maybe Double
  , startLatitude :: Maybe Double
  , startLongitude :: Maybe Double
  , hasPolyline :: Maybe Bool
  , hasImages :: Maybe Bool
  , ownerId :: Maybe Int
  , ownerDisplayName :: Maybe Text
  , ownerFullName :: Maybe Text
  , ownerProfileImageUrlSmall :: Maybe Text
  , ownerProfileImageUrlMedium :: Maybe Text
  , ownerProfileImageUrlLarge :: Maybe Text
  , calories :: Maybe Double
  , bmrCalories :: Maybe Double
  , averageHR :: Maybe Double
  , maxHR :: Maybe Double
  , averageRunningCadenceInStepsPerMinute :: Maybe Double
  , maxRunningCadenceInStepsPerMinute :: Maybe Double
  , maxLapAvgRunCadence :: Maybe Double
  , averageBikingCadenceInRevPerMinute :: Maybe Double
  , maxBikingCadenceInRevPerMinute :: Maybe Double
  , averageSwimCadenceInStrokesPerMinute :: Maybe Double
  , maxSwimCadenceInStrokesPerMinute :: Maybe Double
  , averageSwolf :: Maybe Double
  , activeLengths :: Maybe Double
  , steps :: Maybe Double
  , numberOfActivityLikes :: Maybe Int
  , numberOfActivityComments :: Maybe Int
  , likedByUser :: Maybe Bool
  , commentedByUser :: Maybe Bool
  , activityLikeDisplayNames :: Maybe [Text]
  , activityLikeFullNames :: Maybe [Text]
  , activityLikeProfileImageUrls :: Maybe [Text]
  , requestorRelationship :: Maybe Text
  , privacy :: Maybe TypeInfo
  , poolLength :: Maybe Double
  , unitOfPoolLength :: Maybe Unit
  , hasVideo :: Maybe Bool
  , videoUrl :: Maybe Text
  , beginTimestamp :: Int
  , sportTypeId :: Maybe Int
  , avgPower :: Maybe Double
  , maxPower :: Maybe Double
  , aerobicTrainingEffect :: Maybe Double
  , anaerobicTrainingEffect :: Maybe Double
  , strokes :: Maybe Double
  , normPower :: Maybe Double
  , leftBalance :: Maybe Double
  , rightBalance :: Maybe Double
  , avgLeftBalance :: Maybe Double
  , max20MinPower :: Maybe Double
  , avgVerticalOscillation :: Maybe Double
  , avgGroundContactTime :: Maybe Double
  , avgStrideLength :: Maybe Double
  , avgFractionalCadence :: Maybe Double
  , maxFractionalCadence :: Maybe Double
  , trainingStressScore :: Maybe Double
  , intensityFactor :: Maybe Double
  , vO2MaxValue :: Maybe Double
  , avgVerticalRatio :: Maybe Double
  , avgGroundContactBalance :: Maybe Double
  , lactateThresholdBpm :: Maybe Double
  , getlactateThresholdSpeed :: Maybe Double
  , maxFtp :: Maybe Double
  , avgStrokeDistance :: Maybe Double
  , avgStrokeCadence :: Maybe Double
  , maxStrokeCadence :: Maybe Double
  , avgStrokes :: Maybe Double
  , minStrokes :: Maybe Double
  , minTemperature :: Maybe Double
  , maxTemperature :: Maybe Double
  , minElevation :: Maybe Double
  , maxElevation :: Maybe Double
  , avgElevation :: Maybe Double
  , avgDoubleCadence :: Maybe Double
  , maxDoubleCadence :: Maybe Double
  , isElevationCorrected :: Maybe Bool
  , summarizedExerciseSets :: Maybe [SummarizedExerciseSet]
  , maxDepth :: Maybe Double
  , avgDepth :: Maybe Double
  , surfaceInterval :: Maybe Double
  , startN2 :: Maybe Double
  , endN2 :: Maybe Double
  , startCns :: Maybe Double
  , endCns :: Maybe Double
  , isDecoDive :: Maybe Bool
  , summarizedDiveInfo :: Maybe SummarizedDiveInfo
  , diveCount :: Maybe Double
  , activityLikeAuthors :: Maybe [LikeAuthor]
  , avgVerticalSpeed :: Maybe Double
  , maxVerticalSpeed :: Maybe Double
  , floorsClimbed :: Maybe Double
  , floorsDescended :: Maybe Double
  , manufacturer :: Maybe Text
  , diveNumber :: Maybe Double
  , locationName :: Maybe Text
  , bottomTime :: Maybe Double
  , lapCount :: Maybe Int
  , endLatitude :: Maybe Double
  , endLongitude :: Maybe Double
  , flow :: Maybe Double
  , grit :: Maybe Double
  , jumpCount :: Maybe Double
  , caloriesEstimated :: Maybe Double
  , caloriesConsumed :: Maybe Double
  , waterEstimated :: Maybe Double
  , waterConsumed :: Maybe Double
  , maxAvgPower_1 :: Maybe Double
  , maxAvgPower_2 :: Maybe Double
  , maxAvgPower_5 :: Maybe Double
  , maxAvgPower_10 :: Maybe Double
  , maxAvgPower_20 :: Maybe Double
  , maxAvgPower_30 :: Maybe Double
  , maxAvgPower_60 :: Maybe Double
  , maxAvgPower_120 :: Maybe Double
  , maxAvgPower_300 :: Maybe Double
  , maxAvgPower_600 :: Maybe Double
  , maxAvgPower_1200 :: Maybe Double
  , maxAvgPower_1800 :: Maybe Double
  , maxAvgPower_3600 :: Maybe Double
  , maxAvgPower_7200 :: Maybe Double
  , maxAvgPower_18000 :: Maybe Double
  , excludeFromPowerCurveReports :: Maybe Bool
  , totalSets :: Maybe Double
  , activeSets :: Maybe Double
  , totalReps :: Maybe Double
  , minRespirationRate :: Maybe Double
  , maxRespirationRate :: Maybe Double
  , avgRespirationRate :: Maybe Double
  , trainingEffectLabel :: Maybe Text
  , activityTrainingLoad :: Maybe Double
  , avgFlow :: Maybe Double
  , avgGrit :: Maybe Double
  , minActivityLapDuration :: Maybe Double
  , avgStress :: Maybe Double
  , startStress :: Maybe Double
  , endStress :: Maybe Double
  , differenceStress :: Maybe Double
  , maxStress :: Maybe Double
  , aerobicTrainingEffectMessage :: Maybe Text
  , anaerobicTrainingEffectMessage :: Maybe Text
  , splitSummaries :: Maybe [SplitSummary]
  , isManualActivity :: Maybe Bool
  , moderateIntensityMinutes :: Maybe Double
  , vigorousIntensityMinutes :: Maybe Double
  , maxBottomTime :: Maybe Double
  , hasSeedFirstbeatProfile :: Maybe Bool
  , avgGradeAdjustedSpeed :: Maybe Double
  , avgWheelchairCadence :: Maybe Double
  , maxWheelchairCadence :: Maybe Double
  , avgJumpRopeCadence :: Maybe Double
  , maxJumpRopeCadence :: Maybe Double
  , gameName :: Maybe Text
  , differenceBodyBattery :: Maybe Double
  , gameType :: Maybe Text
  , beginPackWeight :: Maybe Double
  , fastestSplit_1000 :: Maybe Double
  , fastestSplit_1609 :: Maybe Double
  , fastestSplit_5000 :: Maybe Double
  , fastestSplit_10000 :: Maybe Double
  , fastestSplit_21098 :: Maybe Double
  , fastestSplit_42195 :: Maybe Double
  , fastestSplit_40000 :: Maybe Double
  , fastestSplit_100 :: Maybe Double
  , fastestSplit_400 :: Maybe Double
  , fastestSplit_750 :: Maybe Double
  , fastestSplit_1500 :: Maybe Double
  , fastestSplit_91 :: Maybe Double
  , fastestSplit_457 :: Maybe Double
  , fastestSplit_914 :: Maybe Double
  , fastestSplit_1508 :: Maybe Double
  , impactLoad :: Maybe Double
  , avgStepSpeedLoss :: Maybe Double
  , avgStepSpeedLossPercent :: Maybe Double
  , hrTimeInZone_1 :: Maybe Double
  , hrTimeInZone_2 :: Maybe Double
  , hrTimeInZone_3 :: Maybe Double
  , hrTimeInZone_4 :: Maybe Double
  , hrTimeInZone_5 :: Maybe Double
  , powerTimeInZone_1 :: Maybe Double
  , powerTimeInZone_2 :: Maybe Double
  , powerTimeInZone_3 :: Maybe Double
  , powerTimeInZone_4 :: Maybe Double
  , powerTimeInZone_5 :: Maybe Double
  , powerTimeInZone_6 :: Maybe Double
  , powerTimeInZone_7 :: Maybe Double
  , longestPoolApneaInterval :: Maybe Double
  , avgForce :: Maybe Double
  , maxForce :: Maybe Double
  , normalizedForce :: Maybe Double
  , poolApneaBreathHoldDuration :: Maybe Double
  , deviceDisplayUnitsDTO :: Maybe DeviceDisplayUnits
  , endTimeGMT :: Maybe Text
  , qualifyingDive :: Maybe Bool
  , multiDayActivityUUIDs :: Maybe [Text]
  , activityUUID :: Maybe Text
  , carbonOffset :: Maybe Double
  , packWeightCalories :: Maybe Double
  , standingTime :: Maybe Double
  , seatedTime :: Maybe Double
  , maxStandingPower :: Maybe Double
  , maxSeatedPower :: Maybe Double
  , avgStandingPower :: Maybe Double
  , avgSeatedPower :: Maybe Double
  , parent :: Maybe Bool
  , decoDive :: Maybe Bool
  , elevationCorrected :: Maybe Bool
  , pr :: Maybe Bool
  , manualActivity :: Maybe Bool
  , favorite :: Maybe Bool
  , autoCalcCalories :: Maybe Bool
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON Activity where
  parseJSON = genericParseJSON defaultOptions

instance ToJSON Activity where
  toJSON = genericToJSON defaultOptions

------------------------------------------------------------------------------
-- Nested types

-- | Used for @activityType@, @eventType@ and @privacy@.
data TypeInfo = TypeInfo
  { tiTypeId :: Maybe Int
  , tiTypeKey :: Maybe Text
  , tiParentTypeId :: Maybe Int
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON TypeInfo where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON TypeInfo where
  toJSON = genericToJSON (prefixOptions 2)

-- | Used for @unitOfPoolLength@, @weightUnit@ and @visibilityUnit@.
newtype Unit = Unit
  { unUnitKey :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON Unit where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON Unit where
  toJSON = genericToJSON (prefixOptions 2)

data ActivityComment = ActivityComment
  { cmConversationCommentUuid :: Maybe Text
  , cmConversationCommentPk :: Maybe Int
  , cmConversationUuid :: Maybe Text
  , cmActivityCommentPk :: Maybe Int
  , cmAuthorSocProfilePk :: Maybe Int
  , cmAuthorDisplayName :: Maybe Text
  , cmAuthorFullName :: Maybe Text
  , cmAuthorUserProfilePk :: Maybe Int
  , cmAuthorImageUrl :: Maybe Text
  , cmBody :: Maybe Text
  , cmActivityId :: Maybe Int
  , cmActivityCommentLikeCount :: Maybe Int
  , cmRequestorCanEdit :: Maybe Bool
  , cmRequestorCanDelete :: Maybe Bool
  , cmAuthorPro :: Maybe Bool
  , cmCreateDate :: Maybe Text
  , cmLastUpdatedDate :: Maybe Text
  , cmActivityCommentLikedByUser :: Maybe Bool
  , cmActivityCommentLikeDisplayNames :: Maybe [Text]
  , cmActivityCommentLikeFullNames :: Maybe [Text]
  , cmGroupPk :: Maybe Int
  , cmActivityCommentLikeAuthors :: Maybe [LikeAuthor]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ActivityComment where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON ActivityComment where
  toJSON = genericToJSON (prefixOptions 2)

-- | A user who liked an activity or comment.
data LikeAuthor = LikeAuthor
  { laUserProfilePk :: Maybe Int
  , laDisplayname :: Maybe Text
  , laFullname :: Maybe Text
  , laProfileImageUrlLarge :: Maybe Text
  , laProfileImageUrlMedium :: Maybe Text
  , laProfileImageUrlSmall :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON LikeAuthor where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON LikeAuthor where
  toJSON = genericToJSON (prefixOptions 2)

data SummarizedExerciseSet = SummarizedExerciseSet
  { seCategory :: Maybe Text
  , seSubCategory :: Maybe Text
  , seReps :: Maybe Double
  , seVolume :: Maybe Double
  , seDuration :: Maybe Double
  , seSets :: Maybe Double
  , seMaxWeight :: Maybe Double
  , sePeakPower :: Maybe Double
  , seConcentricMeanVelocity :: Maybe Double
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SummarizedExerciseSet where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON SummarizedExerciseSet where
  toJSON = genericToJSON (prefixOptions 2)

data SummarizedDiveInfo = SummarizedDiveInfo
  { diWeight :: Maybe Double
  , diWeightUnit :: Maybe Unit
  , diVisibility :: Maybe Double
  , diVisibilityUnit :: Maybe Unit
  , diSurfaceCondition :: Maybe Text
  , diCurrent :: Maybe Text
  , diWaterType :: Maybe Double
  , diWaterDensity :: Maybe Double
  , diSummarizedDiveGases :: Maybe [DiveGas]
  , diTotalSurfaceTime :: Maybe Double
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SummarizedDiveInfo where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON SummarizedDiveInfo where
  toJSON = genericToJSON (prefixOptions 2)

data DiveGas = DiveGas
  { dgHeliumContent :: Maybe Double
  , dgOxygenContent :: Maybe Double
  , dgGasIndex :: Maybe Double
  , dgGasMode :: Maybe Double
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON DiveGas where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON DiveGas where
  toJSON = genericToJSON (prefixOptions 2)

-- | Used for @maxGradeValue@ in split summaries.
data ValueScale = ValueScale
  { vsValueKey :: Maybe Text
  , vsScale :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ValueScale where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON ValueScale where
  toJSON = genericToJSON (prefixOptions 2)

data SplitSummary = SplitSummary
  { spNoOfSplits :: Maybe Int
  , spMaxGradeValue :: Maybe ValueScale
  , spTotalAscent :: Maybe Double
  , spDuration :: Maybe Double
  , spSplitType :: Maybe Text
  , spNumClimbSends :: Maybe Int
  , spMaxElevationGain :: Maybe Double
  , spAverageElevationGain :: Maybe Double
  , spMaxDistance :: Maybe Double
  , spMaxDistanceWithPrecision :: Maybe Double
  , spDistance :: Maybe Double
  , spAverageSpeed :: Maybe Double
  , spMaxSpeed :: Maybe Double
  , spMode :: Maybe Text
  , spNumFalls :: Maybe Int
  , spAvgStress :: Maybe Double
  , spAvgStressWin :: Maybe Double
  , spAvgStressLoss :: Maybe Double
  , spAvgStressDraw :: Maybe Double
  , spGamesWon :: Maybe Int
  , spGamesNotWon :: Maybe Int
  , spGamesAverageWon :: Maybe Double
  , spElevationLoss :: Maybe Double
  , spMaxPackWeight :: Maybe Double
  , spAvgPackWeight :: Maybe Double
  , spMaxDuration :: Maybe Double
  , spAvgReactionTime :: Maybe Double
  , spMinReactionTime :: Maybe Double
  , spAvgDistanceToMaxSpeed :: Maybe Double
  , spAvgStepFrequency :: Maybe Double
  , spMaxStepFrequency :: Maybe Double
  , spAvgStepLength :: Maybe Double
  , spVerticalRatio :: Maybe Double
  , spVerticalOscillation :: Maybe Double
  , spAvgGroundContactBalanceLeft :: Maybe Double
  , spAvgGroundContactTime :: Maybe Double
  , spAvgStanceTimePercent :: Maybe Double
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitSummary where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON SplitSummary where
  toJSON = genericToJSON (prefixOptions 2)

data DeviceDisplayUnits = DeviceDisplayUnits
  { ddDistanceDisplayMeasure :: Maybe Text
  , ddElevationDisplayMeasure :: Maybe Text
  , ddSpeedDisplayMeasure :: Maybe Text
  , ddVerticalSpeedDisplayMeasure :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON DeviceDisplayUnits where
  parseJSON = genericParseJSON (prefixOptions 2)

instance ToJSON DeviceDisplayUnits where
  toJSON = genericToJSON (prefixOptions 2)

------------------------------------------------------------------------------
-- Endpoint

type ActivityListService =
  "activitylist-service"
    :> "activities"
    :> "search"
    :> "activities"
    :> Header "Authorization" Text
    :> QueryParam "limit" Int
    :> Get '[JSON] [Activity]

-- | Exchange a personal API key (@ApiKey ...@ header) for a bearer token.
type TokenService =
  "personalapitoken-service"
    :> "personal-api"
    :> "personal-api-key"
    :> "token"
    :> Header "Authorization" Text
    :> Post '[PlainText] Text
