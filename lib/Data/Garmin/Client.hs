{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | Servant client: exchange a personal API key for a token, then fetch
-- activities.
module Data.Garmin.Client (fetchToken, fetchActivities, fetchDetail) where

import Data.Garmin.API
import Data.Garmin.Activity (ActivityDetail)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client.TLS (newTlsManager)
import Servant.API (Capture, Get, Header, JSON, (:>))
import Servant.Client

type ActivityDetailService =
  "activity-service"
    :> "activity"
    :> Capture "activityId" Int
    :> Header "Authorization" Text
    :> Get '[JSON] ActivityDetail

tokenC :: Maybe Text -> ClientM Text
tokenC = client (Proxy :: Proxy TokenService)

activitiesC :: Maybe Text -> Maybe Int -> ClientM [Activity]
activitiesC = client (Proxy :: Proxy ActivityListService)

detailC :: Int -> Maybe Text -> ClientM ActivityDetail
detailC = client (Proxy :: Proxy ActivityDetailService)

run :: ClientM a -> IO (Either ClientError a)
run m = do
  mgr <- newTlsManager
  env <- mkClientEnv mgr <$> parseBaseUrl "https://personal.connectapi.garmin.com"
  runClientM m env

-- | Exchange a personal API key for a bearer token.
fetchToken :: Text -> IO (Either ClientError Text)
fetchToken key = fmap T.strip <$> run (tokenC (Just ("ApiKey " <> key)))

-- | Most recent activities, newest first (raw list shape).
fetchActivities :: Text -> Int -> IO (Either ClientError [Activity])
fetchActivities token n = run (activitiesC (Just ("Bearer " <> token)) (Just n))

-- | One activity as a domain type.
fetchDetail :: Text -> Int -> IO (Either ClientError ActivityDetail)
fetchDetail token i = run (detailC i (Just ("Bearer " <> token)))
