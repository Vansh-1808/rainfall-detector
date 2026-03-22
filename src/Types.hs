-- =============================================================================
-- Types.hs
-- Domain Models, Strict Newtypes, and Algebraic Data Types
-- for the Extreme Rainfall Detection System.
--
-- ACADEMIC NOTE:
--   This module demonstrates Haskell's STRONG TYPING system through:
--     1. Newtype wrappers that prevent unit confusion (mm vs. counts)
--     2. Sum types (ADTs) for mutually exclusive data sources
--     3. Derived and manual Aeson instances for safe JSON serialisation
-- =============================================================================

{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Types
  ( -- * Newtypes
    Precipitation(..)
  , StationID(..)
  , Latitude(..)
  , Longitude(..)
    -- * Enumerations
  , DatasetSource(..)
  , SeverityLevel(..)
    -- * Core Records
  , RainfallRecord(..)
  , Station(..)
  , ExtremeEvent(..)
  , AnalysisSummary(..)
  ) where

import           Data.Aeson
import           Data.Text    (Text)
import qualified Data.Text    as T
import           GHC.Generics (Generic)

-- =============================================================================
-- SECTION 1: Newtype Wrappers
-- Using newtypes ensures the compiler enforces domain semantics.
-- E.g., you can never accidentally pass a Latitude where Longitude is expected.
-- =============================================================================

-- | Precipitation in millimetres. Wraps a Double but is type-distinct.
newtype Precipitation = Precipitation { getPrecipitation :: Double }
  deriving (Show, Eq, Ord, Generic, ToJSON, FromJSON)

-- | Unique identifier for a weather monitoring station.
newtype StationID = StationID { getStationID :: Text }
  deriving (Show, Eq, Ord, Generic, ToJSON, FromJSON)

-- | Geographic latitude in decimal degrees.
newtype Latitude = Latitude { getLatitude :: Double }
  deriving (Show, Eq, Ord, Generic, ToJSON, FromJSON)

-- | Geographic longitude in decimal degrees.
newtype Longitude = Longitude { getLongitude :: Double }
  deriving (Show, Eq, Ord, Generic, ToJSON, FromJSON)

-- =============================================================================
-- SECTION 2: Sum Types (ADTs)
-- Sum types model domain variants that are mutually exclusive.
-- =============================================================================

-- | Source dataset for a rainfall record — either Indian Meteorological Dept.
--   or NOAA Global Historical Climatology Network.
data DatasetSource
  = IMD         -- ^ India Meteorological Department
  | NOAA_GHCN   -- ^ NOAA Global Historical Climatology Network
  deriving (Show, Eq, Ord, Generic)

instance ToJSON DatasetSource where
  toJSON IMD       = String "IMD"
  toJSON NOAA_GHCN = String "NOAA_GHCN"

instance FromJSON DatasetSource where
  parseJSON (String "IMD")       = pure IMD
  parseJSON (String "NOAA_GHCN") = pure NOAA_GHCN
  parseJSON _                    = fail "Unknown DatasetSource"

-- | Qualitative severity level assigned after threshold analysis.
data SeverityLevel
  = Normal      -- ^ Below extreme threshold
  | Heavy       -- ^ Significant rainfall (≥ 64.5 mm/day IMD classification)
  | VeryHeavy   -- ^ Extreme rainfall (≥ 115.6 mm/day)
  | Exceptional -- ^ Catastrophic / above 99th percentile
  deriving (Show, Eq, Ord, Generic)

instance ToJSON SeverityLevel where
  toJSON Normal      = String "Normal"
  toJSON Heavy       = String "Heavy"
  toJSON VeryHeavy   = String "VeryHeavy"
  toJSON Exceptional = String "Exceptional"

instance FromJSON SeverityLevel where
  parseJSON (String "Normal")      = pure Normal
  parseJSON (String "Heavy")       = pure Heavy
  parseJSON (String "VeryHeavy")   = pure VeryHeavy
  parseJSON (String "Exceptional") = pure Exceptional
  parseJSON _                      = fail "Unknown SeverityLevel"

-- =============================================================================
-- SECTION 3: Product Types (Core Records)
-- These are the primary domain objects flowing through the pipeline.
-- =============================================================================

-- | A single daily rainfall observation from either IMD or NOAA GHCN.
data RainfallRecord = RainfallRecord
  { rrStationID    :: !StationID        -- ^ Station that recorded the observation
  , rrSource       :: !DatasetSource    -- ^ Which dataset this came from
  , rrYear         :: !Int              -- ^ Observation year
  , rrMonth        :: !Int              -- ^ Observation month (1–12)
  , rrDay          :: !Int              -- ^ Observation day (1–31)
  , rrPrecip       :: !Precipitation    -- ^ Recorded precipitation (mm)
  , rrQualityFlag  :: !Bool             -- ^ True = passes QC, False = anomaly/suspect
  } deriving (Show, Eq, Generic)

instance ToJSON RainfallRecord where
  toJSON r = object
    [ "stationId"   .= rrStationID r
    , "source"      .= rrSource r
    , "year"        .= rrYear r
    , "month"       .= rrMonth r
    , "day"         .= rrDay r
    , "precipitation_mm" .= getPrecipitation (rrPrecip r)
    , "qualityFlag" .= rrQualityFlag r
    ]

-- | A physical weather monitoring station.
data Station = Station
  { stationId     :: !StationID
  , stationName   :: !Text
  , stationLat    :: !Latitude
  , stationLon    :: !Longitude
  , stationSource :: !DatasetSource
  } deriving (Show, Eq, Generic)

instance ToJSON Station where
  toJSON s = object
    [ "id"       .= stationId s
    , "name"     .= stationName s
    , "lat"      .= getLatitude  (stationLat s)
    , "lon"      .= getLongitude (stationLon s)
    , "source"   .= stationSource s
    ]

-- | A detected extreme rainfall event, produced by the analytics engine.
data ExtremeEvent = ExtremeEvent
  { evStationID   :: !StationID
  , evStationName :: !Text
  , evDate        :: !Text           -- ^ ISO-8601 date string "YYYY-MM-DD"
  , evPrecip      :: !Precipitation  -- ^ Observed precipitation
  , evThreshold   :: !Precipitation  -- ^ 99th-percentile threshold exceeded
  , evSeverity    :: !SeverityLevel
  , evSource      :: !DatasetSource
  } deriving (Show, Eq, Generic)

instance ToJSON ExtremeEvent where
  toJSON e = object
    [ "stationId"         .= evStationID e
    , "stationName"       .= evStationName e
    , "date"              .= evDate e
    , "precipitation_mm"  .= getPrecipitation (evPrecip e)
    , "threshold_mm"      .= getPrecipitation (evThreshold e)
    , "severity"          .= evSeverity e
    , "source"            .= evSource e
    ]

-- | High-level summary statistics returned by the /api/summary endpoint.
data AnalysisSummary = AnalysisSummary
  { sumMaxRainfall      :: !Double   -- ^ Maximum single-day precipitation observed (mm)
  , sumTotalRecords     :: !Int      -- ^ Total records processed
  , sumActiveStations   :: !Int      -- ^ Count of stations contributing data
  , sumExtremeEvents    :: !Int      -- ^ Count of extreme events detected
  , sumDataAnomalies    :: !Int      -- ^ Count of quality-flag failures
  , sumMeanRainfall     :: !Double   -- ^ Mean precipitation across all records (mm)
  , sumThreshold99      :: !Double   -- ^ Computed 99th-percentile threshold (mm)
  , sumChartLabels      :: ![Text]   -- ^ ISO date labels for the chart
  , sumChartData        :: ![Double] -- ^ Daily precipitation values for chart
  } deriving (Show, Eq, Generic)

instance ToJSON AnalysisSummary where
  toJSON s = object
    [ "maxRainfall_mm"   .= sumMaxRainfall s
    , "totalRecords"     .= sumTotalRecords s
    , "activeStations"   .= sumActiveStations s
    , "extremeEvents"    .= sumExtremeEvents s
    , "dataAnomalies"    .= sumDataAnomalies s
    , "meanRainfall_mm"  .= sumMeanRainfall s
    , "threshold99_mm"   .= sumThreshold99 s
    , "chartLabels"      .= sumChartLabels s
    , "chartData"        .= sumChartData s
    ]
