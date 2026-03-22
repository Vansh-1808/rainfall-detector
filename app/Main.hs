-- =============================================================================
-- Main.hs
-- WAI/Warp Web Server — Routes, Handlers, and Application Entry Point
--
-- API Endpoints:
--   GET /             → Serves the frontend dashboard (index.html)
--   GET /api/summary  → AnalysisSummary JSON
--   GET /api/events   → [ExtremeEvent] JSON (top 50)
--   GET /api/stations → [Station] JSON
--
-- Build: cabal build
-- Run:   cabal run rainfall-detector
-- =============================================================================

{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import           Control.Exception            (IOException, catch)
import           Data.Aeson                   (encode, toJSON)


import qualified Data.ByteString.Lazy         as BL         -- lazy (for response bodies)
import qualified Data.ByteString.Lazy.Char8   as BLC
import           Network.HTTP.Types           (status200, status404,
                                               hContentType)
import           Network.Wai                  (Application, Response,
                                               pathInfo, responseLBS)
import           Network.Wai.Handler.Warp     (run)

import           Analytics                    (runAnalysisPipeline, mockStations)
import           Types

-- =============================================================================
-- Application entry point
-- =============================================================================

main :: IO ()
main = do
  let port = 8080 :: Int

  -- Execute the full analysis pipeline once at startup.
  -- Results are held in memory — purely functional memoisation.
  let (_, summary, events) = runAnalysisPipeline

  putStrLn "======================================================"
  putStrLn "  Extreme Rainfall Detection System -- Haskell Backend"
  putStrLn "======================================================"
  putStrLn $ "  Records processed : " ++ show (sumTotalRecords summary)
  putStrLn $ "  Extreme events     : " ++ show (sumExtremeEvents summary)
  putStrLn $ "  99th pct threshold : " ++ show (sumThreshold99 summary) ++ " mm"
  putStrLn $ "  Server running at  : http://localhost:" ++ show port
  putStrLn ""


  run port (app summary events)

-- =============================================================================
-- WAI Application (lightweight manual router)
-- =============================================================================

app :: AnalysisSummary -> [ExtremeEvent] -> Application
app summary events req respond =
  case pathInfo req of
    -- Root → serve the HTML dashboard
    [] ->
      serveHTML "index.html" respond

    -- GET /api/summary
    ["api", "summary"] ->
      respond $ jsonResp (encode (toJSON summary))

    -- GET /api/events (top 50)
    ["api", "events"] ->
      respond $ jsonResp (encode (toJSON (take 50 events)))

    -- GET /api/stations
    ["api", "stations"] ->
      respond $ jsonResp (encode (toJSON mockStations))

    -- 404 catch-all
    _ ->
      respond $ responseLBS
        status404
        [(hContentType, "application/json")]
        "{\"error\": \"Not found\"}"

-- | Build a JSON 200 response with CORS headers.
--   encode returns a lazy ByteString; responseLBS accepts lazy body.
jsonResp :: BL.ByteString -> Response
jsonResp body =
  responseLBS
    status200
    [ (hContentType,                  "application/json; charset=utf-8")
    , ("Access-Control-Allow-Origin", "*")
    ]
    body

-- | Serve an HTML file as a 200 response, or 404 if missing.
serveHTML :: FilePath -> (Response -> IO a) -> IO a
serveHTML path respond = do
  mContent <- readFileSafe path
  case mContent of
    Just content ->
      respond $ responseLBS
        status200
        [(hContentType, "text/html; charset=utf-8")]
        content
    Nothing ->
      respond $ responseLBS
        status404
        [(hContentType, "text/plain")]
        (BLC.pack $ "File not found: " ++ path)

-- | Read a file as a lazy ByteString, returning Nothing on IO error.
readFileSafe :: FilePath -> IO (Maybe BL.ByteString)
readFileSafe path =
  (Just <$> BL.readFile path)
  `catch`
  (\(_ :: IOException) -> return Nothing)
