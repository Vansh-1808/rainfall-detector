{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_rainfall_detector (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "rainfall_detector"
version :: Version
version = Version [0,1,0,0] []

synopsis :: String
synopsis = "High-Fidelity Computational Detection of Extreme Rainfall Events"
copyright :: String
copyright = ""
homepage :: String
homepage = ""
