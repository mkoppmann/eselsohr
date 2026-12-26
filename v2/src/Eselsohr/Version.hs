{- |
Module      : Eselsohr.Version
Description : Package version

The version from the metadata of the Cabal package, which @--version@ prints.
-}
module Eselsohr.Version (version) where

import Data.Version (showVersion)
import PackageInfo_eselsohr_v2 qualified as Package

version :: String
version = showVersion Package.version
