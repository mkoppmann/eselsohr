{- |
Module      : Paths
Description : Paths for the libraries of the tests

The libraries with which the tests prepare and read files take a 'FilePath', so the tests convert what Eselsohr takes and returns.
Both functions call 'error' for a path that isn’t UTF-8.
-}
module Paths (osPath, filePath) where

import Control.Exception (displayException)
import System.OsPath (OsPath, decodeUtf, unsafeEncodeUtf)

osPath :: FilePath -> OsPath
osPath = unsafeEncodeUtf

filePath :: OsPath -> FilePath
filePath = either (error . displayException) id . decodeUtf
