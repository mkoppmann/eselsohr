{- |
Module      : Paths
Description : Paths for the libraries of the tests

The libraries with which the tests prepare and read files take a 'FilePath', so the tests convert what Eselsohr takes and returns.
'osPath' and 'filePath' call 'error' for a path that isn’t UTF-8.
-}
module Paths
    ( osPath
    , filePath
    , createLongDirectory
    ) where

import Control.Exception (displayException)
import System.Directory (canonicalizePath, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.OsPath (OsPath, decodeUtf, unsafeEncodeUtf)

osPath :: FilePath -> OsPath
osPath = unsafeEncodeUtf

filePath :: OsPath -> FilePath
filePath = either (error . displayException) id . decodeUtf

{- | Create a directory below another one, whose path without links has this length.
A path with 1024 characters is too long for macOS, and with 512 for the SQLite of other systems.
-}
createLongDirectory :: Int -> FilePath -> IO FilePath
createLongDirectory size directory = do
    path <- extended <$> canonicalizePath directory
    path <$ createDirectoryIfMissing True path
  where
    extended path =
        let missing = size - length path - 1
         in if missing <= 200 then path </> replicate missing 'd' else extended (path </> replicate 100 'd')
