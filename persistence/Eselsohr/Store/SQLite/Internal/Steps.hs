{- |
Module      : Eselsohr.Store.SQLite.Internal.Steps
Description : Steps that each need the success of those before
-}
module Eselsohr.Store.SQLite.Internal.Steps (inOrder, attempt) where

import Control.Exception (IOException, try)
import Data.Bifunctor (first)

-- | Run the steps until one fails.
inOrder :: [IO (Either err ())] -> IO (Either err ())
inOrder [] = pure (Right ())
inOrder (step : later) = step >>= either (pure . Left) (const (inOrder later))

-- | Give the error if the action throws an 'IOException'.
attempt :: err -> IO a -> IO (Either err a)
attempt err action = first (const err) <$> try @IOException action
