{- |
Module      : Eselsohr.Store.SQLite.Holder
Description : What a protected operation gets about the holder of a link
-}
module Eselsohr.Store.SQLite.Holder
    ( Holder (holderBearer, holderClock)
    , withHolder
    , newHolder
    ) where

import Data.Time (UTCTime)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection)
import Eselsohr.Store.SQLite.Internal.Authority (Holder (..), newHolder)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError, withExistingCollection)

-- | Open the collection that the bearer names.
withHolder :: CollectionDirectory -> IO UTCTime -> Bearer -> (Holder -> IO a) -> IO (Either OpenError a)
withHolder directory clock bearer use =
    withExistingCollection directory (bearerCollection bearer) $ \connection -> use (newHolder connection bearer clock)
