-- |
-- Copyright: (C) 2013 Amgen, Inc.
--
-- Facilities to get Haskell's garbage collector to manage the liveness of
-- values allocated on the R heap. By default, R values remain live so long as
-- the current region is extant. The R garbage collector may only free them
-- after the end of the region. Sometimes, this discipline incurs too high of
-- a memory usage and nested regions are not always a solution.
--
-- This module enables registering a callback with the GHC garbage collector. In
-- this way, when the GHC garbage collector detects that a value is no longer
-- live, we can notify the R garbage collector of this fact. The R garbage
-- collector is then free to deallocate the memory associated with the value
-- soon after that.
--
-- This module hence offers an alternative, more flexible memory management
-- discipline, at a performance cost. In particular, collections of many small,
-- short-lived objects are best managed using regions.

{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE RankNTypes #-}

module Language.R.GC
  ( automatic
  , automaticSome
  , SomeForeignSEXP(..)
  , withSomeForeignSEXP
  ) where

import Control.DeepSeq (NFData(..))
import Control.Memory.Region
import Control.Monad.R.Class
import qualified Foreign.R as R

-- | Declare memory management for this value to be automatic. That is, the
-- memory associated with it may be freed as soon as the garbage collector
-- notices that it is safe to do so.
--
-- The returned 'R.ForeignSEXP' owns the R object and keeps it alive for as
-- long as the value is reachable. Use 'R.withForeignSEXP' to access the
-- underlying 'R.SEXP' within a callback.
automatic :: MonadR m => R.SEXP s a -> m (R.ForeignSEXP a)
automatic = io . R.foreignSEXP

-- | A 'R.ForeignSEXP' with the R form tag existentially hidden.
data SomeForeignSEXP = forall a. SomeForeignSEXP (R.ForeignSEXP a)

instance NFData SomeForeignSEXP where
  rnf (SomeForeignSEXP fs) = fs `seq` ()

-- | 'automatic' for 'SomeSEXP'.
automaticSome :: MonadR m => R.SomeSEXP s -> m SomeForeignSEXP
automaticSome (R.SomeSEXP s) = SomeForeignSEXP <$> automatic s

-- | Run an action with the 'R.SEXP' behind a 'SomeForeignSEXP'. The object
-- remains alive for the duration of the callback.
withSomeForeignSEXP :: SomeForeignSEXP -> (forall a. R.SEXP V a -> IO r) -> IO r
withSomeForeignSEXP (SomeForeignSEXP fs) f = R.withForeignSEXP fs f
