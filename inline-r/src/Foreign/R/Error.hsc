-- |
-- Copyright: (C) 2013 Amgen, Inc.
--
-- Exception type wrapping errors thrown by the R runtime.

{-# LANGUAGE CPP #-}
module Foreign.R.Error
  ( RError(..)
  ) where

import Control.Exception

data RError = RError String

instance Show RError where
  show (RError s)      = "R Runtime Error: " ++ s

instance Exception RError
