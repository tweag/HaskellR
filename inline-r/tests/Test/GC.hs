{-# LANGUAGE DataKinds #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.GC
  ( tests )
  where

import           Control.Memory.Region
import           H.Prelude
import qualified Foreign.R as R
import qualified Foreign.R.Type as SingR

import Control.Exception (bracket)
import Test.Tasty hiding (defaultMain)
import Test.Tasty.HUnit
import System.Directory

import System.Mem (performMajorGC)

-- These tests only work with a version of R compiled
-- with --enable-strict-barrier.

tests :: TestTree
tests = testGroup "Automatic values"
    [ testCase "Live automatic not collected by GC" $
      bracket getCurrentDirectory setCurrentDirectory $ const $ do
        ((assertBool "Automatic value was not collected" . isInt) =<<) $ do
            runRegion $ do
              x <- automatic =<< io (R.allocVector SingR.SInt 1024 :: IO (R.SEXP V 'R.Int))
              io $ R.gc
              io $ R.withForeignSEXP x $ \sx -> return $ R.typeOf sx
    , testCase "Dead automatic collected by GC" $
      bracket getCurrentDirectory setCurrentDirectory $ const $ do
        ((assertBool "Automatic value was collected" . not . isInt) =<<) $ do
           runRegion $ do
              _ <- [r| gctorture(TRUE) |]
              y <- do
                x <- automatic =<< io (R.allocVector SingR.SInt 1024 :: IO (R.SEXP V 'R.Int))
                io $ R.withForeignSEXP x $ \sx -> return (R.unsexp sx)
              io $ performMajorGC
              io R.drainReleases
              _ <- io $ R.allocList 1
              return $! R.typeOf (R.sexp y :: R.SEXP G 'R.Int)
    ]
  where
    isInt (R.Int) = True
    isInt _       = False
