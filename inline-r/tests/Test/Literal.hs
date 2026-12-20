{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ViewPatterns #-}
module Test.Literal
  ( tests )
  where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime(..), secondsToDiffTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import qualified Foreign.R as R
import H.Prelude
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "UTCTime literal"
  [ testCase "mkSEXPIO produces a POSIXct object" $ runRegion $ do
      let t = sampleTime
      x <- mkSEXP t
      R.SomeSEXP (hexp -> Logical [R.TRUE]) <- [r| is.object(x_hs) |]
      cls <- [r| class(x_hs) |]
      io $ (["POSIXct", "POSIXt"] :: [String]) @=? (fromSomeSEXP cls)
      tz <- [r| attr(x_hs, "tzone") |]
      io $ (["UTC"] :: [String]) @=? (fromSomeSEXP tz)
      secs <- [r| as.numeric(x_hs) |]
      io $ (realToFrac (utcTimeToPOSIXSeconds t) :: Double) @=? (fromSomeSEXP secs)
  , testCase "fromSEXP reads R POSIXct values" $ runRegion $ do
      s <- [r| as.POSIXct("2020-01-02 03:25:45", tz = "UTC") |]
      io $ sampleTime @=? (fromSomeSEXP s :: UTCTime)
  , testCase "roundtrip preserves UTCTime" $ runRegion $ do
      t' <- fromSEXP <$> mkSEXP sampleTime
      io $ sampleTime @=? t'
  , testCase "roundtrip preserves fractional and negative timestamps" $
      mapM_ roundtrip
        ([ posixSecondsToUTCTime 0
         , posixSecondsToUTCTime (-1)
         , posixSecondsToUTCTime 1609459200.25
         ] :: [UTCTime])
  ]
  where
    sampleTime :: UTCTime
    sampleTime = UTCTime (fromGregorian 2020 1 2) (secondsToDiffTime 12345)

    roundtrip :: UTCTime -> IO ()
    roundtrip t = runRegion $ do
      t' <- fromSEXP <$> mkSEXP (t :: UTCTime)
      io $ t @=? t'
