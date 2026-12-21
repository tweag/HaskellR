{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ViewPatterns #-}
module Test.Literal
  ( tests )
  where

import Control.Exception (SomeException, displayException, evaluate, try)
import Data.List (isInfixOf)
import Data.Singletons (sing)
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
  , testCase "fromSomeSEXP reads integer-backed POSIXct values" $ runRegion $ do
      s <- [r| structure(-1L, class = c("POSIXct", "POSIXt"), tzone = "UTC") |]
      io $ posixSecondsToUTCTime (-1) @=? (fromSomeSEXP s :: UTCTime)
      epoch <- [r| structure(0L, class = c("POSIXct", "POSIXt"), tzone = "UTC") |]
      io $ posixSecondsToUTCTime 0 @=? (fromSomeSEXP epoch :: UTCTime)
      result <- io $ (try (evaluate (fromSomeSEXP epoch :: Double)) :: IO (Either SomeException Double))
      io $ case result of
        Left _ -> return ()
        Right _ -> assertFailure "Expected integer storage to be rejected for Double"
  , testCase "fromSomeSEXP rejects missing integer-backed POSIXct values" $ runRegion $ do
      s <- [r| structure(NA_integer_, class = c("POSIXct", "POSIXt"), tzone = "UTC") |]
      result <- io $ try (evaluate (fromSomeSEXP s :: UTCTime))
      io $ case result of
        Left e -> assertBool (displayException (e :: SomeException))
                    ("Expected finite POSIX seconds" `isInfixOf` displayException e)
        Right _ -> assertFailure "Expected missing timestamp to be rejected"
  , testCase "fromSomeSEXP rejects non-singleton integer-backed POSIXct values" $ runRegion $ do
      s <- [r| structure(c(1L, 2L), class = c("POSIXct", "POSIXt"), tzone = "UTC") |]
      result <- io $ try (evaluate (fromSomeSEXP s :: UTCTime))
      io $ case result of
        Left e -> assertBool (displayException (e :: SomeException))
                    ("Not a singleton vector" `isInfixOf` displayException e)
        Right _ -> assertFailure "Expected non-singleton timestamp to be rejected"
  , testCase "fromSomeSEXP rejects Date values" $ runRegion $ do
      s <- [r| structure(1.0, class = "Date") |]
      result <- io $ try (evaluate (fromSomeSEXP s :: UTCTime))
      io $ case result of
        Left e -> assertBool (displayException (e :: SomeException))
                    ("Expected a POSIXct object" `isInfixOf` displayException e)
        Right _ -> assertFailure "Expected Date value to be rejected"
  , testCase "fromSEXP rejects unclassed numeric values" $ runRegion $ do
      s <- mkSEXP (1.0 :: Double)
      result <- io $ try (evaluate (fromSEXP s :: UTCTime))
      io $ case result of
        Left e -> assertBool (displayException (e :: SomeException))
                    ("Expected a POSIXct object" `isInfixOf` displayException e)
        Right _ -> assertFailure "Expected unclassed numeric value to be rejected"
  , testCase "roundtrip preserves UTCTime" $ runRegion $ do
      t' <- fromSEXP <$> mkSEXP sampleTime
      io $ sampleTime @=? t'
  , testCase "string vector literal survives garbage collection" $ runRegion $ do
      let xs = ["string-" ++ show i | i <- [1 .. 2000 :: Int]]
      s <- mkSEXP xs
      _ <- [r| gc() |]
      io $ xs @=? (fromSEXP s :: [String])
  , testCase "generic vector literal survives garbage collection" $ runRegion $ do
      xs <- mapM (\i -> mkSEXP (fromIntegral i :: Double)) [1 .. 500 :: Int]
      ys <- io $ R.withProtected
              (R.unsafeRelease <$>
                mkProtectedSEXPVectorIO (sing :: R.SSEXPTYPE 'R.Vector) xs)
              $ \v -> do
                R.gc
                mapM (\i -> do
                  se <- R.readVector v i
                  return (fromSomeSEXP se :: Double)) ([0 .. 499] :: [Int])
      io $ ([1 .. 500] :: [Double]) @=? ys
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
