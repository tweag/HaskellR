{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ViewPatterns #-}
module Test.Literal
  ( tests )
  where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Memory.Region (V)
import Data.List (isInfixOf)
import Data.Singletons (sing)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime(..), secondsToDiffTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import qualified Foreign.R as R
import Foreign (Ptr, peek)
import Foreign.C.Types (CInt)
import H.Prelude
import Test.Tasty
import Test.Tasty.HUnit

#include <Rversion.h>

#if defined(R_VERSION) && R_VERSION >= R_Version(3, 1, 0)
foreign import ccall "&R_PPStackTop" ppStackTop :: Ptr CInt
#endif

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
  , testCase "Text literal rejects embedded NUL" $ runRegion $ do
      result <- io $ (try (mkSEXPIO (T.pack "a\0b") >>= evaluate . fromSEXP)
                  :: IO (Either SomeException String))
      io $ case result of
        Left e -> assertBool (displayException (e :: SomeException))
                    ("NUL" `isInfixOf` displayException e)
        Right _ -> assertFailure "Expected Text literal with NUL to be rejected"
  , testCase "allocVector rejects negative length" $ runRegion $ do
      result <- io $ (try (R.allocVector (sing :: R.SSEXPTYPE 'R.Int) (-1))
                  :: IO (Either SomeException (R.SEXP V 'R.Int)))
      io $ case result of
        Left e -> assertBool (displayException (e :: SomeException))
                    ("negative" `isInfixOf` displayException e)
        Right _ -> assertFailure "Expected negative vector length to be rejected"
  , testCase "readVector rejects out-of-range index" $ runRegion $ do
      result <- io $
        R.withProtected (R.allocVector (sing :: R.SSEXPTYPE 'R.Vector) 1) $ \v ->
          try (R.readVector v 1 >> return ()) :: IO (Either SomeException ())
      io $ case result of
        Left _ -> return ()
        Right _ -> assertFailure "Expected out-of-range vector read to fail"
  , testCase "readVector converts R errors to RError" $ runRegion $ do
      result <- io $
        R.withProtected (R.allocVector (sing :: R.SSEXPTYPE 'R.String) 1) $ \v ->
          try (R.readVector (R.unsafeCoerce v :: R.SEXP V 'R.Vector) 0 >> return ())
            :: IO (Either SomeException ())
      io $ case result of
        Left e -> assertBool (displayException (e :: SomeException))
                    ("VECTOR_ELT" `isInfixOf` displayException e)
        Right _ -> assertFailure "Expected invalid VECTOR_ELT call to fail"
#if defined(R_VERSION) && R_VERSION >= R_Version(3, 1, 0)
  , testCase "evalEnv unprotects expressions on error" $ do
      stackBefore <- peek ppStackTop
      result <- (try $ runRegion $ do
          R.SomeSEXP e <- [r| parse(text="1; stop('boom'); 2") |]
          _ <- eval e
          return ()) :: IO (Either SomeException ())
      stackAfter <- peek ppStackTop
      case result of
        Left _ -> return ()
        Right _ -> assertFailure "Expected expression evaluation to fail"
      assertEqual "protection stack should be balanced" stackBefore stackAfter
  , testCase "mkProtectedSEXPVectorIO unprotects on error" $ do
      stackBefore <- peek ppStackTop
      result <- (try $ runRegion $ do
          xs <- mapM (\i -> mkSEXP (fromIntegral i :: Double)) [1..3 :: Int]
          _ <- io $ mkProtectedSEXPVectorIO (sing :: R.SSEXPTYPE 'R.String) xs
          return ()) :: IO (Either SomeException ())
      stackAfter <- peek ppStackTop
      case result of
        Left _ -> return ()
        Right _ -> assertFailure "Expected invalid string element to fail"
      assertEqual "protection stack should be balanced" stackBefore stackAfter
#endif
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
