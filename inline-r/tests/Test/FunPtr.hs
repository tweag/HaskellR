{-# Language FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# Language GADTs #-}
{-# Language TemplateHaskell #-}
{-# Language ViewPatterns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE QuasiQuotes #-}
module Test.FunPtr
  ( tests )
  where

import Control.Memory.Region
import H.Prelude
import qualified Language.R.Internal.FunWrappers as R
import qualified Foreign.R as R
import qualified Foreign.R.Type as SingR
import qualified Language.R.Internal as R (r2)
import qualified Foreign.R.Internal as RI (callRFallible)

import Test.Tasty hiding (defaultMain)
import Test.Tasty.HUnit

import Control.Applicative
import Control.Concurrent.MVar
import Control.Exception (SomeException, throwIO, try)
import Control.Monad
import qualified Data.ByteString.Char8
import qualified Data.List as List
import Foreign (FunPtr, Ptr, castFunPtr)
import Foreign.C.Types (CInt)
import System.Mem.Weak
import System.Mem
import Prelude -- silence AMP warning

data HaveWeak a b = HaveWeak
       (R.SEXP0 -> IO R.SEXP0)
       (MVar (Weak (FunPtr (R.SEXP0 -> IO R.SEXP0))))

foreign import ccall "missing_r.h inline_r_funPtrToSEXP" funPtrToSEXP
    :: FunPtr () -> Int -> Ptr CInt -> IO (R.SEXP s 'R.ExtPtr)

instance Literal (HaveWeak a b) 'R.ExtPtr where
  mkSEXPIO (HaveWeak a box) = do
      z <- R.wrap1 a
      putMVar box =<< mkWeakPtr z Nothing
      RI.callRFallible "funPtrToSEXP" $ \failed ->
        funPtrToSEXP (castFunPtr z) 1 failed
  fromSEXP = error "not now"

sumDoubles :: [Double] -> Double
sumDoubles [] = 0
sumDoubles (x:xs) = x + sumDoubles xs

runArityFunction :: R.SEXP V 'R.ExtPtr -> [Double] -> R s Double
runArityFunction fn args = do
    result <- [r| do.call(fn_hs, as.list(args_hs)) |]
    return (dynSEXP result)

arityCase :: Literal a 'R.ExtPtr => String -> a -> [Double] -> Double -> TestTree
arityCase label fn args expected = testCase label $ do
    result <- (try $ runRegion $ do
        f <- mkSEXP fn
        runArityFunction (R.release f) args) :: IO (Either SomeException Double)
    case result of
      Left e -> assertFailure ("Unexpected error: " ++ show (e :: SomeException))
      Right x -> assertEqual "" expected x

sumArity0 :: R s Double
sumArity0 = return 0

sumArity1 :: Double -> R s Double
sumArity1 x1 = return (sumDoubles [x1])

sumArity2 :: Double -> Double -> R s Double
sumArity2 x1 x2 = return (sumDoubles [x1, x2])

sumArity3 :: Double -> Double -> Double -> R s Double
sumArity3 x1 x2 x3 = return (sumDoubles [x1, x2, x3])

sumArity4 :: Double -> Double -> Double -> Double -> R s Double
sumArity4 x1 x2 x3 x4 = return (sumDoubles [x1, x2, x3, x4])

sumArity5 :: Double -> Double -> Double -> Double -> Double -> R s Double
sumArity5 x1 x2 x3 x4 x5 = return (sumDoubles [x1, x2, x3, x4, x5])

sumArity6 :: Double -> Double -> Double -> Double -> Double -> Double -> R s Double
sumArity6 x1 x2 x3 x4 x5 x6 = return (sumDoubles [x1, x2, x3, x4, x5, x6])

sumArity7 :: Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> R s Double
sumArity7 x1 x2 x3 x4 x5 x6 x7 = return (sumDoubles [x1, x2, x3, x4, x5, x6, x7])

sumArity8 :: Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> Double -> R s Double
sumArity8 x1 x2 x3 x4 x5 x6 x7 x8 = return (sumDoubles [x1, x2, x3, x4, x5, x6, x7, x8])

sumArity9 :: Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> Double -> Double -> R s Double
sumArity9 x1 x2 x3 x4 x5 x6 x7 x8 x9 = return (sumDoubles [x1, x2, x3, x4, x5, x6, x7, x8, x9])

sumArity10 :: Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> Double -> Double -> Double -> R s Double
sumArity10 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 = return (sumDoubles [x1, x2, x3, x4, x5, x6, x7, x8, x9, x10])

sumArity11 :: Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> Double -> Double -> Double -> Double -> R s Double
sumArity11 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 = return (sumDoubles [x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11])

sumArity12 :: Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> Double -> Double -> Double -> Double -> Double -> R s Double
sumArity12 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 = return (sumDoubles [x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12])

sumArity20 :: Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> Double -> Double -> Double -> Double -> Double ->
    Double -> R s Double
sumArity20 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 = return (sumDoubles [x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20])

arityTests :: TestTree
arityTests = testGroup "callback arities"
  [ arityCase "arity 0" sumArity0 [] 0
  , arityCase "arity 1" sumArity1 ([1..1] :: [Double]) 1
  , arityCase "arity 2" sumArity2 ([1..2] :: [Double]) 3
  , arityCase "arity 3" sumArity3 ([1..3] :: [Double]) 6
  , arityCase "arity 4" sumArity4 ([1..4] :: [Double]) 10
  , arityCase "arity 5" sumArity5 ([1..5] :: [Double]) 15
  , arityCase "arity 6" sumArity6 ([1..6] :: [Double]) 21
  , arityCase "arity 7" sumArity7 ([1..7] :: [Double]) 28
  , arityCase "arity 8" sumArity8 ([1..8] :: [Double]) 36
  , arityCase "arity 9" sumArity9 ([1..9] :: [Double]) 45
  , arityCase "arity 10" sumArity10 ([1..10] :: [Double]) 55
  , arityCase "arity 11" sumArity11 ([1..11] :: [Double]) 66
  , arityCase "arity 12" sumArity12 ([1..12] :: [Double]) 78
  , arityCase "arity 20" sumArity20 ([1..20] :: [Double]) 210
  ]

tests :: TestTree
tests = testGroup "funptr"
  [ testCase "funptr is freed from R" $ do
      ((Nothing @=?) =<<) $ do
         hwr <- HaveWeak return <$> newEmptyMVar
         _ <- R.withProtected (mkSEXPIO hwr) $
           \sf -> R.withProtected (mkSEXPIO (2::Double)) $ \z ->
                     return $ R.r2 (Data.ByteString.Char8.pack ".Call") sf z
         replicateM_ 10 (R.allocVector SingR.SReal 1024 :: IO (R.SEXP V 'R.Real))
         replicateM_ 10 R.gc
         replicateM_ 10 performGC
         (\(HaveWeak _ x) -> takeMVar x >>= deRefWeak) hwr
  , testCase "funptr works in quasi-quotes" $
       (((2::Double) @=?) =<<) $ runRegion $ do
         let foo = (\x -> return $ x + 1) :: Double -> R s Double
         s <- [r| foo_hs(1) |]
         return $ dynSEXP s
  , testCase "Haskell exception in callback becomes R error" $ do
      result <- (try $ runRegion $ do
          let boom = (\_ -> io $ throwIO (userError "boom"))
                       :: Double -> R s Double
          _ <- [r| boom_hs(1) |]
          return ()) :: IO (Either SomeException ())
      case result of
        Left e -> assertBool "expected exception message"
                    (List.isInfixOf "boom" (show e))
        Right _ -> assertFailure "Expected callback exception to become an R error"
  , testCase "wrong callback arity is an R error" $ do
      result <- (try $ runRegion $ do
          let foo = (\x -> return (x + 1)) :: Double -> R s Double
          _ <- [r| foo_hs(1, 2) |]
          return ()) :: IO (Either SomeException ())
      case result of
        Left _ -> return ()
        Right _ -> assertFailure "Expected wrong arity to be rejected"
  , testCase "wrong callback argument type becomes an R error" $ do
      result <- (try $ runRegion $ do
          let foo = (\x -> return (x + 1)) :: Double -> R s Double
          _ <- [r| foo_hs("not a number") |]
          return ()) :: IO (Either SomeException ())
      case result of
        Left _ -> return ()
        Right _ -> assertFailure "Expected argument decoding to become an R error"
  , testCase "high-arity callback uses generic trampoline" $ do
      let f = (\a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 ->
                 return (a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9
                         + a10 + a11 + a12 + a13))
                :: Double -> Double -> Double -> Double -> Double -> Double
                -> Double -> Double -> Double -> Double -> Double -> Double
                -> Double -> R s Double
      result <- (try $ runRegion $ do
          s <- [r| f_hs(1,2,3,4,5,6,7,8,9,10,11,12,13) |]
          return (dynSEXP s :: Double)) :: IO (Either SomeException Double)
      case result of
        Left e -> assertFailure ("Unexpected error: " ++ show (e :: SomeException))
        Right x -> assertEqual "" (91 :: Double) x
  , testCase "high-arity callback rejects wrong arity" $ do
      let f = (\a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 ->
                 return (a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9
                         + a10 + a11 + a12 + a13))
                :: Double -> Double -> Double -> Double -> Double -> Double
                -> Double -> Double -> Double -> Double -> Double -> Double
                -> Double -> R s Double
      result <- (try $ runRegion $ do
          _ <- [r| f_hs(1,2,3,4,5,6,7,8,9,10,11,12) |]
          return ()) :: IO (Either SomeException ())
      case result of
        Left _ -> return ()
        Right _ -> assertFailure "Expected wrong high arity to be rejected"
  , arityTests
  ]
