{-# LANGUAGE DataKinds       #-}
{-# LANGUAGE QuasiQuotes     #-}
{-# LANGUAGE TemplateHaskell #-}
module Test.Matcher
  ( tests )
  where

import Control.Applicative
import Data.Int
import qualified Data.Vector.SEXP as V
import H.Prelude
import qualified Foreign.R as R
import Language.R.Matcher as P

import Test.Tasty hiding (defaultMain)
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "matcher"
  [ testCase "null" $ ((True @=?) =<<) $ do
       runRegion $ do
         s <- [r| NULL |]
         Right t <- matchOnly (P.null *> pure True <|> pure False) s
         return t
  , testCase "s3: pass non s3" $ ((True @=?) =<<) $ do
     runRegion  $ do
       s <- [r| c(1:10) |]
       Right t <- matchOnly (P.s3 ["matrix"] *> pure False <|> pure True) s
       return t
  , testCase "s3: matches matrix" $ ((True @=?) =<<) $ do
     runRegion  $ do
       s <- [r| x <- matrix(c(1:10)); class(x) <- "shmatrix"; x |]
       Right t <- matchOnly (P.s3 ["shmatrix"] *> pure True <|> pure False) s
       return t
  , testCase "typeOf: reads type" $ ((R.Int @=?) =<<) $ do
     runRegion $ do
       s <- [r| matrix(c(1:10)) |]
       Right t <- matchOnly P.typeOf s
       return t
  , testCase "guardType: proceeds" $ ((True @=?) =<<) $ do
     runRegion $ do
       s <- [r| matrix(c(1:10)) |]
       Right t <- matchOnly (P.guardType R.Int *> pure True <|> pure False) s
       return t
  , testCase "guardType: fails" $ ((True @=?) =<<) $ do
     runRegion $ do
       s <- [r| 1.0 |]
       Right t <- matchOnly (P.guardType R.Int *> pure False <|> pure True ) s
       return t
  , testCase "someAttribute" $ (([2,3::Int32] @=?) =<<) $ do
     runRegion $ do
       s <- [r| matrix(c(1:6), 2,3) |]
       Right t <- matchOnly (P.someAttribute "dim") s
       return (fromSEXP (R.cast SInt t))
  , testCase "someAttribute" $ (([2,3::Int32] @=?) =<<) $ do
     runRegion $ do
       s <- [r| matrix(c(1:6), 2,3) |]
       Right t <- matchOnly (P.attribute SInt "dim") s
       return (fromSEXP t)
  , testCase "getS3Class" $ ((["shmatrix"] @=?) =<<) $ do
     runRegion $ do
       s <- [r| x <- matrix(c(1:10),2,3); class(x) <- "shmatrix"; x |]
       Right t <- matchOnly P.getS3Class s
       return t
  , testCase "genericList: atomic vectors of different lengths" $
      ((expectedVectors @=?) =<<) $ do
        runRegion $ do
          s <- [r| list(c(1,2,3), c(4), numeric(0), c(5,6)) |]
          Right t <- matchOnly (P.genericList P.realVector) s
          return t
  , testCase "list: generic list with upper bound" $
      ((take 2 expectedVectors @=?) =<<) $ do
        runRegion $ do
          s <- [r| list(c(1,2,3), c(4), numeric(0), c(5,6)) |]
          Right t <- matchOnly (P.list 2 P.realVector) s
          return t
  , testCase "genericList: logical vectors" $
      ((expectedLogicals @=?) =<<) $ do
        runRegion $ do
          s <- [r| list(c(TRUE, FALSE, NA), logical(0), c(TRUE)) |]
          Right t <- matchOnly (P.genericList P.logicalVector) s
          return t
  ]

expectedVectors :: [V.Vector 'R.Real Double]
expectedVectors =
  [ V.fromList [1, 2, 3]
  , V.fromList [4]
  , V.fromList []
  , V.fromList [5, 6]
  ]

expectedLogicals :: [V.Vector 'R.Logical R.Logical]
expectedLogicals =
  [ V.fromList [R.TRUE, R.FALSE, R.NA]
  , V.fromList []
  , V.fromList [R.TRUE]
  ]
