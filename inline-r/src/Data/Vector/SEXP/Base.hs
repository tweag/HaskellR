-- |
-- Copyright: (C) 2013 Amgen, Inc.
--

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Data.Vector.SEXP.Base where

import Control.Monad (forM_, void)
import Control.Memory.Region

import Foreign.R.Type
import Data.Proxy (Proxy(..))
import Foreign (Ptr, castPtr)
import Foreign.R (SEXP, SomeSEXP(..))
import qualified Foreign.R as R

import Data.Singletons (SingI)

import Data.Complex (Complex)
import Data.Word (Word8)
import Data.Int (Int32)
import Foreign.Marshal.Array (advancePtr, copyArray, moveArray)
import Foreign.Storable (Storable, peekElemOff, pokeElemOff)

-- | Function from R types to the types of the representations of each element
-- in the vector.
type family ElemRep s (a :: SEXPTYPE) where
  ElemRep s 'Char    = Word8
  ElemRep s 'Logical = Logical
  ElemRep s 'Int     = Int32
  ElemRep s 'Real    = Double
  ElemRep s 'Complex = Complex Double
  ElemRep s 'String  = SEXP s 'Char
  ElemRep s 'Vector  = SomeSEXP s
  ElemRep s 'Expr    = SomeSEXP s
  ElemRep s 'Raw     = Word8

-- | 'ElemRep' in the form of a relation, for convenience.
type E s a b = ElemRep s a ~ b

-- | Read one element of an R vector. Reads do not need a GC write barrier.
readSEXPElement :: Storable a => SEXP s ty -> Int -> IO a
readSEXPElement sx i =
  peekElemOff (castPtr $ R.unsafeSEXPToVectorPtr sx) i

-- | Static dispatch for element access operations.
--
-- The element representation type is the second parameter. Instances for
-- pointer-valued elements use R's setters (and therefore the GC write
-- barrier); instances for atomic elements use raw memory operations.
class Storable a => VectorElement (ty :: SEXPTYPE) a where
  writeVectorElement :: SEXP s ty -> Int -> a -> IO ()

  -- | Copy elements between two vectors. The default performs an element-wise
  -- copy through the vector's write operation; atomic instances use raw memory
  -- copies instead.
  copyVectorElements :: forall s t. SEXP s ty -> Int -> SEXP t ty -> Int -> Int -> IO ()
  copyVectorElements src srcOff dst dstOff n =
    forM_ [0 .. n - 1] $ \i -> do
      x <- readSEXPElement src (srcOff + i) :: IO a
      writeVectorElement dst (dstOff + i) x

  -- | Move elements between two vectors, handling overlap. The default
  -- performs an element-wise copy in the safe direction; atomic instances use
  -- raw memory moves instead.
  moveVectorElements :: forall s t. SEXP s ty -> Int -> SEXP t ty -> Int -> Int -> IO ()
  moveVectorElements src srcOff dst dstOff n =
    forM_ order $ \i -> do
      x <- readSEXPElement src (srcOff + i) :: IO a
      writeVectorElement dst (dstOff + i) x
    where
      order
        | R.unsexp src == R.unsexp dst
        , dstOff > srcOff
        , dstOff < srcOff + n = [n - 1, n - 2 .. 0]
        | otherwise = [0 .. n - 1]

rawWriteElement :: Storable a => SEXP s ty -> Int -> a -> IO ()
rawWriteElement sx i x =
  pokeElemOff (castPtr $ R.unsafeSEXPToVectorPtr sx) i x

rawCopyElements :: forall a s t ty. Storable a
                => Proxy a
                -> SEXP s ty -> Int -> SEXP t ty -> Int -> Int -> IO ()
rawCopyElements _ src srcOff dst dstOff n =
  copyArray (ptr dst `advancePtr` dstOff)
            (ptr src `advancePtr` srcOff)
            n
  where
    ptr :: SEXP u ty -> Ptr a
    ptr = castPtr . R.unsafeSEXPToVectorPtr

rawMoveElements :: forall a s t ty. Storable a
                => Proxy a
                -> SEXP s ty -> Int -> SEXP t ty -> Int -> Int -> IO ()
rawMoveElements _ src srcOff dst dstOff n =
  moveArray (ptr dst `advancePtr` dstOff)
            (ptr src `advancePtr` srcOff)
            n
  where
    ptr :: SEXP u ty -> Ptr a
    ptr = castPtr . R.unsafeSEXPToVectorPtr

instance VectorElement 'R.String (SEXP r a) where
  writeVectorElement sx i x =
    R.writeString sx i (R.unsafeCoerce (R.unsafeRelease x))

instance VectorElement 'R.String (SomeSEXP r) where
  writeVectorElement sx i (SomeSEXP x) =
    R.writeString sx i (R.unsafeCoerce (R.unsafeRelease x))

instance VectorElement 'R.Vector (SomeSEXP r) where
  writeVectorElement sx i (SomeSEXP x) =
    void $ R.writeVector sx i (R.unsafeRelease x)

instance VectorElement 'R.Vector (SEXP r a) where
  writeVectorElement sx i x =
    void $ R.writeVector sx i (R.unsafeRelease x)

instance VectorElement 'R.Expr (SomeSEXP r) where
  writeVectorElement sx i (SomeSEXP x) =
    void $ R.writeVector sx i (R.unsafeRelease x)

instance VectorElement 'R.Expr (SEXP r a) where
  writeVectorElement sx i x =
    void $ R.writeVector sx i (R.unsafeRelease x)

instance Storable a => VectorElement 'R.Char a where
  writeVectorElement = rawWriteElement
  copyVectorElements = rawCopyElements (Proxy :: Proxy a)
  moveVectorElements = rawMoveElements (Proxy :: Proxy a)

instance Storable a => VectorElement 'R.Logical a where
  writeVectorElement = rawWriteElement
  copyVectorElements = rawCopyElements (Proxy :: Proxy a)
  moveVectorElements = rawMoveElements (Proxy :: Proxy a)

instance Storable a => VectorElement 'R.Int a where
  writeVectorElement = rawWriteElement
  copyVectorElements = rawCopyElements (Proxy :: Proxy a)
  moveVectorElements = rawMoveElements (Proxy :: Proxy a)

instance Storable a => VectorElement 'R.Real a where
  writeVectorElement = rawWriteElement
  copyVectorElements = rawCopyElements (Proxy :: Proxy a)
  moveVectorElements = rawMoveElements (Proxy :: Proxy a)

instance Storable a => VectorElement 'R.Complex a where
  writeVectorElement = rawWriteElement
  copyVectorElements = rawCopyElements (Proxy :: Proxy a)
  moveVectorElements = rawMoveElements (Proxy :: Proxy a)

instance Storable a => VectorElement 'R.Raw a where
  writeVectorElement = rawWriteElement
  copyVectorElements = rawCopyElements (Proxy :: Proxy a)
  moveVectorElements = rawMoveElements (Proxy :: Proxy a)

-- | Constraint synonym for all operations on vectors.
type VECTOR s ty a = (Storable a, IsVector ty, SingI ty, VectorElement ty a)

-- | Constraint synonym for all operations on vectors.
type SVECTOR ty a =
  (Storable a, IsVector ty, SingI ty, ElemRep V ty ~ a, VectorElement ty a)
