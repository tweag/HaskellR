-- |
-- Copyright: (C) 2016 Tweag I/O Limited.

{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

module Data.Vector.SEXP.Mutable.Internal
  ( MVector(..)
  , W(..)
  , withW
  , proxyW
  , unsafeToPtr
  , readSEXPElement
  , writeSEXPElement
  , copySEXPElements
  , moveSEXPElements
  , release
  , unsafeRelease
  ) where

import Control.Memory.Region
import qualified Foreign.R as R

import Control.Monad (forM_, void)
import Control.Monad.Primitive (unsafePrimToPrim)
import Control.Monad.R.Internal
import Data.Int (Int32)
import Data.Proxy (Proxy(..))
import Data.Reflection (Reifies(..))
import Data.Singletons (fromSing, sing)
import qualified Data.Vector.Generic.Mutable as G
import Data.Vector.SEXP.Base
import Foreign (Storable(..), Ptr, castPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (advancePtr, copyArray, moveArray)
import Foreign.R (SEXP)
import Foreign.R.Type (IsVector, SSEXPTYPE)
import Internal.Error

-- | Mutable R vector. Represented in memory with the same header as 'SEXP'
-- nodes. The second type parameter is phantom, reflecting at the type level the
-- tag of the vector when viewed as a 'SEXP'. The tag of the vector and the
-- representation type are related via 'ElemRep'.
data MVector s ty a = MVector
  { mvectorBase :: {-# UNPACK #-} !(SEXP s ty)
  , mvectorOffset :: {-# UNPACK #-} !Int32
  , mvectorLength :: {-# UNPACK #-} !Int32
  }

-- | Internal wrapper type for reflection. First type parameter is the reified
-- type to reflect.
newtype W t ty s a = W { unW :: MVector s ty a }

instance (Reifies t (AcquireIO s), VECTOR s ty a) => G.MVector (W t ty) a where
#if MIN_VERSION_vector(0,11,0)
  basicInitialize _ = return ()
#endif
  {-# INLINE basicLength #-}
  basicLength (unW -> MVector _ _ len) = fromIntegral len

  {-# INLINE basicUnsafeSlice #-}
  basicUnsafeSlice j m (unW -> MVector ptr off _len) =
      W $ MVector ptr (off + fromIntegral j) (fromIntegral m)

  {-# INLINE basicOverlaps #-}
  basicOverlaps (unW -> MVector ptr1 off1 len1) (unW -> MVector ptr2 off2 len2) =
      ptr1 == ptr2 && (off2 < off1 + len1 || off1 < off2 + len2)

  {-# INLINE basicUnsafeNew #-}
  basicUnsafeNew n
    -- R calls using allocVector() for CHARSXP "defunct"...
    | fromSing (sing :: SSEXPTYPE ty) == R.Char =
      failure "Data.Vector.SEXP.Mutable.new"
              "R character vectors are immutable and globally cached. Use 'mkChar' instead."
    | otherwise = do
      sx <- unsafePrimToPrim (acquireIO =<< R.allocVector (sing :: SSEXPTYPE ty) n)
      return $ W $ MVector (R.unsafeRelease sx) 0 (fromIntegral n)
    where
      AcquireIO acquireIO = reflect (Proxy :: Proxy t)

  {-# INLINE basicUnsafeRead #-}
  basicUnsafeRead (unW -> mv) i =
      unsafePrimToPrim $
        readSEXPElement (mvectorBase mv) (fromIntegral (mvectorOffset mv) + i)

  {-# INLINE basicUnsafeWrite #-}
  basicUnsafeWrite (unW -> mv) i x =
      unsafePrimToPrim $
        writeSEXPElement (mvectorBase mv)
                         (fromIntegral (mvectorOffset mv) + i) x

  {-# INLINE basicUnsafeCopy #-}
  basicUnsafeCopy w1@(unW -> mv1) (unW -> mv2) = unsafePrimToPrim $
      copySEXPElements @_ @_ @_ @a
                       (mvectorBase mv2) (fromIntegral (mvectorOffset mv2))
                       (mvectorBase mv1) (fromIntegral (mvectorOffset mv1))
                       (G.basicLength w1)

  {-# INLINE basicUnsafeMove #-}
  basicUnsafeMove w1@(unW -> mv1) (unW -> mv2) = unsafePrimToPrim $
      moveSEXPElements @_ @_ @_ @a
                       (mvectorBase mv2) (fromIntegral (mvectorOffset mv2))
                       (mvectorBase mv1) (fromIntegral (mvectorOffset mv1))
                       (G.basicLength w1)

unsafeToPtr :: Storable a => MVector s ty a -> Ptr a
unsafeToPtr (MVector sx off _) =
    castPtr (R.unsafeSEXPToVectorPtr sx) `advancePtr` fromIntegral off

-- | Read one element of an R vector. Reads do not need a GC write barrier.
readSEXPElement :: Storable a => SEXP s ty -> Int -> IO a
readSEXPElement sx i =
    peekElemOff (castPtr $ R.unsafeSEXPToVectorPtr sx) i

-- | Extract a pointer-sized 'Storable' value as an R object pointer.
elementToSEXP0 :: forall a. Storable a => a -> IO R.SEXP0
elementToSEXP0 x
  | sizeOf x /= sizeOf (undefined :: R.SEXP0)
    || alignment x /= alignment (undefined :: R.SEXP0) =
      failure "writeSEXPElement"
              "Cannot write a non-pointer-sized value into a pointer-element vector."
  | otherwise = alloca $ \(p :: Ptr R.SEXP0) -> do
      poke (castPtr p :: Ptr a) x
      peek p

-- | The R vector types whose elements are pointers and therefore require a GC
-- write barrier when written.
isPointerElement :: R.SEXPTYPE -> Bool
isPointerElement R.String  = True
isPointerElement R.Vector  = True
isPointerElement R.Expr    = True
isPointerElement R.WeakRef = True
isPointerElement _         = False

-- | Write one element of an R vector.
--
-- Pointer-valued elements are written through @SET_STRING_ELT@ or
-- @SET_VECTOR_ELT@, so R's generational GC and reference counting observe the
-- new reference. Writing through the raw data pointer bypasses that barrier.
writeSEXPElement :: forall s ty a. (Storable a, IsVector ty)
                 => SEXP s ty -> Int -> a -> IO ()
writeSEXPElement sx i x =
  case fromSing (sing :: SSEXPTYPE ty) of
    R.String -> do
      p <- elementToSEXP0 x
      R.writeString (R.unsafeCoerce sx) i (R.sexp p)
    R.Vector -> do
      p <- elementToSEXP0 x
      void $ R.writeVector (R.unsafeCoerce sx :: SEXP s 'R.Vector) i
                            (R.sexp p :: SEXP s 'R.Any)
    R.Expr -> do
      p <- elementToSEXP0 x
      void $ R.writeVector (R.unsafeCoerce sx :: SEXP s 'R.Vector) i
                            (R.sexp p :: SEXP s 'R.Any)
    R.WeakRef -> do
      p <- elementToSEXP0 x
      void $ R.writeVector (R.unsafeCoerce sx :: SEXP s 'R.Vector) i
                            (R.sexp p :: SEXP s 'R.Any)
    _ -> pokeElemOff (castPtr $ R.unsafeSEXPToVectorPtr sx) i x

-- | Copy elements between two R vectors.
copySEXPElements :: forall s t ty a. (Storable a, IsVector ty)
                 => SEXP s ty  -- ^ Source vector.
                 -> Int        -- ^ Source offset.
                 -> SEXP t ty  -- ^ Target vector.
                 -> Int        -- ^ Target offset.
                 -> Int        -- ^ Number of elements.
                 -> IO ()
copySEXPElements src srcOff dst dstOff n
  | isPointerElement (fromSing (sing :: SSEXPTYPE ty)) =
      forM_ [0 .. n - 1] $ \i -> do
        x <- readSEXPElement src (srcOff + i) :: IO a
        writeSEXPElement dst (dstOff + i) x
  | otherwise =
      copyArray (elementPtr dst `advancePtr` dstOff)
                (elementPtr src `advancePtr` srcOff)
                n
  where
    elementPtr :: SEXP u ty -> Ptr a
    elementPtr = castPtr . R.unsafeSEXPToVectorPtr

-- | Move elements between two R vectors, handling overlap.
moveSEXPElements :: forall s t ty a. (Storable a, IsVector ty)
                 => SEXP s ty  -- ^ Source vector.
                 -> Int        -- ^ Source offset.
                 -> SEXP t ty  -- ^ Target vector.
                 -> Int        -- ^ Target offset.
                 -> Int        -- ^ Number of elements.
                 -> IO ()
moveSEXPElements src srcOff dst dstOff n
  | isPointerElement (fromSing (sing :: SSEXPTYPE ty)) =
      forM_ order $ \i -> do
        x <- readSEXPElement src (srcOff + i) :: IO a
        writeSEXPElement dst (dstOff + i) x
  | otherwise =
      moveArray (elementPtr dst `advancePtr` dstOff)
                (elementPtr src `advancePtr` srcOff)
                n
  where
    elementPtr :: SEXP u ty -> Ptr a
    elementPtr = castPtr . R.unsafeSEXPToVectorPtr
    order
      | R.unsexp src == R.unsexp dst
      , dstOff > srcOff
      , dstOff < srcOff + n = reverse [0 .. n - 1]
      | otherwise = [0 .. n - 1]

proxyW :: Monad m => m (W t ty s a) -> proxy t -> m (MVector s ty a)
proxyW m _ = fmap unW m

withW :: proxy t -> MVector s ty a -> W t ty s a
withW _ v = W v

release :: (s' <= s) => MVector s ty a -> MVector s' ty a
release = unsafeRelease

unsafeRelease :: MVector s ty a -> MVector s' ty a
unsafeRelease (MVector b o l) = MVector (R.unsafeRelease b) o l
