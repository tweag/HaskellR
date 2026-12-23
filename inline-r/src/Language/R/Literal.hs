-- |
-- Copyright: 2013 (C) Amgen, Inc
--
-- Conversion between Haskell values and R @SEXP@ values.
--
-- Function-valued 'Literal' instances allow Haskell functions to be spliced
-- into R code. The function must be lifted to the 'R' monad and its arguments
-- and result must themselves have 'Literal' instances; the callback is invoked
-- by R on the R thread. Haskell exceptions raised by the callback are turned
-- into R errors, and the callback checks the number of arguments supplied by R.
--
-- See
-- <https://github.com/tweag/HaskellR/blob/master/inline-r/tests/test-qq.hs test-qq.hs>
-- for examples of calling Haskell functions from R, and
-- <https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/FunPtr.hs Test/FunPtr.hs>
-- for callback arity and error-handling tests.
--
-- @since 1.1.0
{-# Language ConstraintKinds #-}
{-# Language DefaultSignatures #-}
{-# Language DataKinds #-}
{-# Language FlexibleContexts #-}
{-# Language FlexibleInstances #-}
{-# Language FunctionalDependencies #-}
{-# Language GADTs #-}
{-# Language LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# Language TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# Language ViewPatterns #-}

-- required to not warn about IsVector usage.
{-# OPTIONS_GHC -fno-warn-redundant-constraints #-}
module Language.R.Literal
  ( -- * Literals conversion
    Literal(..)
  , toPairList
  , fromPairList
    -- * Derived helpers
  , fromSomeSEXP
  , mkSEXP
  , dynSEXP
  , mkSEXPVector
  , mkSEXPVectorIO
  , mkProtectedSEXPVector
  , mkProtectedSEXPVectorIO
    -- * Internal
  , funToSEXP
  ) where

import           Control.Memory.Region
import           Control.Monad.R.Class
import qualified Data.Vector.SEXP as SVector
import Data.Vector.SEXP.Base (VectorElement)
import qualified Data.Vector.SEXP.Mutable as SMVector
import qualified Data.Vector.SEXP.Mutable.Internal as SMInternal
import qualified Foreign.R as R
import qualified Foreign.R.Internal as R (somesexp, callRFallible)
import           Foreign.R.Type ( IsVector, SSEXPTYPE )
import           Foreign.R ( SEXP, SomeSEXP(..) )
import           Foreign.R.Error ( RError(..) )
import           Internal.Error
import           {-# SOURCE #-} Language.R.Internal (r1)
import           Language.R.Globals (nilValue)
import           Language.R.HExp
import           Language.R.Instance
import           Language.R.Internal.FunWrappers
import           Language.R.Internal.FunWrappers.TH

import Data.Proxy ( Proxy(..) )
import Data.Singletons ( Sing, SingI, fromSing, sing )

import Control.DeepSeq ( NFData )
import Control.Exception ( throwIO )
import Control.Monad ( zipWithM_, (<=<) )
import Data.Int (Int32)
import qualified Data.ByteString.Unsafe as B
import Data.Complex (Complex)
import Data.Text (Text)
import qualified Data.Text as Txt
import qualified Data.Text.Encoding as T
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Foreign          ( FunPtr, Ptr )
import Foreign.C.String ( withCString )
import Foreign.C.Types ( CInt )
import Foreign.Storable ( Storable )
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding.UTF8
import System.IO.Unsafe ( unsafePerformIO )

-- | Values that can be converted to 'SEXP'.
--
-- Instances are provided for atomic R types, vectors, common Haskell types,
-- and for Haskell functions of type @a -> ... -> R s b@, which are represented
-- in R as callback objects ('R.ExtPtr'). A spliced function may be called from
-- R with arguments converted through their 'Literal' instances; its result is
-- converted back to an R value. The callback must run on the R thread.
class SingI ty => Literal a ty | a -> ty where
    -- | Internal function for converting a literal to a 'SEXP' value. You
    -- probably want to be using 'mkSEXP' instead.
    mkSEXPIO :: a -> IO (SEXP V ty)
    fromSEXP :: SEXP s ty -> a

    -- | Dynamically decode a value, checking its storage type.
    fromSomeSEXPLiteral :: SomeSEXP s -> a
    fromSomeSEXPLiteral = fromSEXP . R.cast (sing :: Sing ty)

    default mkSEXPIO :: (IsVector ty, Literal [a] ty) => a -> IO (SEXP V ty)
    mkSEXPIO x = mkSEXPIO [x]

    default fromSEXP :: (IsVector ty, Literal [a] ty) => SEXP s ty -> a
    fromSEXP (fromSEXP -> [x]) = x
    fromSEXP _ = failure "fromSEXP" "Not a singleton vector."

-- |  Create a SEXP value and protect it in current region
mkSEXP :: (Literal a b, MonadR m) => a -> m (SEXP (Region m) b)
mkSEXP x = acquire =<< io (mkSEXPIO x)

-- | Like 'fromSEXP', but with no static type satefy. Performs a dynamic
-- (i.e. at runtime) check instead.
fromSomeSEXP :: forall s a form. (Literal a form) => R.SomeSEXP s -> a
fromSomeSEXP = fromSomeSEXPLiteral

-- | Like 'fromSomeSEXP', but behaves like the @as.*@ family of functions
-- in R, by performing a best effort conversion to the target form (e.g. rounds
-- reals to integers, etc) for atomic types.
dynSEXP :: forall a s ty. (Literal a ty) => SomeSEXP s -> a
dynSEXP (SomeSEXP sx) =
    fromSomeSEXP $ unsafePerformIO $ case fromSing (sing :: SSEXPTYPE ty) of
      R.Char -> r1 "as.character" sx
      R.Int -> r1 "as.integer" sx
      R.Real -> r1 "as.double" sx
      R.Complex -> r1 "as.complex" sx
      R.Logical -> r1 "as.logical" sx
      R.Raw -> r1 "as.raw" sx
      _ -> return $ SomeSEXP $ R.release sx

{-# NOINLINE mkSEXPVector #-}
mkSEXPVector :: (Storable (SVector.ElemRep s a), IsVector a,
                 VectorElement a (SVector.ElemRep s a))
             => SSEXPTYPE a
             -> [IO (SVector.ElemRep s a)]
             -> SEXP s a
mkSEXPVector ty allocators = unsafePerformIO $ mkSEXPVectorIO ty allocators

mkSEXPVectorIO :: (Storable (SVector.ElemRep s a), IsVector a,
                   VectorElement a (SVector.ElemRep s a))
               => SSEXPTYPE a
               -> [IO (SVector.ElemRep s a)]
               -> IO (SEXP s a)
mkSEXPVectorIO ty allocators =
    R.withProtected (R.allocVector ty $ length allocators) $ \vec -> do
      zipWithM_ (\i alloc -> alloc >>= SMInternal.writeSEXPElement vec i)
                [0..] allocators
      return vec

{-# NOINLINE mkProtectedSEXPVector #-}
mkProtectedSEXPVector :: (IsVector b, VectorElement b (SEXP s a))
                      => SSEXPTYPE b
                      -> [SEXP s a]
                      -> SEXP s b
mkProtectedSEXPVector ty xs = unsafePerformIO $ mkProtectedSEXPVectorIO ty xs

mkProtectedSEXPVectorIO :: (IsVector b, VectorElement b (SEXP s a))
                        => SSEXPTYPE b
                        -> [SEXP s a]
                        -> IO (SEXP s b)
mkProtectedSEXPVectorIO ty xs =
    R.withProtectedEach (return . R.release) xs $
      R.withProtected (R.allocVector ty $ length xs) $ \vec -> do
        zipWithM_ (\i x -> SMInternal.writeSEXPElement vec i x) [0..] xs
        return vec

instance Literal [R.Logical] 'R.Logical where
    mkSEXPIO = mkSEXPVectorIO sing . map return
    fromSEXP (hexp -> Logical v) = SVector.toList v

instance Literal [Int32] 'R.Int where
    mkSEXPIO = mkSEXPVectorIO sing . map return
    fromSEXP (hexp -> Int v) = SVector.toList v

instance Literal [Double] 'R.Real where
    mkSEXPIO = mkSEXPVectorIO sing . map return
    fromSEXP (hexp -> Real v) = SVector.toList v

instance Literal [Complex Double] 'R.Complex where
    mkSEXPIO = mkSEXPVectorIO sing . map return
    fromSEXP (hexp -> Complex v) = SVector.toList v

instance Literal [String] 'R.String where
    mkSEXPIO =
        mkSEXPVectorIO sing .
        map (\str -> GHC.withCString utf8 str (R.mkCharCE R.CE_UTF8))
    fromSEXP (hexp -> String v) =
        map (\(hexp -> Char xs) -> SVector.toString xs) (SVector.toList v)

instance Literal Text 'R.String where
    mkSEXPIO s
      | Txt.any (== '\0') s =
          throwIO $ RError "mkSEXPIO: Text values cannot contain NUL characters."
      | otherwise =
          mkSEXPVectorIO sing
            [ B.unsafeUseAsCStringLen (T.encodeUtf8 s) $
                uncurry (R.mkCharLenCE R.CE_UTF8) ]
    fromSEXP (hexp -> String v) =
      case SVector.toList v of 
        [hexp -> Char x] -> SVector.unsafeWithByteString x $ \p -> do
           pure $ T.decodeUtf8 p
        _ -> failure "fromSEXP" "Not a singleton vector"

-- | Create a pairlist from an association list. Result is either a pairlist or
-- @nilValue@ if the input is the null list. These are two distinct forms. Hence
-- why the type of this function is not more precise.
toPairList :: MonadR m => [(String, SomeSEXP (Region m))] -> m (SomeSEXP (Region m))
toPairList [] = return $ SomeSEXP (R.release nilValue)
toPairList ((k, SomeSEXP v):kvs) = do
    -- No need to protect the tag because it's in the symbol table, so won't be
    -- garbage collected.
    tag <- io $ withCString k R.install
    toPairList kvs >>= \case
      SomeSEXP cdr -> acquireSome <=< io $ do
        l <- R.cons v cdr
        R.setTag l (R.unsafeRelease tag)
        return (SomeSEXP l)

-- | Create an association list from a pairlist. R Pairlists are nil-terminated
-- chains of nested cons cells, as in LISP.
fromPairList :: SomeSEXP s -> [(String, SomeSEXP s)]
fromPairList (SomeSEXP (hexp -> Nil)) = []
fromPairList (SomeSEXP (hexp -> List car cdr (hexp -> Symbol (hexp -> Char name) _ _))) =
    (SVector.toString name, SomeSEXP car) : fromPairList (SomeSEXP cdr)
fromPairList (SomeSEXP (hexp -> List _ _ _)) =
    failure "fromPairList" "Association listed expected but tag not set."
fromPairList _ =
    failure "fromPairList" "Pairlist expected where some other expression appeared."

-- Use the default definitions included in the class declaration.
instance Literal R.Logical 'R.Logical
instance Literal Int32 'R.Int
instance Literal Double 'R.Real

-- | 'UTCTime' is represented in R as a scalar @POSIXct@ object, i.e. the
-- number of seconds since the Unix epoch (with the timezone set to UTC).
-- Decoding requires the value to inherit from @POSIXct@; other time classes
-- (e.g. @Date@, which counts days) and unclassed numbers are rejected.
-- 'fromSomeSEXP' accepts both integer and double storage.
instance Literal UTCTime 'R.Real where
    mkSEXPIO t =
        R.withProtected
          (mkSEXPVectorIO (sing :: R.SSEXPTYPE 'R.Real)
             [return (realToFrac (utcTimeToPOSIXSeconds t) :: Double)])
          $ \vec ->
            R.withProtected (mkSEXPIO (["POSIXct", "POSIXt"] :: [String])) $ \cls ->
              R.withProtected (mkSEXPIO (["UTC"] :: [String])) $ \tz -> do
                classSym <- withCString "class" R.install
                tzoneSym <- withCString "tzone" R.install
                R.setAttribute vec classSym cls
                R.setAttribute vec tzoneSym tz
                return vec
    fromSEXP s@(hexp -> Real v)
      | not (inheritsPOSIXct s) =
          failure "fromSEXP" "Expected a POSIXct object for UTCTime."
      | otherwise =
          case SVector.toList v of
            [x]
              | isNaN x || isInfinite x ->
                  failure "fromSEXP" "Expected finite POSIX seconds for UTCTime."
              | otherwise -> posixSecondsToUTCTime (realToFrac x)
            _ -> failure "fromSEXP" "Not a singleton vector."
    fromSomeSEXPLiteral sx@(SomeSEXP s)
      | not (inheritsPOSIXct s) =
          failure "fromSEXP" "Expected a POSIXct object for UTCTime."
      | R.typeOf s == R.Int =
          case fromSEXP (R.cast (sing :: Sing 'R.Int) sx) :: [Int32] of
            [x]
              | x == minBound ->
                  failure "fromSEXP" "Expected finite POSIX seconds for UTCTime."
              | otherwise -> posixSecondsToUTCTime (fromIntegral x)
            _ -> failure "fromSEXP" "Not a singleton vector."
      | otherwise = fromSEXP (R.cast (sing :: Sing 'R.Real) sx)

-- | Whether the @class@ attribute of the value contains @POSIXct@.
inheritsPOSIXct :: SEXP s a -> Bool
inheritsPOSIXct s = unsafePerformIO $ do
    classSym <- withCString "class" R.install
    let cls = R.getAttribute s classSym
    return $ case R.typeOf cls of
      R.String ->
        "POSIXct" `elem` (fromSEXP (R.cast (sing :: Sing 'R.String) (SomeSEXP cls)) :: [String])
      _ -> False

instance Literal (Complex Double) 'R.Complex

instance Literal String 'R.String where
    mkSEXPIO x = mkSEXPIO [x]
    fromSEXP x@(hexp -> String {})
      | [h] <- fromSEXP x = h
      | otherwise = failure "fromSEXP" "Not a singleton vector."

instance SVector.SVECTOR ty a => Literal (SVector.Vector ty a) ty where
    mkSEXPIO = return . SVector.toSEXP
    fromSEXP = SVector.fromSEXP . R.cast (sing :: SSEXPTYPE ty)
             . SomeSEXP

instance SVector.VECTOR V ty a => Literal (SMVector.MVector V ty a) ty where
    mkSEXPIO = unsafeRunRegion . SMVector.toSEXP
    fromSEXP = SMVector.fromSEXP . R.cast (sing :: SSEXPTYPE ty)
             . SomeSEXP . R.release

instance SingI a => Literal (SEXP s a) a where
    mkSEXPIO = fmap R.unsafeRelease . return
    fromSEXP = R.cast (sing :: SSEXPTYPE a) . SomeSEXP . R.unsafeRelease

instance Literal (SomeSEXP s) 'R.Any where
    -- The ANYSXP type in R plays the same role as SomeSEXP in H. It is a dummy
    -- type tag, that is never seen in any object. It serves only as a stand-in
    -- when the real type is not known.
    mkSEXPIO (SomeSEXP s) = return . R.unsafeRelease $ R.unsafeCoerce s
    fromSEXP = SomeSEXP . R.unsafeRelease

instance (NFData a, Literal a b) => Literal (R s a) 'R.ExtPtr where
    mkSEXPIO = funToSEXP wrap0
    fromSEXP = unimplemented "Literal (R s a) fromSEXP"

instance (NFData b, Literal a a0, Literal b b0) => Literal (a -> R s b) 'R.ExtPtr where
    mkSEXPIO = funToSEXP wrap1
    fromSEXP = unimplemented "Literal (a -> R s b) fromSEXP"

instance (NFData c, Literal a a0, Literal b b0, Literal c c0)
         => Literal (a -> b -> R s c) 'R.ExtPtr where
    mkSEXPIO   = funToSEXP wrap2
    fromSEXP = unimplemented "Literal (a -> b -> IO c) fromSEXP"

-- | A class for functions that can be converted to functions on SEXPs.
--
-- This is the implementation behind the 'R.ExtPtr' function instances of
-- 'Literal'. Function arguments are decoded from the R values passed by the
-- callback trampoline, and the final result is encoded as an R value.
class (SafeWrapper b, WrapperArity b) => HFunWrap a b | a -> b where
    hFunWrap :: a -> b

instance (NFData a, Literal a la) => HFunWrap (R s a) (IO R.SEXP0) where
    hFunWrap a = fmap R.unsexp $ (mkSEXPIO $!) =<< unsafeRunRegion a

instance (Literal a la, HFunWrap b wb)
         => HFunWrap (a -> b) (R.SEXP0 -> wb) where
    hFunWrap f a = hFunWrap $ f $! fromSEXP (R.cast sing (R.somesexp a) :: SEXP s la)

-- | List-based application for the generic, unbounded-arity callback path.
-- The R wrapper passes all arguments as one R list; the function's type
-- determines how many elements are consumed and the base case rejects any
-- left-over arguments.
--
-- Functions with up to twelve arguments use direct per-arity wrappers; higher
-- arities use this list-based trampoline.
class HFunList a where
    hFunList :: a -> [R.SEXP0] -> IO R.SEXP0

instance (NFData a, Literal a la) => HFunList (R s a) where
    hFunList a [] = fmap R.unsexp $ (mkSEXPIO $!) =<< unsafeRunRegion a
    hFunList _ _ = throwIO $ RError "Wrong number of arguments to Haskell function."

instance (Literal a la, HFunList b) => HFunList (a -> b) where
    hFunList f (x:xs) =
      hFunList (f $! fromSEXP (R.cast sing (R.somesexp x) :: SEXP s la)) xs
    hFunList _ [] = throwIO $ RError "Wrong number of arguments to Haskell function."

readArgumentList :: R.SEXP0 -> IO [R.SEXP0]
readArgumentList args0 = do
    let vec = R.sexp args0 :: SEXP V 'R.Vector
    n <- R.length vec
    mapM (\i -> do
        SomeSEXP x <- R.readVector vec i
        return (R.unsexp x)) ([0 .. fromIntegral n - 1] :: [Int])

foreign import ccall "missing_r.h inline_r_funPtrToSEXP" funPtrToSEXP
    :: FunPtr a -> Int -> Ptr CInt -> IO (SEXP s 'R.ExtPtr)

foreign import ccall "missing_r.h inline_r_funPtrToSEXPList" funPtrToSEXPList
    :: FunPtr a -> Ptr CInt -> IO (SEXP s 'R.ExtPtr)

-- | Wrap a Haskell function as an R callback object.
--
-- The first argument supplies the C wrapper function pointer for the callback's
-- arity. This is used by the function-valued 'Literal' instances; users should
-- normally splice a function into a quasiquote rather than call this directly.
funToSEXP :: forall a b s. HFunWrap a b
          => (b -> IO (FunPtr b))
          -> a
          -> IO (SEXP s 'R.ExtPtr)
funToSEXP w x = do
    fp <- w (safeWrapper (hFunWrap x))
    R.callRFallible "funPtrToSEXP" $ \failed ->
      funPtrToSEXP fp (wrapperArity (Proxy :: Proxy b)) failed

-- | Generic fallback for function arities above the generated fast path.
funToSEXPList :: forall a s. HFunList a => a -> IO (SEXP s 'R.ExtPtr)
funToSEXPList f = do
    fp <- wrap1 (safeWrapper (applyList f))
    R.callRFallible "funPtrToSEXPList" $ \failed -> funPtrToSEXPList fp failed
  where
    applyList :: a -> R.SEXP0 -> IO R.SEXP0
    applyList fn args0 = do
      args <- readArgumentList args0
      hFunList fn args

-- | Fallback Literal instance for function types beyond the generated arities.
instance {-# OVERLAPPABLE #-} HFunList (a -> b)
         => Literal (a -> b) 'R.ExtPtr where
    mkSEXPIO = funToSEXPList
    fromSEXP = unimplemented "Literal function fromSEXP"

$(thWrapperLiterals 3 12)
