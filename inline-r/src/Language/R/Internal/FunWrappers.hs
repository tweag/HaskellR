-- |
-- Copyright: 2013 (C) Amgen, Inc
--
-- Helpers for passing function pointers between Haskell and R.
--
-- Haskell functions spliced into R are called through C callback trampolines.
-- 'safeWrapper' catches Haskell exceptions at the Haskell/C boundary and records
-- them for the trampoline, which raises the error after the Haskell callback
-- returns. 'wrapperArity' determines the number of R arguments the callback
-- expects.
--
-- See
-- <https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/FunPtr.hs Test.FunPtr.hs>
-- for callback arity and exception tests, and
-- <https://github.com/tweag/HaskellR/blob/master/inline-r/tests/test-qq.hs test-qq.hs>
-- for examples of calling Haskell functions from R.

{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

module Language.R.Internal.FunWrappers where

import Control.Exception (SomeException, catch, evaluate)
import Data.Proxy (Proxy(..))
import Foreign ( FunPtr )
import Foreign.C.String (CString, withCString)
import Foreign.R (SEXP0(..))
import Language.R.Internal.FunWrappers.TH

-- | Convert an exception from a Haskell callback into an error state that the
-- surrounding C trampoline turns into an R error.
foreign import ccall "missing_r.h inline_r_set_callback_error"
  setCallbackError :: CString -> IO SEXP0

handleCallbackException :: SomeException -> IO SEXP0
handleCallbackException e = withCString (show e) setCallbackError

-- | Wrap a callback so exceptions raised anywhere in its application are
-- caught at the Haskell/C boundary. The handler sets an error flag in C and
-- returns a harmless SEXP; the C trampoline then raises the R error after the
-- Haskell callback has returned. This prevents exceptions from escaping through
-- R's C stack and longjmping through Haskell frames.
class SafeWrapper a where
  safeWrapper :: a -> a

instance SafeWrapper (IO SEXP0) where
  safeWrapper action = catch (action >>= evaluate) handleCallbackException

instance SafeWrapper b => SafeWrapper (SEXP0 -> b) where
  safeWrapper f x = safeWrapper (f x)

-- | Number of R arguments accepted by a wrapped Haskell callback.
--
-- The callback wrapper uses this to generate the correct R function signature,
-- so R rejects calls with a wrong number of arguments before invoking Haskell.
class WrapperArity a where
  wrapperArity :: proxy a -> Int

instance WrapperArity (IO SEXP0) where
  wrapperArity _ = 0

instance WrapperArity b => WrapperArity (SEXP0 -> b) where
  wrapperArity _ = 1 + wrapperArity (Proxy :: Proxy b)

foreign import ccall "wrapper" wrap0 :: IO SEXP0 -> IO (FunPtr (IO SEXP0))

foreign import ccall "wrapper" wrap1
    :: (SEXP0 -> IO SEXP0) -> IO (FunPtr (SEXP0 -> IO SEXP0))

foreign import ccall "wrapper" wrap2
    :: (SEXP0 -> SEXP0 -> IO SEXP0)
    -> IO (FunPtr (SEXP0 -> SEXP0 -> IO SEXP0))

foreign import ccall "wrapper" wrap3
    :: (SEXP0 -> SEXP0 -> SEXP0 -> IO SEXP0)
    -> IO (FunPtr (SEXP0 -> SEXP0 -> SEXP0 -> IO SEXP0))

$(thWrappers 4 12)
