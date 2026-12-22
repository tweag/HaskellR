-- | Tests for "Language.R.Event".

{-# LANGUAGE CPP #-}
module Test.Event where

#ifndef mingw32_HOST_OS
import Control.Exception (bracket)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Foreign (FunPtr, Ptr, freeHaskellFunPtr, nullPtr, peek, poke)
import qualified Foreign.R.EventLoop as R
import H.Prelude
import Language.R.Event
import System.IO (hClose, hPutStrLn)
import System.IO.Temp (withSystemTempFile)
import System.Posix.IO
  ( OpenMode(..)
  , OpenFileFlags(..)
  , closeFd
  , defaultFileFlags
  , openFd
  )
import System.Posix.Types (Fd)
#endif
import Test.Tasty
import Test.Tasty.HUnit

#ifndef mingw32_HOST_OS
foreign import ccall "wrapper" wrap
  :: (Ptr () -> IO ())
  -> IO (FunPtr (Ptr () -> IO ()))
#endif

tests :: TestTree
tests = testGroup "events"
#ifdef mingw32_HOST_OS
    []
#else
    [ testCase "addInputHandler increases handler count" $ do
        withReadFd $ \fd -> do
          f <- wrap $ \_ -> return ()
          ref1 <- newIORef (0 :: Int)
          head1 <- peek inputHandlersPtr
          forIH_ head1 $ \_ -> modifyIORef' ref1 (+1)
          hd <- peek inputHandlersPtr
          ih <- R.addInputHandler hd fd f 0
          ref2 <- newIORef 0
          head2 <- peek inputHandlersPtr
          forIH_ head2 $ \_ -> modifyIORef' ref2 (+1)
          n1 <- readIORef ref1
          n2 <- readIORef ref2
          n1 @?= n2 - 1
          (@?= True) =<< R.removeInputHandler inputHandlersPtr ih
          freeHaskellFunPtr f

    , testCase "removeInputHandler decreases handler count" $ do
        withReadFd $ \fd -> do
          f <- wrap $ \_ -> return ()
          hd <- peek inputHandlersPtr
          ih <- R.addInputHandler hd fd f 0
          (@?= True) =<< R.removeInputHandler inputHandlersPtr ih
          freeHaskellFunPtr f

    , testCase "removeInputHandler updates R_InputHandlers when removing head" $ do
        withReadFd $ \fd -> do
          f <- wrap $ \_ -> return ()
          bracket (peek inputHandlersPtr) (poke inputHandlersPtr) $ \_ -> do
            ih <- R.addInputHandler nullPtr fd f 0
            (@?= True) =<< R.removeInputHandler inputHandlersPtr ih
            current <- peek inputHandlersPtr
            current @?= nullPtr
            -- Refresh must not dereference the removed head.
            runRegion $ refresh
          freeHaskellFunPtr f

    , testCase "file events (select)" $ do
        withReadFd $ \fd -> do
          ref <- newIORef False
          f <- wrap $ \_ -> writeIORef ref True
          hd <- peek inputHandlersPtr
          _ <- R.addInputHandler hd fd f 0
          runRegion $ refresh
          (@?= True) =<< readIORef ref
          freeHaskellFunPtr f
-- XXX GHC bug: https://ghc.haskell.org/trac/ghc/ticket/10736
{-
    , testCase "file events (poll)" $ do
        withReadFd $ \fd -> do
          mv <- newEmptyMVar
          f <- wrap $ \_ -> putMVar mv ()
          hd <- peek inputHandlersPtr
          _ <- R.addInputHandler hd fd f 0
          Just evtmgr <- getSystemEventManager
          runRegion $ void $ registerREvents evtmgr
          Just () <- timeout 1000000 $ takeMVar mv
          freeHaskellFunPtr f
-}
    ]
  where
    withReadFd :: (Fd -> IO ()) -> IO ()
    withReadFd action =
      withSystemTempFile "inline-r-" $ \path h -> do
        hPutStrLn h "hello"
        hClose h
#if MIN_VERSION_unix(2,8,0)
        fd <- openFd path ReadOnly defaultFileFlags{ nonBlock = True }
#else
        fd <- openFd path ReadOnly Nothing defaultFileFlags{ nonBlock = True }
#endif
        action fd
        closeFd fd
#endif
