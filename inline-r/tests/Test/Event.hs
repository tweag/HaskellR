-- | Tests for "Language.R.Event".

{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
module Test.Event where

#ifndef mingw32_HOST_OS
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Exception (bracket, try)
import Control.Monad (forM_, void)
import Data.Int (Int32)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Foreign (FunPtr, Ptr, freeHaskellFunPtr, nullPtr, peek, poke)
import qualified Foreign.R.EventLoop as R
import qualified GHC.Event as Event
import H.Prelude
import Language.R.Event
import System.IO (hClose, hPutStrLn)
import System.IO.Temp (withSystemTempFile)
import System.Posix.IO
  ( OpenMode(..)
  , OpenFileFlags(..)
  , closeFd
  , createPipe
  , defaultFileFlags
  , fdWrite
  , openFd
  )
import System.Posix.Types (Fd)
import System.Timeout (timeout)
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
          ih <- R.addInputHandler hd fd f 0
          runRegion $ refresh
          (@?= True) =<< readIORef ref
          (@?= True) =<< R.removeInputHandler inputHandlersPtr ih
          freeHaskellFunPtr f
    , testCase "file events (poll)" $ do
        (rfd, wfd) <- createPipe
        mv <- newEmptyMVar
        f <- wrap $ \_ -> void $ tryPutMVar mv ()
        hd <- peek inputHandlersPtr
        ih <- R.addInputHandler hd rfd f 0
        fdWrite wfd "x" >>= \_ -> return ()
        Just evtmgr <- Event.getSystemEventManager
        runRegion $ do
          (fdKeys, mbTimeout) <- registerREvents evtmgr
          io $ do
            Just () <- timeout 1000000 $ takeMVar mv
            mapM_ (Event.unregisterFd evtmgr) fdKeys
            forM_ mbTimeout $ \tkey -> do
              tmgr <- Event.getSystemTimerManager
              Event.unregisterTimeout tmgr tkey
        (@?= True) =<< R.removeInputHandler inputHandlersPtr ih
        freeHaskellFunPtr f
        closeFd rfd
        closeFd wfd
    , testCase "withEventLoopBusy runs R actions" $ do
        result <- withEventLoopBusy $ \exec -> do
          a <- exec (fmap fromSomeSEXP [r| as.integer(1 + 1) |])
          b <- exec (fmap fromSomeSEXP [r| as.integer(2 * 3) |])
          return (a + b :: Int32)
        result @?= (8 :: Int32)
    , testCase "withEventLoopBusy propagates R errors" $ do
        result <- try
          (withEventLoopBusy $ \exec -> do
             _ <- exec (void [r| stop("boom") |])
             return (0 :: Int32))
          :: IO (Either RError Int32)
        case result of
          Left err -> assertBool "expected the R error message" ("boom" `isInfixOf` show err)
          Right _ -> assertFailure "Expected RError from R action"
    , testCase "withEventLoopBusy pumps R events" $ do
        (rfd, wfd) <- createPipe
        mv <- newEmptyMVar
        f <- wrap $ \_ -> void $ tryPutMVar mv ()
        hd <- peek inputHandlersPtr
        ih <- R.addInputHandler hd rfd f 0
        fdWrite wfd "x" >>= \_ -> return ()
        result <- withEventLoopBusy $ \exec -> do
          Just () <- timeout 1000000 $ takeMVar mv
          x <- exec (fmap fromSomeSEXP [r| as.integer(1 + 1) |])
          return (x :: Int32)
        result @?= (2 :: Int32)
        (@?= True) =<< R.removeInputHandler inputHandlersPtr ih
        freeHaskellFunPtr f
        closeFd rfd
        closeFd wfd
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
