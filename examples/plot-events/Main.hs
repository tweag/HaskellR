{-# LANGUAGE QuasiQuotes #-}

-- | Demonstrate an R event loop running on the main thread while a worker
-- thread uses 'exec' to submit R actions.
--
-- Build:
--   cabal exec -- ghc -threaded -package inline-r examples/plot-events/Main.hs -o /tmp/plot-events
--
-- Run with an X display available:
--   DISPLAY=:0 /tmp/plot-events
--
-- Resize or close the plot window while the program is waiting. Press Enter on
-- stdin to stop the loop and exit.
module Main (main) where

import Control.Monad (void)
import H.Prelude
import System.IO (hFlush, stdout)

main :: IO ()
main = withEmbeddedR defaultConfig $ do
  withEventLoopBusy $ \exec -> do
    -- R embedded non-interactively defaults to a non-screen device. Open the
    -- X11 device explicitly so that there is an interactive plot window.
    _ <- exec (void [r| grDevices::X11(); plot(cars) |])

    putStrLn "Plot window opened."
    putStrLn "Interact with the window (resize/close), then press Enter here."
    hFlush stdout

    _ <- getLine
    putStrLn "Stopping event loop."
