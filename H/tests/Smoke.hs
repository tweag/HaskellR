-- |
-- Smoke test for the H executable. It is meant to be loaded by H (i.e. GHCi
-- configured with H.ghci, which initializes the embedded R instance) and run
-- as follows:
--
-- > H -- H/tests/Smoke.hs -e main
--
-- The R instance is expected to be already initialized by H.ghci, so this
-- test fails unless H set up the GHCi session properly.

{-# LANGUAGE QuasiQuotes #-}
module Main where

import H.Prelude.Interactive

main :: IO ()
main = do
    x <- fromSomeSEXP <$> [r| 1 + 1 |]
    if x == (2 :: Double)
      then putStrLn "H smoke test: OK"
      else fail $ "H smoke test: unexpected result " ++ show x
