{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import Data.Int (Int64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Printf (printf)

{-# INLINE evalA #-}
evalA :: Int -> Int -> Double
evalA !i !j =
  let !s = fromIntegral i + fromIntegral j :: Int64
      !denom = (s * (s + 1)) `quot` 2 + fromIntegral i + 1
  in 1.0 / fromIntegral denom

spectralNorm :: Int -> Double
spectralNorm !n = runST $ do
  u   <- newArray (0, n - 1) 1.0 :: ST s (STUArray s Int Double)
  v   <- newArray (0, n - 1) 0.0 :: ST s (STUArray s Int Double)
  tmp <- newArray (0, n - 1) 0.0 :: ST s (STUArray s Int Double)

  let mulAv src dst = goI 0
        where
          goI !i
            | i == n = pure ()
            | otherwise = do
                !s <- goJ i 0 0.0
                writeArray dst i s
                goI (i + 1)
          goJ !i !j !acc
            | j == n = pure acc
            | otherwise = do
                uj <- readArray src j
                goJ i (j + 1) (acc + evalA i j * uj)

      mulAtv src dst = goI 0
        where
          goI !i
            | i == n = pure ()
            | otherwise = do
                !s <- goJ i 0 0.0
                writeArray dst i s
                goI (i + 1)
          goJ !i !j !acc
            | j == n = pure acc
            | otherwise = do
                uj <- readArray src j
                goJ i (j + 1) (acc + evalA j i * uj)

      mulAtAv src dst = mulAv src tmp >> mulAtv tmp dst

      iters 0 = pure ()
      iters !k = do
        mulAtAv u v
        mulAtAv v u
        iters (k - 1)

      dotLoop !i !vBv !vv
        | i == n = pure (sqrt (vBv / vv))
        | otherwise = do
            ui <- readArray u i
            vi <- readArray v i
            dotLoop (i + 1) (vBv + ui * vi) (vv + vi * vi)

  iters (10 :: Int)
  dotLoop 0 0.0 0.0

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> read s :: Int
        []    -> 100
  if n < 1
    then exitFailure
    else printf "%.9f\n" (spectralNorm n)
