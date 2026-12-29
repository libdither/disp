{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import Data.Bits (shiftR)
import Data.Int (Int64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Printf (printf)

fannkuch :: Int -> (Int64, Int)
fannkuch !n = runST $ do
  perm  <- newArray (0, n - 1) 0 :: ST s (STUArray s Int Int)
  perm1 <- newArray (0, n - 1) 0 :: ST s (STUArray s Int Int)
  cnt   <- newArray (0, n - 1) 0 :: ST s (STUArray s Int Int)

  let initPerm !i
        | i >= n = pure ()
        | otherwise = writeArray perm1 i i >> initPerm (i + 1)
  initPerm 0

  let copyPerm !i
        | i >= n = pure ()
        | otherwise = readArray perm1 i >>= writeArray perm i >> copyPerm (i + 1)

      reversePrefix !k !i !half
        | i >= half = pure ()
        | otherwise = do
            a <- readArray perm i
            b <- readArray perm (k - i)
            writeArray perm i b
            writeArray perm (k - i) a
            reversePrefix k (i + 1) half

      countFlips !flips = do
        k <- readArray perm 0
        if k == 0
          then pure flips
          else do
            reversePrefix k 0 ((k + 1) `shiftR` 1)
            countFlips (flips + 1)

      shiftLeft !r !i
        | i >= r = pure ()
        | otherwise = readArray perm1 (i + 1) >>= writeArray perm1 i >> shiftLeft r (i + 1)

      advance !r
        | r == n = pure (-1)
        | otherwise = do
            p0 <- readArray perm1 0
            shiftLeft r 0
            writeArray perm1 r p0
            c <- readArray cnt r
            let !c' = c - 1
            writeArray cnt r c'
            if c' > 0
              then pure r
              else advance (r + 1)

      fillCount !r
        | r == 1 = pure 1
        | otherwise = writeArray cnt (r - 1) r >> fillCount (r - 1)

      loop !r0 !maxFlips !checksum !sign = do
        !r <- fillCount r0
        copyPerm 0
        !flips <- countFlips 0
        let !maxFlips' = max maxFlips flips
            !checksum' = checksum + fromIntegral (sign * flips)
            !sign' = -sign
        !rNext <- advance r
        if rNext < 0
          then pure (checksum', maxFlips')
          else loop rNext maxFlips' checksum' sign'

  loop n 0 0 1

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> read s :: Int
        []    -> 7
  if n < 1
    then exitFailure
    else do
      let (!checksum, !maxFlips) = fannkuch n
      printf "%d\nPfannkuchen(%d) = %d\n" checksum n maxFlips
