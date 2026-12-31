{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.Word (Word32, Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Printf (printf)

cap, keySpace :: Int
cap = 256
keySpace = 512

fnvOffset, fnvPrime, lcgA, lcgC :: Word64
fnvOffset = 0xCBF29CE484222325
fnvPrime  = 1099511628211
lcgA      = 6364136223846793005
lcgC      = 1442695040888963407

runLru :: Word64 -> (Word64, Word64, Word64, Int, Word64)
runLru !n = runST $ do
  keys  <- newArray (0, cap - 1) 0 :: ST s (STUArray s Int Word32)
  vals  <- newArray (0, cap - 1) 0 :: ST s (STUArray s Int Word32)
  prevs <- newArray (0, cap - 1) (-1) :: ST s (STUArray s Int Int)
  nexts <- newArray (0, cap - 1) (-1) :: ST s (STUArray s Int Int)
  slots <- newArray (0, keySpace - 1) (-1) :: ST s (STUArray s Int Int)

  let pushHead !idx !hd !tl = do
        writeArray prevs idx (-1)
        writeArray nexts idx hd
        !tl' <- if hd /= (-1)
                  then writeArray prevs hd idx >> pure tl
                  else pure idx
        pure (idx, tl')

      moveToHead !idx !hd !tl
        | idx == hd = pure (hd, tl)
        | otherwise = do
            !p <- readArray prevs idx
            !nx <- readArray nexts idx
            if p /= (-1) then writeArray nexts p nx else pure ()
            !tl' <- if nx /= (-1)
                      then writeArray prevs nx p >> pure tl
                      else pure p
            pushHead idx hd tl'

      loop !step !st !chk !hits !misses !evicts !hd !tl !sz
        | step >= n = do
            !finalChk <- walk hd chk
            pure (hits, misses, evicts, sz, finalChk)
        | otherwise = do
            let !st' = st * lcgA + lcgC
                !op = (st' `shiftR` 32) `rem` 10
                !key = fromIntegral ((st' `shiftR` 16) .&. 511) :: Int
            if op < 6
              then do
                !idx <- readArray slots key
                if idx /= (-1)
                  then do
                    (!hd', !tl') <- moveToHead idx hd tl
                    !v <- readArray vals idx
                    let !chk' = (chk `xor` fromIntegral v) * fnvPrime
                    loop (step + 1) st' chk' (hits + 1) misses evicts hd' tl' sz
                  else do
                    let !chk' = (chk `xor` fromIntegral (key + 1)) * fnvPrime
                    loop (step + 1) st' chk' hits (misses + 1) evicts hd tl sz
              else do
                let !val = fromIntegral (((st' `shiftR` 8) `xor` step) .&. 0xFFFFFFFF) :: Word32
                !idx <- readArray slots key
                if idx /= (-1)
                  then do
                    writeArray vals idx val
                    (!hd', !tl') <- moveToHead idx hd tl
                    loop (step + 1) st' chk hits misses evicts hd' tl' sz
                  else do
                    (!slot, !hd1, !tl1, !sz1, !ev1) <-
                      if sz < cap
                        then pure (sz, hd, tl, sz + 1, evicts)
                        else do
                          !oldKey <- readArray keys tl
                          writeArray slots (fromIntegral oldKey) (-1)
                          !p <- readArray prevs tl
                          !hdTmp <- if p /= (-1)
                                      then writeArray nexts p (-1) >> pure hd
                                      else pure (-1)
                          pure (tl, hdTmp, p, sz, evicts + 1)
                    writeArray keys slot (fromIntegral key)
                    writeArray vals slot val
                    (!hd2, !tl2) <- pushHead slot hd1 tl1
                    writeArray slots key slot
                    loop (step + 1) st' chk hits misses ev1 hd2 tl2 sz1

      walk !cur !chk
        | cur == (-1) = pure chk
        | otherwise = do
            !k <- readArray keys cur
            !v <- readArray vals cur
            !nx <- readArray nexts cur
            let !mixed = (fromIntegral k `shiftL` 32) .|. fromIntegral v :: Word64
                !chk' = (chk `xor` mixed) * fnvPrime
            walk nx chk'

  loop 0 0x123456789ABCDEF0 fnvOffset 0 0 0 (-1) (-1) 0

main :: IO ()
main = do
  args <- getArgs
  let !nArg = case args of
        (s:_) -> read s :: Integer
        []    -> 2000
  if nArg < 0
    then exitFailure
    else do
      let (!hits, !misses, !evicts, !sz, !chk) = runLru (fromIntegral nArg)
      printf "%u %u %u %d %016x\n" hits misses evicts sz chk
