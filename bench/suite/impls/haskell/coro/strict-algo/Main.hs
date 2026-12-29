{-# LANGUAGE BangPatterns #-}
module Main where

import qualified Data.ByteString.Builder as BB
import System.Environment (getArgs)
import System.IO (BufferMode (BlockBuffering), hSetBuffering, stdout)

filterStage :: Int -> [Int] -> [Int]
filterStage !p = go
  where
    go [] = []
    go (x:xs)
      | x `rem` p == 0 = go xs
      | otherwise      = x : go xs

sieve :: [Int] -> [Int]
sieve []     = []
sieve (p:xs) = p : sieve (filterStage p xs)

emitPrimes :: Int -> [Int] -> BB.Builder
emitPrimes = go mempty
  where
    go !acc 0 _      = acc
    go !acc _ []     = acc
    go !acc !k (p:ps) = go (acc <> BB.intDec p <> BB.char7 '\n') (k - 1) ps

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> read s :: Int
        []    -> 100
  if n <= 0
    then pure ()
    else do
      hSetBuffering stdout (BlockBuffering (Just 65536))
      BB.hPutBuilder stdout (emitPrimes n (sieve [2..]))
