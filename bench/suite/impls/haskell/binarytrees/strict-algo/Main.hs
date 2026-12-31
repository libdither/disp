{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}
module Main where

import Data.Bits (shiftL)
import Data.Char (isSpace)
import System.Environment (getArgs)
import Text.Printf (printf)

data Tree = Leaf | Node !Tree !Tree

{-# NOINLINE makeTree #-}
makeTree :: Int -> Int -> Tree
makeTree !d !seed
  | d <= 0 = if seed == minBound then Leaf else Leaf
  | otherwise =
      let !d' = d - 1
          !l = makeTree d' (seed * 2)
          !r = makeTree d' (seed * 2 + 1)
      in Node l r

{-# NOINLINE checkTree #-}
checkTree :: Tree -> Int
checkTree Leaf = 1
checkTree (Node l r) = 1 + checkTree l + checkTree r

sumTrees :: Int -> Int -> Int -> Int
sumTrees !depth = go
  where
    go 0 !acc = acc
    go !i !acc =
      let !t = makeTree depth i
          !c = checkTree t
      in go (i - 1) (acc + c)

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> case dropWhile isSpace s of
          "" -> 10
          t  -> read t :: Int
        [] -> 10
      !minDepth = 4
      !maxDepth = max (minDepth + 2) n
      !stretchDepth = maxDepth + 1
      !stretchCheck = checkTree (makeTree stretchDepth 0)
  printf "stretch tree of depth %d\t check: %d\n" stretchDepth stretchCheck
  let !longLived = makeTree maxDepth 1
      loop :: Int -> IO ()
      loop !depth
        | depth > maxDepth = pure ()
        | otherwise = do
            let !iterations = 1 `shiftL` (maxDepth - depth + minDepth)
                !total = sumTrees depth iterations 0
            printf "%d\t trees of depth %d\t check: %d\n" iterations depth total
            loop (depth + 2)
  loop minDepth
  printf "long lived tree of depth %d\t check: %d\n" maxDepth (checkTree longLived)
