{-# LANGUAGE BangPatterns #-}
module Main where

import Data.Bits (shiftL)
import System.Environment (getArgs)
import Text.Printf (printf)

data Tree = Leaf | Node !Tree !Tree

makeTree :: Int -> Tree
makeTree 0 = Leaf
makeTree !d =
  let !d' = d - 1
  in Node (makeTree d') (makeTree d')

checkTree :: Tree -> Int
checkTree Leaf = 1
checkTree (Node l r) = 1 + checkTree l + checkTree r

sumTrees :: Int -> Int -> Int -> Int
sumTrees !depth = go
  where
    go 0 !acc = acc
    go !i !acc =
      let !c = checkTree (makeTree depth)
      in go (i - 1) (acc + c)

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> read s :: Int
        []    -> 10
      !minDepth = 4
      !maxDepth = max (minDepth + 2) n
      !stretchDepth = maxDepth + 1
      !stretchCheck = checkTree (makeTree stretchDepth)
  printf "stretch tree of depth %d\t check: %d\n" stretchDepth stretchCheck
  let !longLived = makeTree maxDepth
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
