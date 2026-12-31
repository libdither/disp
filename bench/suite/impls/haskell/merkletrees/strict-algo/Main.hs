{-# LANGUAGE BangPatterns #-}
module Main where

import Data.Bits (shiftL, shiftR, xor, (.|.))
import Data.Char (isSpace)
import Data.Word (Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Printf (printf)

leafSalt, nodeSalt :: Word64
leafSalt = 0x9E3779B97F4A7C15
nodeSalt = 0xD1B54A32D192ED03

data Node
  = Leaf !Word64
  | Branch !Word64 !Node !Node

{-# INLINE mix64 #-}
mix64 :: Word64 -> Word64
mix64 !x0 =
  let !x1 = (x0 `xor` shiftR x0 30) * 0xBF58476D1CE4E5B9
      !x2 = (x1 `xor` shiftR x1 27) * 0x94D049BB133111EB
  in x2 `xor` shiftR x2 31

{-# INLINE nodeHash #-}
nodeHash :: Word64 -> Word64 -> Word64
nodeHash !lh !rh =
  let !rot = shiftL rh 17 .|. shiftR rh 47
  in mix64 (lh `xor` rot `xor` nodeSalt)

{-# INLINE getHash #-}
getHash :: Node -> Word64
getHash (Leaf h)       = h
getHash (Branch h _ _) = h

buildTree :: Int -> Word64 -> Node
buildTree 0 !idx = Leaf (mix64 (idx `xor` leafSalt))
buildTree !d !idx =
  let !left = buildTree (d - 1) (shiftL idx 1)
      !right = buildTree (d - 1) (shiftL idx 1 .|. 1)
      !h = nodeHash (getHash left) (getHash right)
  in Branch h left right

verifyTree :: Node -> Word64
verifyTree (Leaf _) = 1
verifyTree (Branch h l r) =
  let !lc = verifyTree l
      !rc = verifyTree r
  in if lc == 0 || rc == 0 || h /= nodeHash (getHash l) (getHash r)
       then 0
       else 1 + lc + rc

main :: IO ()
main = do
  args <- getArgs
  let !depth = case args of
        (s:_) -> case dropWhile isSpace s of
          "" -> 10
          t  -> read t :: Int
        [] -> 10
  if depth < 0
    then exitFailure
    else do
      let !root = buildTree depth 0
          !verified = verifyTree root
      printf "%016x %u\n" (getHash root) verified
