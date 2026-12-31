{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.Word (Word32, Word8)
import Text.Printf (printf)

baseIdTable :: UArray Word8 Word32
baseIdTable = listArray (0, 255) [enc i | i <- [0 :: Int .. 255]]
  where
    enc c
      | c == ord 'a' || c == ord 'A' = 1
      | c == ord 'c' || c == ord 'C' = 2
      | c == ord 'g' || c == ord 'G' = 3
      | c == ord 't' || c == ord 'T' = 4
      | otherwise                    = 0

winMask, lo12Mask, fwdStem, revStem :: Word32
winMask  = (1 `shiftL` 24) - 1
lo12Mask = (1 `shiftL` 12) - 1
fwdStem  = (1 `shiftL` 21) .|. (3 `shiftL` 18) .|. (3 `shiftL` 15) .|. (3 `shiftL` 12)
       .|. (4 `shiftL` 9)  .|. (1 `shiftL` 6)  .|. (1 `shiftL` 3)  .|. 1
revStem  = (4 `shiftL` 21) .|. (4 `shiftL` 18) .|. (4 `shiftL` 15) .|. (1 `shiftL` 12)
       .|. (2 `shiftL` 9)  .|. (2 `shiftL` 6)  .|. (2 `shiftL` 3)  .|. 4

mP0, mP1, mP2, mP3, mP4, mP5, mP6, mP7 :: Word32
mP0 = winMask .&. complement (7 `shiftL` 21)
mP1 = winMask .&. complement (7 `shiftL` 18)
mP2 = winMask .&. complement (7 `shiftL` 15)
mP3 = winMask .&. complement (7 `shiftL` 12)
mP4 = winMask .&. complement (7 `shiftL` 9)
mP5 = winMask .&. complement (7 `shiftL` 6)
mP6 = winMask .&. complement (7 `shiftL` 3)
mP7 = winMask .&. complement 7

runRegexRedux :: BS.ByteString -> ([Int], Int, Int)
runRegexRedux raw = runST $ do
  let !ilen = BS.length raw
      !cap = ilen * 2 + 16
  bufA <- newArray (0, cap - 1) 0 :: ST s (STUArray s Int Word8)
  bufB <- newArray (0, cap - 1) 0 :: ST s (STUArray s Int Word8)

  let skipHeader !k
        | k >= ilen = ilen
        | BS.index raw k == 10 = k
        | otherwise = skipHeader (k + 1)

      stripLoop !i !clen
        | i >= ilen = pure clen
        | otherwise =
            let !c = BS.index raw i
            in if c == 62 -- '>'
                 then
                   let !k = skipHeader (i + 1)
                   in if k < ilen
                        then stripLoop (k + 1) clen
                        else writeArray bufA clen c >> stripLoop (i + 1) (clen + 1)
                 else if c == 10 -- '\n'
                   then stripLoop (i + 1) clen
                   else writeArray bufA clen c >> stripLoop (i + 1) (clen + 1)

  !clen <- stripLoop 0 0

  counts  <- newArray (0, 8) 0 :: ST s (STUArray s Int Int)
  lastEnd <- newArray (0, 8) 0 :: ST s (STUArray s Int Int)

  let recordMatch !idx !pat = do
        !le <- readArray lastEnd pat
        if idx - 7 >= le
          then do
            !c <- readArray counts pat
            writeArray counts pat (c + 1)
            writeArray lastEnd pat (idx + 1)
          else pure ()

      countLoop !i !win !ok
        | i >= clen = pure ()
        | otherwise = do
            !ch <- readArray bufA i
            let !bid = baseIdTable ! ch
            if bid == 0
              then countLoop (i + 1) 0 0
              else do
                let !win' = ((win `shiftL` 3) .|. bid) .&. winMask
                    !ok' = ok + 1
                if ok' < 8
                  then countLoop (i + 1) win' ok'
                  else do
                    let !df = win' `xor` fwdStem
                    if (df .&. lo12Mask) == 0 || shiftR df 12 == 0
                      then
                        if df == 0 then recordMatch i 0
                        else if (df .&. mP0) == 0 then recordMatch i 1
                        else if (df .&. mP1) == 0 then recordMatch i 2
                        else if (df .&. mP2) == 0 then recordMatch i 3
                        else if (df .&. mP3) == 0 then recordMatch i 4
                        else if (df .&. mP4) == 0 then recordMatch i 5
                        else if (df .&. mP5) == 0 then recordMatch i 6
                        else if (df .&. mP6) == 0 then recordMatch i 7
                        else if (df .&. mP7) == 0 then recordMatch i 8
                        else pure ()
                      else pure ()
                    let !dr = win' `xor` revStem
                    if (dr .&. lo12Mask) == 0 || shiftR dr 12 == 0
                      then
                        if dr == 0 then recordMatch i 0
                        else if (dr .&. mP7) == 0 then recordMatch i 1
                        else if (dr .&. mP6) == 0 then recordMatch i 2
                        else if (dr .&. mP5) == 0 then recordMatch i 3
                        else if (dr .&. mP4) == 0 then recordMatch i 4
                        else if (dr .&. mP3) == 0 then recordMatch i 5
                        else if (dr .&. mP2) == 0 then recordMatch i 6
                        else if (dr .&. mP1) == 0 then recordMatch i 7
                        else if (dr .&. mP0) == 0 then recordMatch i 8
                        else pure ()
                      else pure ()
                    countLoop (i + 1) win' ok'

  countLoop 0 0 0
  cntList <- mapM (readArray counts) [0..8]

  let pass1 !n = go 0 0
        where
          go !i !j
            | i >= n = pure j
            | otherwise = do
                !c0 <- readArray bufA i
                if c0 == 116 && i + 4 <= n -- 't'
                  then do
                    !c1 <- readArray bufA (i + 1)
                    !c2 <- readArray bufA (i + 2)
                    !c3 <- readArray bufA (i + 3)
                    if c1 == 72 && c2 == 97 && (c3 == 78 || c3 == 116) -- "tHa[Nt]"
                      then do
                        writeArray bufB j 60       -- '<'
                        writeArray bufB (j + 1) 52 -- '4'
                        writeArray bufB (j + 2) 62 -- '>'
                        go (i + 4) (j + 3)
                      else writeArray bufB j c0 >> go (i + 1) (j + 1)
                  else writeArray bufB j c0 >> go (i + 1) (j + 1)

      pass2 !n = go 0 0
        where
          go !i !j
            | i >= n = pure j
            | otherwise = do
                !c0 <- readArray bufB i
                hit <-
                  if i + 3 <= n
                    then
                      if c0 == 97 -- 'a'
                        then do
                          !c1 <- readArray bufB (i + 1)
                          !c2 <- readArray bufB (i + 2)
                          pure (c1 == 78 && c2 == 68) -- aND
                      else if c0 == 99 -- 'c'
                        then do
                          !c1 <- readArray bufB (i + 1)
                          !c2 <- readArray bufB (i + 2)
                          pure (c1 == 97 && c2 == 78) -- caN
                      else if c0 == 72 -- 'H'
                        then do
                          !c1 <- readArray bufB (i + 1)
                          !c2 <- readArray bufB (i + 2)
                          pure (c1 == 97 && (c2 == 68 || c2 == 83)) -- Ha[DS]
                      else if c0 == 87 -- 'W'
                        then do
                          !c1 <- readArray bufB (i + 1)
                          !c2 <- readArray bufB (i + 2)
                          pure (c1 == 97 && c2 == 83) -- WaS
                      else pure False
                    else pure False
                if hit
                  then do
                    writeArray bufA j 60       -- '<'
                    writeArray bufA (j + 1) 51 -- '3'
                    writeArray bufA (j + 2) 62 -- '>'
                    go (i + 3) (j + 3)
                  else writeArray bufA j c0 >> go (i + 1) (j + 1)

      pass3 !n = go 0 0
        where
          go !i !j
            | i >= n = pure j
            | otherwise = do
                !c0 <- readArray bufA i
                hit <-
                  if i + 2 <= n
                    then
                      if c0 == 97 -- 'a'
                        then do
                          !c1 <- readArray bufA (i + 1)
                          pure (c1 == 78 || c1 == 83 || c1 == 116) -- a[NSt]
                      else if c0 == 66 -- 'B'
                        then do
                          !c1 <- readArray bufA (i + 1)
                          pure (c1 == 89) -- BY
                      else pure False
                    else pure False
                if hit
                  then do
                    writeArray bufB j 60       -- '<'
                    writeArray bufB (j + 1) 50 -- '2'
                    writeArray bufB (j + 2) 62 -- '>'
                    go (i + 2) (j + 3)
                  else writeArray bufB j c0 >> go (i + 1) (j + 1)

      findByte arr !target !k !n
        | k >= n = pure (-1)
        | otherwise = do
            !c <- readArray arr k
            if c == target then pure k else findByte arr target (k + 1) n

      pass4 !n = go 0 0 False
        where
          go !i !j !noGt
            | i >= n = pure j
            | otherwise = do
                !c0 <- readArray bufB i
                if not noGt && c0 == 60 -- '<'
                  then do
                    !gt <- findByte bufB 62 (i + 1) n
                    if gt >= 0
                      then writeArray bufA j 124 >> go (gt + 1) (j + 1) False -- '|'
                      else writeArray bufA j c0 >> go (i + 1) (j + 1) True
                  else writeArray bufA j c0 >> go (i + 1) (j + 1) noGt

      copyRest src dst !i !j !n
        | i >= n = pure j
        | otherwise = readArray src i >>= writeArray dst j >> copyRest src dst (i + 1) (j + 1) n

      pass5 !n = go 0 0
        where
          go !i !j
            | i >= n = pure j
            | otherwise = do
                !c0 <- readArray bufA i
                if c0 == 124 && i + 1 < n -- '|'
                  then do
                    !c1 <- readArray bufA (i + 1)
                    if c1 /= 124
                      then do
                        !bar <- findByte bufA 124 (i + 2) n
                        if bar >= 0
                          then writeArray bufB j 45 >> go (bar + 1) (j + 1) -- '-'
                          else copyRest bufA bufB i j n
                      else writeArray bufB j c0 >> go (i + 1) (j + 1)
                  else writeArray bufB j c0 >> go (i + 1) (j + 1)

  !l1 <- pass1 clen
  !l2 <- pass2 l1
  !l3 <- pass3 l2
  !l4 <- pass4 l3
  !flen <- pass5 l4
  pure (cntList, clen, flen)

patterns :: [String]
patterns =
  [ "agggtaaa|tttaccct"
  , "[cgt]gggtaaa|tttaccc[acg]"
  , "a[act]ggtaaa|tttacc[agt]t"
  , "ag[act]gtaaa|tttac[agt]ct"
  , "agg[act]taaa|ttta[agt]cct"
  , "aggg[acg]aaa|ttt[cgt]ccct"
  , "agggt[cgt]aa|tt[acg]accct"
  , "agggta[cgt]a|t[acg]taccct"
  , "agggtaa[cgt]|[acg]ttaccct"
  ]

main :: IO ()
main = do
  raw <- BS.getContents
  let !ilen = BS.length raw
      (cnts, !clen, !flen) = runRegexRedux raw
  mapM_ (\(p, c) -> printf "%s %d\n" p c) (zip patterns cnts)
  printf "\n%d\n%d\n%d\n" ilen clen flen
