{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.STRef (newSTRef, readSTRef, writeSTRef)
import Data.Word (Word64, Word8)
import Text.Printf (printf)

emptyKey :: Word64
emptyKey = maxBound

{-# INLINE hashU64 #-}
hashU64 :: Word64 -> Word64
hashU64 !x0 =
  let !x1 = x0 `xor` shiftR x0 33
      !x2 = x1 * 0xff51afd7ed558ccd
  in x2 `xor` shiftR x2 33

encTable :: UArray Word8 Word8
encTable = listArray (0, 255) [encode (fromIntegral i) | i <- [0 :: Int .. 255]]
  where
    encode c
      | c == ord 'A' || c == ord 'a' = 0
      | c == ord 'C' || c == ord 'c' = 1
      | c == ord 'G' || c == ord 'g' = 2
      | c == ord 'T' || c == ord 't' = 3
      | otherwise                    = 255

extractThree :: BS.ByteString -> (Int, UArray Int Word8)
extractThree raw = runST $ do
  let !len = BS.length raw
      target = [62, 84, 72, 82, 69, 69 :: Word8] -- ">THREE"

      matchHeader !i !pos
        | pos == 6 = i
        | i >= len = -1
        | BS.index raw i == (target !! pos) = matchHeader (i + 1) (pos + 1)
        | otherwise = -1

      skipLine !i
        | i >= len = len
        | BS.index raw i == 10 = i + 1
        | otherwise = skipLine (i + 1)

      findStart !i
        | i >= len = len
        | BS.index raw i == 62 =
            let !m = matchHeader i 0
            in if m >= 0 then skipLine m else findStart (skipLine i)
        | otherwise = findStart (skipLine i)

      !bodyStart = findStart 0

      findEndAndCount !i !atBol !cnt
        | i >= len = (i, cnt)
        | otherwise =
            let !c = BS.index raw i
            in if atBol && c == 62
                 then (i, cnt)
                 else if c == 10
                   then findEndAndCount (i + 1) True cnt
                   else
                     let !b = encTable ! c
                         !cnt' = if b /= 255 then cnt + 1 else cnt
                     in findEndAndCount (i + 1) False cnt'

      (!bodyEnd, !seqLen) = findEndAndCount bodyStart True 0

  arr <- newArray (0, max 0 (seqLen - 1)) 0 :: ST s (STUArray s Int Word8)
  let fill !i !j
        | i >= bodyEnd = pure ()
        | otherwise =
            let !c = BS.index raw i
                !b = encTable ! c
            in if b /= 255
                 then writeArray arr j b >> fill (i + 1) (j + 1)
                 else fill (i + 1) j
  fill bodyStart 0
  let freezeLoop !i !acc
        | i < 0 = pure acc
        | otherwise = do
            v <- readArray arr i
            freezeLoop (i - 1) (v : acc)
  xs <- freezeLoop (seqLen - 1) []
  pure (seqLen, listArray (0, max 0 (seqLen - 1)) (if seqLen == 0 then [0] else xs))

countKmer :: UArray Int Word8 -> Int -> Int -> Word64 -> Word64
countKmer seqArr !n !k !qkey
  | n < k = 0
  | otherwise = runST $ do
      let !initCap = case k of
            3 -> 256
            4 -> 1024
            6 -> 8192
            _ -> 65536
      keys0 <- newArray (0, initCap - 1) emptyKey :: ST s (STUArray s Int Word64)
      vals0 <- newArray (0, initCap - 1) 0 :: ST s (STUArray s Int Word64)
      keysRef <- newSTRef keys0
      valsRef <- newSTRef vals0
      capRef  <- newSTRef initCap
      sizeRef <- newSTRef (0 :: Int)

      let grow = do
            oldCap  <- readSTRef capRef
            oldKeys <- readSTRef keysRef
            oldVals <- readSTRef valsRef
            let !newCap = oldCap * 2
                !mask = newCap - 1
            newKeys <- newArray (0, newCap - 1) emptyKey :: ST s (STUArray s Int Word64)
            newVals <- newArray (0, newCap - 1) 0 :: ST s (STUArray s Int Word64)
            let reinsert !i
                  | i == oldCap = pure ()
                  | otherwise = do
                      !ok <- readArray oldKeys i
                      if ok /= emptyKey
                        then do
                          !ov <- readArray oldVals i
                          let probe !idx = do
                                !nk <- readArray newKeys idx
                                if nk == emptyKey
                                  then writeArray newKeys idx ok >> writeArray newVals idx ov
                                  else probe ((idx + 1) .&. mask)
                          probe (fromIntegral (hashU64 ok) .&. mask)
                          reinsert (i + 1)
                        else reinsert (i + 1)
            reinsert 0
            writeSTRef keysRef newKeys
            writeSTRef valsRef newVals
            writeSTRef capRef newCap

          inc !key = do
            !sz <- readSTRef sizeRef
            !cap <- readSTRef capRef
            if sz * 2 >= cap then grow else pure ()
            !cap' <- readSTRef capRef
            keys <- readSTRef keysRef
            vals <- readSTRef valsRef
            let !mask = cap' - 1
                probe !idx = do
                  !cur <- readArray keys idx
                  if cur == key
                    then do
                      !v <- readArray vals idx
                      writeArray vals idx (v + 1)
                    else if cur == emptyKey
                      then do
                        writeArray keys idx key
                        writeArray vals idx 1
                        writeSTRef sizeRef (sz + 1)
                      else probe ((idx + 1) .&. mask)
            probe (fromIntegral (hashU64 key) .&. mask)

          lookupKey !key = do
            !cap <- readSTRef capRef
            keys <- readSTRef keysRef
            vals <- readSTRef valsRef
            let !mask = cap - 1
                probe !idx = do
                  !cur <- readArray keys idx
                  if cur == key
                    then readArray vals idx
                    else if cur == emptyKey
                      then pure 0
                      else probe ((idx + 1) .&. mask)
            probe (fromIntegral (hashU64 key) .&. mask)

          !keyMask = (1 `shiftL` (2 * k)) - 1 :: Word64
          initKey !i !acc
            | i == k = acc
            | otherwise = initKey (i + 1) ((acc `shiftL` 2) .|. fromIntegral (seqArr ! i))
          !firstKey = initKey 0 0

      inc firstKey
      let scan !i !key
            | i == n = pure ()
            | otherwise = do
                let !key' = ((key `shiftL` 2) .|. fromIntegral (seqArr ! i)) .&. keyMask
                inc key'
                scan (i + 1) key'
      scan k firstKey
      lookupKey qkey

encodeQuery :: String -> Word64
encodeQuery = go 0
  where
    go !acc [] = acc
    go !acc (c:cs) =
      let !code = case c of
            'A' -> 0; 'a' -> 0
            'C' -> 1; 'c' -> 1
            'G' -> 2; 'g' -> 2
            'T' -> 3; 't' -> 3
            _   -> 0
      in go ((acc `shiftL` 2) .|. code) cs

formatPct :: Word64 -> Word64 -> String
formatPct !cnt !total =
  let !val = (200000 * cnt + total) `quot` (2 * total)
  in printf "%u.%03u" (val `quot` 1000) (val `rem` 1000)

countSmall :: UArray Int Word8 -> Int -> ([Word64], [Word64])
countSmall seqArr !n = runST $ do
  c1 <- newArray (0, 3) 0 :: ST s (STUArray s Int Word64)
  c2 <- newArray (0, 15) 0 :: ST s (STUArray s Int Word64)
  let loop1 !i
        | i == n = pure ()
        | otherwise = do
            let !b = fromIntegral (seqArr ! i)
            v <- readArray c1 b
            writeArray c1 b (v + 1)
            loop1 (i + 1)
      loop2 !i
        | i + 1 >= n = pure ()
        | otherwise = do
            let !code = (fromIntegral (seqArr ! i) `shiftL` 2) .|. fromIntegral (seqArr ! (i + 1))
            v <- readArray c2 code
            writeArray c2 code (v + 1)
            loop2 (i + 1)
  loop1 0
  loop2 0
  r1 <- mapM (readArray c1) [0..3]
  r2 <- mapM (readArray c2) [0..15]
  pure (r1, r2)

main :: IO ()
main = do
  raw <- BS.getContents
  let (!seqLen, !seqArr) = extractThree raw
      (!c1, !c2) = countSmall seqArr seqLen
      bases = ['A', 'C', 'G', 'T']
      cmpEntry (codeA, cntA) (codeB, cntB) =
        case compare cntB cntA of
          EQ -> compare codeA codeB
          r  -> r
      e1 = sortBy cmpEntry (zip [0 :: Int .. 3] c1)
      e2 = sortBy cmpEntry (zip [0 :: Int .. 15] c2)
      !denom1 = fromIntegral (max 1 seqLen) :: Word64
      !denom2 = fromIntegral (max 1 (seqLen - 1)) :: Word64

  mapM_ (\(code, cnt) -> printf "%c %s\n" (bases !! code) (formatPct cnt denom1)) e1
  putChar '\n'
  mapM_ (\(code, cnt) -> printf "%c%c %s\n" (bases !! (code `shiftR` 2)) (bases !! (code .&. 3)) (formatPct cnt denom2)) e2
  putChar '\n'

  let queries =
        [ "GGT"
        , "GGTA"
        , "GGTATT"
        , "GGTATTTTAATT"
        , "GGTATTTTAATTTATAGT"
        ]
  mapM_ (\q -> do
            let !cnt = countKmer seqArr seqLen (length q) (encodeQuery q)
            printf "%u\t%s\n" cnt q
        ) queries
