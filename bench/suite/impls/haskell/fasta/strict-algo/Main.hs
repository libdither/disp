{-# LANGUAGE BangPatterns #-}
module Main where

import Data.Array.Unboxed (UArray, listArray, (!))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BSC
import Data.Char (ord)
import Data.Word (Word32, Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (BlockBuffering), hSetBinaryMode, hSetBuffering, stdout)

im, ia, ic :: Word32
im = 139968
ia = 3877
ic = 29573

lineLen :: Int
lineLen = 60

aluBytes :: BS.ByteString
aluBytes = BSC.pack $
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" ++
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" ++
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" ++
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

repeatFasta :: BS.ByteString -> Int -> BB.Builder
repeatFasta seqBs total = go 0 total
  where
    !seqLen = BS.length seqBs
    !ext = BS.append seqBs (BS.take lineLen seqBs)
    go !pos !remN
      | remN <= 0 = mempty
      | otherwise =
          let !m = min lineLen remN
              !chunk = BS.take m (BS.drop pos ext)
              !pos' = let p = pos + m in if p >= seqLen then p - seqLen else p
          in BB.byteString chunk <> BB.word8 10 <> go pos' (remN - m)

buildTables :: [(Char, Double)] -> (UArray Int Word8, UArray Int Double)
buildTables tbl =
  let !k = length tbl
      chars = listArray (0, k - 1) [fromIntegral (ord c) | (c, _) <- tbl]
      cumsList = scanl1 (+) [p | (_, p) <- tbl]
      cumsFixed = init cumsList ++ [2.0]
      cums = listArray (0, k - 1) cumsFixed
  in (chars, cums)

randomFasta :: [(Char, Double)] -> Int -> Word32 -> (BB.Builder, Word32)
randomFasta tbl total seed0 = go total seed0 mempty
  where
    (!chars, !cums) = buildTables tbl
    pick !r !j
      | cums ! j <= r = pick r (j + 1)
      | otherwise     = chars ! j

    emitLine 0 !s !acc = (acc <> BB.word8 10, s)
    emitLine !left !s !acc =
      let !s' = (s * ia + ic) `rem` im
          !r = fromIntegral s' / fromIntegral im
          !ch = pick r 0
      in emitLine (left - 1) s' (acc <> BB.word8 ch)

    go !remN !s !acc
      | remN <= 0 = (acc, s)
      | otherwise =
          let !m = min lineLen remN
              (!acc', !s') = emitLine m s acc
          in go (remN - m) s' acc'

iubTable :: [(Char, Double)]
iubTable =
  [ ('a', 0.27), ('c', 0.12), ('g', 0.12), ('t', 0.27)
  , ('B', 0.02), ('D', 0.02), ('H', 0.02), ('K', 0.02)
  , ('M', 0.02), ('N', 0.02), ('R', 0.02), ('S', 0.02)
  , ('V', 0.02), ('W', 0.02), ('Y', 0.02)
  ]

homoTable :: [(Char, Double)]
homoTable =
  [ ('a', 0.3029549426680)
  , ('c', 0.1979883004921)
  , ('g', 0.1975473066391)
  , ('t', 0.3015094502008)
  ]

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> read s :: Int
        []    -> 1000
  if n < 1
    then exitFailure
    else do
      hSetBinaryMode stdout True
      hSetBuffering stdout (BlockBuffering (Just 65536))
      let !b1 = BB.string7 ">ONE Homo sapiens alu\n" <> repeatFasta aluBytes (2 * n)
          (!b2Body, !seed1) = randomFasta iubTable (3 * n) 42
          !b2 = BB.string7 ">TWO IUB ambiguity codes\n" <> b2Body
          (!b3Body, _) = randomFasta homoTable (5 * n) seed1
          !b3 = BB.string7 ">THREE Homo sapiens frequency\n" <> b3Body
      BB.hPutBuilder stdout (b1 <> b2 <> b3)
