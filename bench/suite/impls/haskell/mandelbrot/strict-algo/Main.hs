{-# LANGUAGE BangPatterns #-}
module Main where

import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString.Builder as BB
import Data.Word (Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (BlockBuffering), hSetBinaryMode, hSetBuffering, stdout)

pixelInside :: Double -> Double -> Word8
pixelInside !cr !ci = go (0 :: Int) 0.0 0.0
  where
    go !iter !zr !zi
      | iter == 50 = if zr * zr + zi * zi <= 4.0 then 1 else 0
      | otherwise =
          let !tr = zr * zr
              !ti = zi * zi
          in if tr + ti > 4.0
               then 0
               else go (iter + 1) (tr - ti + cr) ((zr + zr) * zi + ci)

buildRow :: Int -> Double -> Int -> BB.Builder
buildRow !n !invN !y = go 0 0 0 mempty
  where
    !ci = fromIntegral y * invN - 1.0
    go !x !acc !bits !b
      | x == n =
          if bits /= 0
            then b <> BB.word8 (acc `shiftL` (8 - bits))
            else b
      | otherwise =
          let !cr = fromIntegral x * invN - 1.5
              !inside = pixelInside cr ci
              !acc' = (acc `shiftL` 1) .|. inside
              !bits' = bits + 1
          in if bits' == 8
               then go (x + 1) 0 0 (b <> BB.word8 acc')
               else go (x + 1) acc' bits' b

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> read s :: Int
        []    -> 200
  if n < 1
    then exitFailure
    else do
      hSetBinaryMode stdout True
      hSetBuffering stdout (BlockBuffering (Just 65536))
      let !invN = 2.0 / fromIntegral n
          !hdr = BB.string7 ("P4\n" ++ show n ++ " " ++ show n ++ "\n")
          rows !y
            | y == n = mempty
            | otherwise = buildRow n invN y <> rows (y + 1)
      BB.hPutBuilder stdout (hdr <> rows 0)
