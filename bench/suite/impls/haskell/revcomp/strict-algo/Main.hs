{-# LANGUAGE BangPatterns #-}
module Main where

import Data.Array.Unboxed (UArray, listArray, (!))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import Data.Char (ord)
import Data.Word (Word8)
import System.IO (BufferMode (BlockBuffering), hSetBinaryMode, hSetBuffering, stdout)

compTable :: UArray Word8 Word8
compTable = listArray (0, 255) [lookupComp i | i <- [0 :: Int .. 255]]
  where
    pairs = zip "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy" "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR"
    lookupComp c = case lookup c [(ord k, fromIntegral (ord v)) | (k, v) <- pairs] of
      Just w  -> w
      Nothing -> fromIntegral c

emitRevSeq :: BS.ByteString -> Int -> Int -> BB.Builder
emitRevSeq raw !start !end = go (end - 1) 0 mempty
  where
    go !i !col !acc
      | i < start = if col > 0 then acc <> BB.word8 10 else acc
      | otherwise =
          let !c = BS.index raw i
          in if c == 10 || c == 13
               then go (i - 1) col acc
               else
                 let !w = compTable ! c
                     !col' = col + 1
                 in if col' == 60
                      then go (i - 1) 0 (acc <> BB.word8 w <> BB.word8 10)
                      else go (i - 1) col' (acc <> BB.word8 w)

processAll :: BS.ByteString -> BB.Builder
processAll raw = go 0 True (-1) 0 mempty
  where
    !len = BS.length raw

    findNewline !i
      | i >= len = len
      | BS.index raw i == 10 = i + 1
      | otherwise = findNewline (i + 1)

    findNextHeader !i !atBol
      | i >= len = len
      | atBol && BS.index raw i == 62 = i
      | otherwise = findNextHeader (i + 1) (BS.index raw i == 10)

    go !i !_ !_ !_ !acc
      | i >= len = acc
      | BS.index raw i == 62 =
          let !hdrEnd = findNewline i
              !hdrSlice = BS.take (hdrEnd - i) (BS.drop i raw)
              !secEnd = findNextHeader hdrEnd True
              !body = emitRevSeq raw hdrEnd secEnd
          in go secEnd True (-1) 0 (acc <> BB.byteString hdrSlice <> body)
      | otherwise =
          let !secEnd = findNextHeader i False
              !body = emitRevSeq raw i secEnd
          in go secEnd True (-1) 0 (acc <> body)

main :: IO ()
main = do
  hSetBinaryMode stdout True
  hSetBuffering stdout (BlockBuffering (Just 65536))
  raw <- BS.getContents
  BB.hPutBuilder stdout (processAll raw)
