{-# LANGUAGE BangPatterns #-}
module Main where

import qualified Data.ByteString.Builder as BB
import Data.Char (chr, ord)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (BlockBuffering), hSetBuffering, stdout)

piDigits :: Int -> BB.Builder
piDigits !n = go (0 :: Integer) (0 :: Integer) (1 :: Integer) (1 :: Integer) 0 0 [] mempty
  where
    go !k !acc !den !num !emitted !col !lineRev !out
      | emitted >= n =
          if col > 0
            then
              let !line = reverse lineRev ++ replicate (10 - col) ' '
              in out <> BB.string7 line <> BB.string7 "\t:" <> BB.intDec emitted <> BB.char7 '\n'
            else out
      | otherwise =
          let !k' = k + 1
              !k2 = k' * 2 + 1
              !acc1 = (acc + num * 2) * k2
              !den1 = den * k2
              !num1 = num * k'
          in if acc1 < num1
               then go k' acc1 den1 num1 emitted col lineRev out
               else
                 let (!d3, !r3) = (num1 * 3 + acc1) `quotRem` den1
                 in if r3 + num1 >= den1
                      then go k' acc1 den1 num1 emitted col lineRev out
                      else
                        let !ch = chr (ord '0' + fromIntegral d3)
                            !emitted' = emitted + 1
                            !col' = col + 1
                            !lineRev' = ch : lineRev
                            !acc2 = (acc1 - den1 * d3) * 10
                            !num2 = num1 * 10
                        in if col' == 10
                             then
                               let !out' = out
                                        <> BB.string7 (reverse lineRev')
                                        <> BB.string7 "\t:"
                                        <> BB.intDec emitted'
                                        <> BB.char7 '\n'
                               in go k' acc2 den1 num2 emitted' 0 [] out'
                             else go k' acc2 den1 num2 emitted' col' lineRev' out

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> read s :: Int
        []    -> 30
  if n < 0
    then exitFailure
    else do
      hSetBuffering stdout (BlockBuffering (Just 65536))
      BB.hPutBuilder stdout (piDigits n)
