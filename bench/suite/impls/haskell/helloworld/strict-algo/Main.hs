module Main where

import qualified Data.ByteString.Char8 as BS

main :: IO ()
main = BS.putStr (BS.pack "Hello world!\n")
