{-# LANGUAGE BangPatterns #-}
module Main where

import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import Data.Word (Word64, Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Printf (printf)

fnvOffset, fnvPrime :: Word64
fnvOffset = 0xCBF29CE484222325
fnvPrime  = 1099511628211

generateJson :: Int64 -> BS.ByteString
generateJson !n = BL.toStrict (BB.toLazyByteString (BB.string7 "{\"items\":[" <> items 0 mempty <> BB.string7 "],\"count\":" <> BB.int64Dec n <> BB.char7 '}'))
  where
    items !i !acc
      | i >= n = acc
      | otherwise =
          let !sep = if i > 0 then BB.char7 ',' else mempty
              !act = if i `rem` 2 == 0
                       then BB.string7 ",\"active\":true,\"name\":\"item_"
                       else BB.string7 ",\"active\":false,\"name\":\"item_"
              !optB = if i `rem` 5 == 0
                        then BB.string7 "null"
                        else BB.int64Dec ((i * 17 + 3) `rem` 1000)
              !item = sep
                   <> BB.string7 "{\"id\":" <> BB.int64Dec i
                   <> act <> BB.int64Dec i
                   <> BB.string7 "\",\"tags\":["
                   <> BB.int64Dec (i `rem` 7) <> BB.char7 ','
                   <> BB.int64Dec ((i + 1) `rem` 7) <> BB.char7 ','
                   <> BB.int64Dec ((i + 2) `rem` 7)
                   <> BB.string7 "],\"meta\":{\"score\":"
                   <> BB.int64Dec ((i * 37 + 11) `rem` 10000)
                   <> BB.string7 ",\"opt\":" <> optB
                   <> BB.string7 "}}"
          in items (i + 1) (acc <> item)

data JsonVal
  = JNull
  | JBool !Bool
  | JInt !Int64
  | JStr !BS.ByteString
  | JArr ![JsonVal]
  | JObj ![(BS.ByteString, JsonVal)]

skipWs :: BS.ByteString -> Int -> Int
skipWs s = go
  where
    !len = BS.length s
    go !p
      | p >= len = p
      | otherwise =
          let !c = BS.index s p
          in if c == 32 || c == 9 || c == 10 || c == 13
               then go (p + 1)
               else p

parseRawString :: BS.ByteString -> Int -> Maybe (BS.ByteString, Int)
parseRawString s !pos0
  | pos0 >= BS.length s || BS.index s pos0 /= 34 = Nothing
  | otherwise = fastScan (pos0 + 1) (pos0 + 1)
  where
    !len = BS.length s
    fastScan !start !p
      | p >= len = Nothing
      | otherwise =
          let !c = BS.index s p
          in if c == 34
               then Just (BS.take (p - start) (BS.drop start s), p + 1)
               else if c == 92
                 then escScan (BB.byteString (BS.take (p - start) (BS.drop start s))) p
                 else fastScan start (p + 1)

    escScan !acc !p
      | p >= len = Nothing
      | otherwise =
          let !c = BS.index s p
          in if c == 34
               then Just (BL.toStrict (BB.toLazyByteString acc), p + 1)
               else if c == 92
                 then if p + 1 >= len
                        then Nothing
                        else case BS.index s (p + 1) of
                          34  -> escScan (acc <> BB.word8 34) (p + 2)
                          92  -> escScan (acc <> BB.word8 92) (p + 2)
                          47  -> escScan (acc <> BB.word8 47) (p + 2)
                          98  -> escScan (acc <> BB.word8 8) (p + 2)
                          102 -> escScan (acc <> BB.word8 12) (p + 2)
                          110 -> escScan (acc <> BB.word8 10) (p + 2)
                          114 -> escScan (acc <> BB.word8 13) (p + 2)
                          116 -> escScan (acc <> BB.word8 9) (p + 2)
                          _   -> Nothing
                 else escScan (acc <> BB.word8 c) (p + 1)

parseInt :: BS.ByteString -> Int -> Maybe (JsonVal, Int)
parseInt s !pos0 =
  let !len = BS.length s
      (!neg, !p1) = if pos0 < len && BS.index s pos0 == 45 then (True, pos0 + 1) else (False, pos0)
  in if p1 >= len || BS.index s p1 < 48 || BS.index s p1 > 57
       then Nothing
       else
         let go !p !mag
               | p < len && BS.index s p >= 48 && BS.index s p <= 57 =
                   go (p + 1) (mag * 10 + fromIntegral (BS.index s p - 48))
               | otherwise = (mag, p)
             (!mag, !pEnd) = go p1 (0 :: Word64)
             !iv = if neg then negate (fromIntegral mag) else fromIntegral mag
         in Just (JInt iv, pEnd)

matchLit :: BS.ByteString -> Int -> BS.ByteString -> Bool
matchLit s !pos lit =
  let !n = BS.length lit
  in pos + n <= BS.length s && BS.take n (BS.drop pos s) == lit

litNull, litTrue, litFalse :: BS.ByteString
litNull  = BSC.pack "null"
litTrue  = BSC.pack "true"
litFalse = BSC.pack "false"

parseValue :: BS.ByteString -> Int -> Maybe (JsonVal, Int)
parseValue s !pos0 =
  let !p = skipWs s pos0
      !len = BS.length s
  in if p >= len
       then Nothing
       else case BS.index s p of
         123 -> parseObject s (p + 1) -- '{'
         91  -> parseArray s (p + 1)  -- '['
         34  -> case parseRawString s p of
                  Just (str, p') -> Just (JStr str, p')
                  Nothing        -> Nothing
         110 -> if matchLit s p litNull  then Just (JNull, p + 4) else Nothing
         116 -> if matchLit s p litTrue  then Just (JBool True, p + 4) else Nothing
         102 -> if matchLit s p litFalse then Just (JBool False, p + 5) else Nothing
         c   -> if c == 45 || (c >= 48 && c <= 57) then parseInt s p else Nothing

parseArray :: BS.ByteString -> Int -> Maybe (JsonVal, Int)
parseArray s !pos0 =
  let !p0 = skipWs s pos0
      !len = BS.length s
  in if p0 < len && BS.index s p0 == 93 -- ']'
       then Just (JArr [], p0 + 1)
       else go p0 []
  where
    !len = BS.length s
    go !p !acc = case parseValue s p of
      Nothing -> Nothing
      Just (!v, !p1) ->
        let !p2 = skipWs s p1
        in if p2 >= len
             then Nothing
             else case BS.index s p2 of
               44 -> go (p2 + 1) (v : acc)           -- ','
               93 -> Just (JArr (reverse (v : acc)), p2 + 1) -- ']'
               _  -> Nothing

parseObject :: BS.ByteString -> Int -> Maybe (JsonVal, Int)
parseObject s !pos0 =
  let !p0 = skipWs s pos0
      !len = BS.length s
  in if p0 < len && BS.index s p0 == 125 -- '}'
       then Just (JObj [], p0 + 1)
       else go p0 []
  where
    !len = BS.length s
    go !p !acc =
      let !pk = skipWs s p
      in case parseRawString s pk of
        Nothing -> Nothing
        Just (!k, !p1) ->
          let !p2 = skipWs s p1
          in if p2 >= len || BS.index s p2 /= 58 -- ':'
               then Nothing
               else case parseValue s (p2 + 1) of
                 Nothing -> Nothing
                 Just (!v, !p3) ->
                   let !p4 = skipWs s p3
                   in if p4 >= len
                        then Nothing
                        else case BS.index s p4 of
                          44  -> go (p4 + 1) ((k, v) : acc)
                          125 -> Just (JObj (reverse ((k, v) : acc)), p4 + 1)
                          _   -> Nothing

walkAst :: JsonVal -> Word64 -> Word64 -> (Word64, Word64)
walkAst v !nc !isum =
  let !nc1 = nc + 1
  in case v of
    JNull   -> (nc1, isum)
    JBool _ -> (nc1, isum)
    JStr _  -> (nc1, isum)
    JInt iv -> (nc1, isum + fromIntegral iv)
    JArr xs -> goArr xs nc1 isum
    JObj ps -> goObj ps nc1 isum
  where
    goArr [] !c !s     = (c, s)
    goArr (x:xs) !c !s = let (!c', !s') = walkAst x c s in goArr xs c' s'
    goObj [] !c !s         = (c, s)
    goObj ((_, x):ps) !c !s = let (!c', !s') = walkAst x c s in goObj ps c' s'

serializeStr :: BS.ByteString -> BB.Builder
serializeStr bs = BB.char7 '"' <> BS.foldr escape (BB.char7 '"') bs
  where
    escape :: Word8 -> BB.Builder -> BB.Builder
    escape 34 rest = BB.string7 "\\\"" <> rest
    escape 92 rest = BB.string7 "\\\\" <> rest
    escape 8  rest = BB.string7 "\\b" <> rest
    escape 12 rest = BB.string7 "\\f" <> rest
    escape 10 rest = BB.string7 "\\n" <> rest
    escape 13 rest = BB.string7 "\\r" <> rest
    escape 9  rest = BB.string7 "\\t" <> rest
    escape c  rest = BB.word8 c <> rest

serializeJson :: JsonVal -> BB.Builder
serializeJson JNull         = BB.string7 "null"
serializeJson (JBool True)  = BB.string7 "true"
serializeJson (JBool False) = BB.string7 "false"
serializeJson (JInt iv)     = BB.int64Dec iv
serializeJson (JStr s)      = serializeStr s
serializeJson (JArr xs)     = BB.char7 '[' <> goArr True xs <> BB.char7 ']'
  where
    goArr _ []         = mempty
    goArr True (y:ys)  = serializeJson y <> goArr False ys
    goArr False (y:ys) = BB.char7 ',' <> serializeJson y <> goArr False ys
serializeJson (JObj ps)     = BB.char7 '{' <> goObj True ps <> BB.char7 '}'
  where
    goObj _ []              = mempty
    goObj True ((k, v):ys)  = serializeStr k <> BB.char7 ':' <> serializeJson v <> goObj False ys
    goObj False ((k, v):ys) = BB.char7 ',' <> serializeStr k <> BB.char7 ':' <> serializeJson v <> goObj False ys

fnv1a64 :: BS.ByteString -> Word64
fnv1a64 = BS.foldl' (\ !h !b -> (h `xor` fromIntegral b) * fnvPrime) fnvOffset

main :: IO ()
main = do
  args <- getArgs
  let !nArg = case args of
        (s:_) -> read s :: Int64
        []    -> 50
  if nArg < 0
    then exitFailure
    else do
      let !s1 = generateJson nArg
      case parseValue s1 0 of
        Nothing -> exitFailure
        Just (!ast, !pEnd) ->
          if skipWs s1 pEnd /= BS.length s1
            then exitFailure
            else do
              let (!nodeCount, !intSum) = walkAst ast 0 0
                  !s2 = BL.toStrict (BB.toLazyByteString (serializeJson ast))
              if s2 /= s1
                then exitFailure
                else do
                  let !h = fnv1a64 s2
                  printf "%d %u %u %016x\n" (BS.length s2) nodeCount intSum h
