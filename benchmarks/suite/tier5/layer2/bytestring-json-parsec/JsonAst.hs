-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family bytestring-json-parsec (Layer 2): shared JSON AST.
-- Total smart helpers only: every function is defined on all inputs
-- (no partial functions). Structural hashing is a deterministic FNV-1a
-- style fold over constructors, string bytes, and integer mantissas.
module JsonAst
  ( JsonAst (..)
  , jNull
  , jBool
  , jNum
  , jStr
  , jArr
  , jObj
  , isScalar
  , isNull
  , asBool
  , asNumber
  , asString
  , lookupField
  , childAt
  , fieldNames
  , astNodeCount
  , astDepth
  , astSize
  , hashAst
  ) where

import Control.DeepSeq (NFData (..))
import Data.Bits (shiftR, xor, (.&.))
import Data.Char (ord)
import Data.Word (Word64)

data JsonAst
  = JNull
  | JBool !Bool
  | JNum !Integer !Int
  | JStr !String
  | JArr ![JsonAst]
  | JObj ![(String, JsonAst)]
  deriving (Eq, Show)

instance NFData JsonAst where
  rnf JNull = ()
  rnf (JBool b) = rnf b
  rnf (JNum m e) = rnf m `seq` rnf e
  rnf (JStr s) = rnf s
  rnf (JArr xs) = rnf xs
  rnf (JObj kvs) = rnf kvs

jNull :: JsonAst
jNull = JNull

jBool :: Bool -> JsonAst
jBool = JBool

jNum :: Integer -> Int -> JsonAst
jNum = JNum

jStr :: String -> JsonAst
jStr = JStr

jArr :: [JsonAst] -> JsonAst
jArr = JArr

jObj :: [(String, JsonAst)] -> JsonAst
jObj = JObj

isScalar :: JsonAst -> Bool
isScalar JNull = True
isScalar (JBool _) = True
isScalar (JNum _ _) = True
isScalar (JStr _) = True
isScalar (JArr _) = False
isScalar (JObj _) = False

isNull :: JsonAst -> Bool
isNull JNull = True
isNull _ = False

asBool :: JsonAst -> Maybe Bool
asBool (JBool b) = Just b
asBool _ = Nothing

asNumber :: JsonAst -> Maybe (Integer, Int)
asNumber (JNum m e) = Just (m, e)
asNumber _ = Nothing

asString :: JsonAst -> Maybe String
asString (JStr s) = Just s
asString _ = Nothing

lookupField :: String -> JsonAst -> Maybe JsonAst
lookupField key (JObj kvs) = go kvs
  where
    go :: [(String, JsonAst)] -> Maybe JsonAst
    go [] = Nothing
    go ((k, v) : rest)
      | k == key = Just v
      | otherwise = go rest
lookupField _ _ = Nothing

childAt :: Int -> JsonAst -> Maybe JsonAst
childAt n (JArr xs)
  | n < 0 = Nothing
  | otherwise = go n xs
  where
    go :: Int -> [JsonAst] -> Maybe JsonAst
    go _ [] = Nothing
    go 0 (y : _) = Just y
    go k (_ : ys) = go (k - 1) ys
childAt _ _ = Nothing

fieldNames :: JsonAst -> [String]
fieldNames (JObj kvs) = map fst kvs
fieldNames _ = []

astNodeCount :: JsonAst -> Int
astNodeCount JNull = 1
astNodeCount (JBool _) = 1
astNodeCount (JNum _ _) = 1
astNodeCount (JStr _) = 1
astNodeCount (JArr xs) = 1 + foldl' (\a x -> a + astNodeCount x) 0 xs
astNodeCount (JObj kvs) = 1 + foldl' (\a (_, v) -> a + astNodeCount v) 0 kvs

astDepth :: JsonAst -> Int
astDepth (JArr xs) = 1 + foldl' (\a x -> max a (astDepth x)) 0 xs
astDepth (JObj kvs) = 1 + foldl' (\a (_, v) -> max a (astDepth v)) 0 kvs
astDepth _ = 1

astSize :: JsonAst -> Int
astSize JNull = 1
astSize (JBool _) = 1
astSize (JNum _ _) = 2
astSize (JStr s) = 1 + length s
astSize (JArr xs) = 1 + foldl' (\a x -> a + astSize x) 0 xs
astSize (JObj kvs) = 1 + foldl' (\a (k, v) -> a + length k + astSize v) 0 kvs

fnvOffset :: Word64
fnvOffset = 14695981039346656037

fnvPrime :: Word64
fnvPrime = 1099511628211

hashByte :: Word64 -> Int -> Word64
hashByte h b = (h `xor` fromIntegral (b .&. 0xff)) * fnvPrime

hashWord64 :: Word64 -> Word64 -> Word64
hashWord64 h w = foldl' step h ([0, 8, 16, 24, 32, 40, 48, 56] :: [Int])
  where
    step :: Word64 -> Int -> Word64
    step acc s = hashByte acc (fromIntegral ((w `shiftR` s) .&. 0xFF))

hashInteger :: Word64 -> Integer -> Word64
hashInteger h m = loop (hashByte h signByte) (abs m)
  where
    signByte :: Int
    signByte = if m < 0 then 1 else 0
    loop :: Word64 -> Integer -> Word64
    loop acc v
      | v < 256 = hashByte acc (fromIntegral v)
      | otherwise = loop (hashByte acc (fromIntegral (v `mod` 256))) (v `div` 256)

hashChar :: Word64 -> Char -> Word64
hashChar h c = hashWord64 h (fromIntegral (ord c))

hashAst :: JsonAst -> Word64
hashAst v = go fnvOffset v
  where
    go :: Word64 -> JsonAst -> Word64
    go h JNull = hashByte h 0x00
    go h (JBool b) = hashByte (hashByte h 0x01) (if b then 1 else 0)
    go h (JNum m e) = hashWord64 (hashInteger (hashByte h 0x02) m) (fromIntegral e)
    go h (JStr s) = foldl' hashChar (hashByte h 0x03) s
    go h (JArr xs) =
      foldl' go (hashWord64 (hashByte h 0x04) (fromIntegral (length xs))) xs
    go h (JObj kvs) =
      foldl' step (hashWord64 (hashByte h 0x05) (fromIntegral (length kvs))) kvs
      where
        step :: Word64 -> (String, JsonAst) -> Word64
        step acc (k, x) = go (foldl' hashChar acc k) x
