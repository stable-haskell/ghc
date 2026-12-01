-- SPDX-License-Identifier: Apache-2.0
module Main where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.List (nub)
import Data.Word (Word8)

-- ---------------------------------------------------------------------------
-- Canonical CBOR integer/array/map codec (RFC 8949 deterministic encoding
-- subset: unsigned/n-negative ints, definite arrays/maps of small size) plus
-- a UTxO ledger transition validator (double-spend + value conservation).
-- Non-shortest-form integers, indefinite lengths, truncated frames, and
-- trailing bytes are refused fail-closed.
-- ---------------------------------------------------------------------------

data Cbor = CU Integer | CN Integer | CArr [Cbor] | CMap [(Cbor, Cbor)]
  deriving (Eq, Show)

encUintBody :: Integer -> Either String [Word8]
encUintBody n
  | 0 <= n && n < 24 = Right [fromIntegral n]
  | n < 256 = Right [0x18, fromIntegral n]
  | n < 65536 = Right [0x19, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]
  | n < 4294967296 = Right (0x1a : word32BE n)
  | n < 18446744073709551616 = Right (0x1b : word64BE n)
  | otherwise = Left "uint-out-of-range"
  where
    word32BE x = [fromIntegral ((x `shiftR` s) .&. 0xff) | s <- [24,16,8,0]]
    word64BE x = [fromIntegral ((x `shiftR` s) .&. 0xff)
                 | s <- [56,48,40,32,24,16,8,0]]

encCbor :: Cbor -> Either String [Word8]
encCbor (CU n) = encUintBody n
encCbor (CN n)
  | n < 0 = fmap shiftMajor (encUintBody (-1 - n))
  | otherwise = Left "non-negative-nint"
  where
    -- single-byte heads 0x00..0x17 become 0x20..0x37, and multi-byte
    -- heads 0x18..0x1b become 0x38..0x3b: in both cases +0x20.
    shiftMajor (h:t) = (h + 0x20) : t
    shiftMajor [] = []
encCbor (CArr xs)
  | length xs < 24 = fmap ((0x80 .|. fromIntegral (length xs) :) . concat)
                          (mapM encCbor xs)
  | otherwise = Left "array-too-large"
encCbor (CMap kvs)
  | length kvs < 24 = fmap ((0xa0 .|. fromIntegral (length kvs) :) . concat)
                            (mapM encPair kvs)
  | otherwise = Left "map-too-large"
  where
    encPair (k, v) = do
      ek <- encCbor k
      ev <- encCbor v
      return (ek ++ ev)

takeN :: Int -> [Word8] -> Either String ([Word8], [Word8])
takeN n xs
  | length xs < n = Left "truncated"
  | otherwise = Right (take n xs, drop n xs)

beVal :: [Word8] -> Integer
beVal = foldl (\a b -> a * 256 + fromIntegral b) 0

-- | Decode one head with canonical shortest-form enforcement.
decUint :: Word8 -> [Word8] -> Either String (Integer, [Word8])
decUint b rest
  | b < 0x18 = Right (fromIntegral b, rest)
  | b == 0x18 = do
      (hs, t) <- takeN 1 rest
      let v = beVal hs
      if v < 24 then Left "non-canonical" else Right (v, t)
  | b == 0x19 = do
      (hs, t) <- takeN 2 rest
      let v = beVal hs
      if v < 256 then Left "non-canonical" else Right (v, t)
  | b == 0x1a = do
      (hs, t) <- takeN 4 rest
      let v = beVal hs
      if v < 65536 then Left "non-canonical" else Right (v, t)
  | b == 0x1b = do
      (hs, t) <- takeN 8 rest
      let v = beVal hs
      if v < 4294967296 then Left "non-canonical" else Right (v, t)
  | otherwise = Left "bad-additional"

decItem :: [Word8] -> Either String (Cbor, [Word8])
decItem [] = Left "truncated"
decItem (b:rest)
  | b < 0x18 = Right (CU (fromIntegral b), rest)
  | b < 0x1c = decUint b rest >>= \(v, t) -> Right (CU v, t)
  | b < 0x20 = Left "unsupported-major"
  | b < 0x38 = Right (CN (-1 - fromIntegral (b - 0x20)), rest)
  | b < 0x3c = decUint (b .&. 0x1f) rest >>= \(v, t) -> Right (CN (-1 - v), t)
  | b < 0x40 = Left "unsupported-major"
  | b == 0x9f = Left "indefinite-refused"
  | b >= 0x80 && b < 0x98 = decSized (fromIntegral (b .&. 0x1f) :: Int) CArr rest
  | b == 0xbf = Left "indefinite-refused"
  | b >= 0xa0 && b < 0xb8 = decMap (fromIntegral (b .&. 0x1f) :: Int) rest
  | otherwise = Left "unsupported-major"
  where
    decSized n con xs = go n xs []
      where
        go 0 ys acc = Right (con (reverse acc), ys)
        go k ys acc = case decItem ys of
          Left err -> Left err
          Right (it, ys') -> go (k - 1) ys' (it : acc)
    decMap n xs = go n xs []
      where
        go 0 ys acc = Right (CMap (reverse acc), ys)
        go k ys acc = case decItem ys of
          Left err -> Left err
          Right (kk, ys') -> case decItem ys' of
            Left err -> Left err
            Right (vv, ys'') -> go (k - 1) ys'' ((kk, vv) : acc)

decCbor :: [Word8] -> Either String Cbor
decCbor bs = case decItem bs of
  Left err -> Left err
  Right (v, []) -> Right v
  Right _ -> Left "trailing-bytes"

-- ---------------------------------------------------------------------------
-- UTxO ledger transition validator.
-- ---------------------------------------------------------------------------

type TxRef = (String, Int)

data TxOut = TxOut String Integer deriving (Eq, Show)

data Tx = Tx
  { txId :: String, txIns :: [TxRef], txOuts :: [TxOut], txFee :: Integer }

outValue :: TxOut -> Integer
outValue (TxOut _ v) = v

validateTx :: [(TxRef, TxOut)] -> Tx -> Either String [(TxRef, TxOut)]
validateTx utxo tx
  | null (txIns tx) = Left "empty-inputs"
  | length (txIns tx) /= length (nub (txIns tx)) = Left "double-spend"
  | any (`notElem` map fst utxo) (txIns tx) = Left "unknown-input"
  | any (< 0) (map outValue (txOuts tx)) = Left "negative-value"
  | txFee tx < 0 = Left "negative-fee"
  | sumIn /= sumOut + txFee tx = Left "conservation-violated"
  | otherwise = Right (newUtxo ++ remaining)
  where
    spent = map (\r -> case lookup r utxo of Just o -> o; Nothing -> TxOut "" 0)
                (txIns tx)
    sumIn = sum (map outValue spent)
    sumOut = sum (map outValue (txOuts tx))
    remaining = filter (\(r, _) -> r `notElem` txIns tx) utxo
    newUtxo = zip [(txId tx, i) | i <- [0..]] (txOuts tx)

genesis :: [(TxRef, TxOut)]
genesis = [(("genesis", 0), TxOut "alice" 100)
          , (("genesis", 1), TxOut "bob" 50)
          ]

tx1 :: Tx
tx1 = Tx "tx1" [("genesis", 0), ("genesis", 1)] [TxOut "carol" 140] 10

-- double-spends tx1's output twice inside one transaction
txDouble :: Tx
txDouble = Tx "tx2bad" [("tx1", 0), ("tx1", 0)] [TxOut "dave" 280] 0

-- spends a valid input but mints value out of thin air
txMint :: Tx
txMint = Tx "tx3bad" [("tx1", 0)] [TxOut "erin" 100] 10

-- references an output that never existed
txUnknown :: Tx
txUnknown = Tx "tx4bad" [("void", 9)] [TxOut "erin" 100] 10

cborVectors :: [(Cbor, [Word8])]
cborVectors =
  [ (CU 0, [0x00])
  , (CU 23, [0x17])
  , (CU 24, [0x18, 0x18])
  , (CU 256, [0x19, 0x01, 0x00])
  , (CN (-1), [0x20])
  , (CN (-24), [0x37])
  , (CN (-25), [0x38, 0x18])
  , (CArr [CU 1, CU 2, CU 3], [0x83, 0x01, 0x02, 0x03])
  , (CMap [(CU 1, CU 2), (CU 3, CU 4)], [0xa2, 0x01, 0x02, 0x03, 0x04])
  ]

main :: IO ()
main = do
  let cborOk = all (\(v, bytes) -> encCbor v == Right bytes
                                     && decCbor bytes == Right v) cborVectors
      cborRefusals = length (filter isLeft
        [ decCbor [0x18, 0x00]          -- non-shortest 0
        , decCbor [0x19, 0x00, 0x17]    -- non-shortest 23
        , decCbor [0x19, 0x01]          -- truncated
        , decCbor [0x00, 0x00]          -- trailing byte
        , decCbor [0x9f, 0x01, 0xff]    -- indefinite array
        ])
      isLeft (Left _) = True
      isLeft _ = False
      applied = validateTx genesis tx1
      ledgerOk = case applied of
        Right utxo1 ->
          utxo1 == [(("tx1", 0), TxOut "carol" 140)]
          && validateTx utxo1 txDouble == Left "double-spend"
          && validateTx utxo1 txMint == Left "conservation-violated"
          && validateTx utxo1 txUnknown == Left "unknown-input"
        Left _ -> False
  if cborOk && cborRefusals == 5 && ledgerOk
    then putStrLn "cardano-ledger ok applied=1 utxos=1 lovelace=140 cbor=9 refused=3"
    else putStrLn "cardano-ledger FAIL self-check"
