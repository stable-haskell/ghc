-- SPDX-License-Identifier: Apache-2.0
module Main where

import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.Word (Word8, Word32, Word64)

-- ---------------------------------------------------------------------------
-- Toy double-ratchet / message-framing queue state machine (base only).
--
-- NOTE: this is a state-machine + framing kernel, not real cryptography.
-- Chain/message keys evolve per message (FNV-1a mix over Word64, wrapping
-- arithmetic), payloads are masked with an xorshift64* keystream, and each
-- wire frame carries a 64-bit authentication tag. Tampered, replayed, or
-- out-of-order frames are refused fail-closed.
-- ---------------------------------------------------------------------------

mix :: Word64 -> Word64 -> Word64
mix a b = (a `xor` (b + 0x9e3779b97f4a7c15)) * 0x100000001b3

xorshift :: Word64 -> Word64
xorshift x =
  let x1 = x `xor` (x `shiftL` 13)
      x2 = x1 `xor` (x1 `shiftR` 7)
      x3 = x2 `xor` (x2 `shiftL` 17)
  in x3 * 0x2545F4914F6CDD1D

word64LE :: Word64 -> [Word8]
word64LE w = [fromIntegral (w `shiftR` s) | s <- [0,8,16,24,32,40,48,56]]

ksBytes :: Word64 -> [Word8]
ksBytes seed = concatMap word64LE (iterate xorshift seed)

macTag :: Word64 -> [Word8] -> Word64
macTag mk ct =
  foldl' (\t (i, b) -> mix t (fromIntegral b * 0x100000001b3 + fromIntegral (i :: Int)))
         mk (zip [1..] ct)

be32 :: Int -> [Word8]
be32 n = [ fromIntegral ((n `shiftR` 24) .&. 0xff)
         , fromIntegral ((n `shiftR` 16) .&. 0xff)
         , fromIntegral ((n `shiftR` 8) .&. 0xff)
         , fromIntegral (n .&. 0xff)
         ]

unbe32 :: [Word8] -> Int
unbe32 [a,b,c,d] =
  (fromIntegral a `shiftL` 24) + (fromIntegral b `shiftL` 16) +
  (fromIntegral c `shiftL` 8) + fromIntegral d
unbe32 _ = -1

hexOf :: [Word8] -> String
hexOf = concatMap (\b -> [hexChar (b `shiftR` 4), hexChar (b .&. 0x0f)])
  where
    hexChar w = "0123456789abcdef" !! fromIntegral w

-- | Send one message: evolve the chain, frame (len || seq || ct || tag).
sendMsg :: Word64 -> Int -> [Word8] -> (Word64, [Word8])
sendMsg ck seqNo pt = (ck', frame)
  where
    mk = mix ck (fromIntegral seqNo + 0x6d79616c6c000001)
    ct = zipWith xor pt (ksBytes mk)
    tag = macTag mk ct
    frame = be32 (4 + length ct + 8) ++ be32 seqNo ++ ct
            ++ word32BE (fromIntegral (tag `shiftR` 32))
            ++ word32BE (fromIntegral tag)
    ck' = mix ck 0x9e3779b97f4a7c15
    word32BE w = [ fromIntegral ((w `shiftR` 24) .&. (0xff :: Word32))
                 , fromIntegral ((w `shiftR` 16) .&. (0xff :: Word32))
                 , fromIntegral ((w `shiftR` 8) .&. (0xff :: Word32))
                 , fromIntegral (w .&. (0xff :: Word32))
                 ]

-- | Receive one message at the expected sequence number.
recvMsg :: Word64 -> Int -> [Word8] -> Either String (Word64, [Word8])
recvMsg ck expect frame
  | length frame < 12 = Left "truncated-header"
  | unbe32 (take 4 frame) /= length frame - 4 = Left "length-mismatch"
  | seqNo < expect = Left "replay-refused"
  | seqNo > expect = Left "gap-refused"
  | macTag mk ct /= tag = Left "tamper-refused"
  | otherwise = Right (mix ck 0x9e3779b97f4a7c15, zipWith xor ct (ksBytes mk))
  where
    seqNo = unbe32 (take 4 (drop 4 frame))
    ct = take (length frame - 16) (drop 8 frame)
    tagHi = unbe32 (take 4 (drop (length frame - 8) frame))
    tagLo = unbe32 (drop (length frame - 4) frame)
    tag = (fromIntegral tagHi `shiftL` 32) .|. fromIntegral tagLo
    mk = mix ck (fromIntegral seqNo + 0x6d79616c6c000001)

messages :: [[Word8]]
messages = map (map (fromIntegral . ord))
  [ "hello simplex 1", "hello simplex 2", "hello simplex 3"
  , "hello simplex 4", "hello simplex 5", "hello simplex 6"
  , "hello simplex 7", "hello simplex 8"
  ]

sendAll :: Word64 -> [(Int, Word64, [Word8], Word64)]
sendAll ck0 = go ck0 1 messages
  where
    go _ _ [] = []
    go ck s (p:ps) =
      let (ck', f) = sendMsg ck s p
      in (s, ck, f, ck') : go ck' (s + 1) ps

recvAll :: Word64 -> [Int] -> [[Word8]] -> Either String (Word64, [[Word8]])
recvAll ck _ [] = Right (ck, [])
recvAll ck (s:ss) (f:fs) = case recvMsg ck s f of
  Left err -> Left err
  Right (ck', pt) -> case recvAll ck' ss fs of
    Left err -> Left err
    Right (ck'', pts) -> Right (ck'', pt : pts)
recvAll _ _ _ = Left "length-mismatch"

flipByte :: [Word8] -> Int -> [Word8]
-- Note [Total byte flip]: total on all inputs. An in-range index flips one
-- byte exactly as before; an out-of-range index returns the frame
-- unchanged, which can only make the tamper self-check fail loudly
-- (unmodified frame verifies cleanly, so `tamperOk` becomes False).
flipByte xs i = case splitAt i xs of
  (pre, b:post) | i >= 0 -> pre ++ ((b `xor` 0x01) : post)
  _ -> xs

main :: IO ()
main = do
  let ck0 = 0x73696d706c657800
      sent = sendAll ck0
      frames = map (\(s, _, f, _) -> (s, f)) sent
      got = recvAll ck0 (map fst frames) (map snd frames)
      orderedOk = got == Right (fourth sent, messages)
        -- Note [Total fourth]: `sent` holds 8 entries by construction;
        -- the empty case is dead code that can only fail the check below.
        where fourth xs = case reverse xs of
                ((_, _, _, ck'):_) -> ck'
                [] -> 0
      -- Note [Total tag display]: `frames` holds 8 entries by
      -- construction; the empty case can only fail the count check below.
      tag0 = case frames of
        ((_, f0):_) -> hexOf (drop (length f0 - 8) f0)
        [] -> ""
      -- tamper: flip one ciphertext byte of message 3 (index 2)
      (_, ckBefore3, f3, _) = sent !! 2
      tampered = recvMsg ckBefore3 3 (flipByte f3 9)
      tamperOk = tampered == Left "tamper-refused"
      -- replay: deliver message 2 again after the full run advanced past it
      (_, _, f2, _) = sent !! 1
      ckFinal = case got of Right (ck', _) -> ck'; Left _ -> 0
      replayed = recvMsg ckFinal 9 f2
      replayOk = replayed == Left "replay-refused"
  if orderedOk && tamperOk && replayOk && length frames == 8
    then putStrLn ("simplex-ratchet ok msgs=8 tag0=" ++ tag0
                   ++ " tamper-refused=1 replay-refused=1")
    else putStrLn "simplex-ratchet FAIL self-check"
