-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Exact source FP bits in the existing static WORD carrier. This is
-- storage conversion only: callers must independently prove that the source
-- constructor field representation agrees with FloatBits or DoubleBits.
-- It does not classify either literal as an integer source value.
module StaticFpPayload (staticFpPayload, staticFpPayloadFor) where

import qualified LinkMetadata as LM
import Jstg.Ast (AstLiteral (FloatBits, DoubleBits))
import Numeric (readHex)

-- | Accept canonical pinned JSTG bit strings only. Float payloads extend
-- with zero bits to 64 bits; Double payloads retain their 64-bit pattern in
-- the signed JVM long carrier. No floating operation or decimal FP parser
-- participates, including for signed zero and NaN payloads.
staticFpPayload :: AstLiteral -> Either String LM.StaticArg
staticFpPayload literal = case literal of
  FloatBits bits -> LM.ArgWord . show <$> sourceBits 8 bits
  DoubleBits bits -> do
    bits64 <- sourceBits 16 bits
    let signed = if bits64 >= 9223372036854775808
          then bits64 - 18446744073709551616 else bits64
    pure (LM.ArgWord (show signed))
  _ -> Left "static FP payload requires FloatBits or DoubleBits"

-- | A source constructor field may consume only the matching FP literal.
-- The caller obtains this representation from the unique source constructor
-- declaration; neither the source field nor the literal is reclassified.
staticFpPayloadFor :: String -> AstLiteral -> Either String LM.StaticArg
staticFpPayloadFor "float" literal@FloatBits{} = staticFpPayload literal
staticFpPayloadFor "double" literal@DoubleBits{} = staticFpPayload literal
staticFpPayloadFor _ _ = Left "static FP literal disagrees with its source constructor field"

sourceBits :: Int -> String -> Either String Integer
sourceBits width bits
  | length bits /= width || not (all canonicalHex bits) =
      Left "static FP bits need exact-width lowercase hexadecimal"
  | otherwise = case readHex bits of
      [(value, "")] -> Right value
      _ -> Left "static FP bits are not hexadecimal"
  where
    canonicalHex c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')
