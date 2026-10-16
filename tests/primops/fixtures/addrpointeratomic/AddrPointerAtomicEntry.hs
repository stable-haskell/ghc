-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module AddrPointerAtomicEntry (entry) where

import GHC.Exts

-- Compiled-Haskell acceptance for @atomicCasAddrAddr#@/@atomicExchangeAddrAddr#@.
--
-- Corpus: 8 cases x 2 observations (16 selectors). The argument is the packed
-- selector @n = caseIdx *# 2# +# observation@ with @caseIdx@ in @0..7@ and
-- @observation@ in @0..1@. Observation 0 returns the witness tag,
-- observation 1 the final cell tag. Tags identify pointer values without
-- comparing raw addresses (which differ across runs/hosts): @101@ is @t0@,
-- @202@ is @t1@, @-1@ is null. Out-of-contract @caseIdx@ values return
-- @-987654321#@.
--
-- Selector rows (observation 1 in parentheses):
--
-- * 0: CAS win, cell=t0 expect=t0 update=t1 (witness 101, final 202).
-- * 1: CAS loss, cell=t0 expect=t1 update=t1 (witness 101, final 101).
-- * 2: CAS null-win, cell=null expect=null update=t0 (witness -1, final 101).
-- * 3: CAS null-expect loss, cell=t0 expect=null update=t1
--   (witness 101, final 101).
-- * 4: exchange, cell=t0 update=t1 (witness 101, final 202).
-- * 5: exchange to null, cell=t0 update=null (witness 101, final -1).
-- * 6: exchange from null, cell=null update=t0 (witness -1, final 101).
-- * 7: CAS win reversed, cell=t1 expect=t1 update=t0
--   (witness 202, final 101).
--
-- Each worker allocates a fresh 8-byte cell plus two 16-byte targets inside
-- 'runRW#', tags the targets (101/202 at offset 0), initializes the cell
-- with a typed 'writeAddrOffAddr#' (which publishes the JVM F-A2 pointer
-- cell, so the witness decodes; native GHC stores the raw word), performs
-- exactly one pointer atomic, reads the witness and final tags through the
-- winning pointers (never the raw addresses), and returns a pure @Int#@.
--
-- Lifetime discipline: every 'Addr#' never escapes 'runRW#', never aliases
-- across workers, is never used concurrently, and never outlives its byte
-- array. All three pinned operands (cell, t0, t1) are explicitly kept alive
-- with 'touch#' sequenced after the final observation and before the pure
-- return; 'keepAlive#' is the IO counterpart (see KeepAlivePinned), 'touch#'
-- is the pure-'runRW#' spelling used here. No worker relies on implicit
-- liveness.
--
-- ByteArray-Pin/native concurrent interop (ADR 0022 D5) is NOT exercised
-- here and stays UNQUALIFIED, explicitly never UB. This corpus makes no new
-- sharing claim: each worker owns its arrays exclusively and sequentially.
{-# NOINLINE tagOf #-}
tagOf :: Addr# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagOf ptr s0 =
  case eqAddr# ptr nullAddr# of
    1# -> (# s0, (-1#) #)
    _# -> readIntOffAddr# ptr 0# s0

{-# NOINLINE runCas #-}
runCas :: Int# -> Int# -> Int# -> Int# -> Int#
runCas initSel expectSel updateSel observation =
  case runRW# (\s0 ->
    case newPinnedByteArray# 8# s0 of
      (# s1, cellArr #) ->
        case newPinnedByteArray# 16# s1 of
          (# s2, t0Arr #) ->
            case newPinnedByteArray# 16# s2 of
              (# s3, t1Arr #) ->
                let cell = mutableByteArrayContents# cellArr
                    t0 = mutableByteArrayContents# t0Arr
                    t1 = mutableByteArrayContents# t1Arr
                    selToAddr :: Int# -> Addr#
                    selToAddr s = case s of
                      0# -> nullAddr#
                      1# -> t0
                      _# -> t1
                    initial = selToAddr initSel
                    expect = selToAddr expectSel
                    update = selToAddr updateSel
                in case writeIntOffAddr# t0 0# 101# s3 of
                  s4 -> case writeIntOffAddr# t1 0# 202# s4 of
                    s5 -> case writeAddrOffAddr# cell 0# initial s5 of
                      s6 -> case atomicCasAddrAddr# cell expect update s6 of
                        (# s7, witness #) -> case tagOf witness s7 of
                          (# s8, witnessTag #) ->
                            case readAddrOffAddr# cell 0# s8 of
                              (# s9, finalPtr #) -> case tagOf finalPtr s9 of
                                (# s10, finalTag #) ->
                                  case touch# cellArr s10 of
                                    s11 -> case touch# t0Arr s11 of
                                      s12 -> case touch# t1Arr s12 of
                                        s13 -> case observation of
                                          0# -> (# s13, witnessTag #)
                                          _# -> (# s13, finalTag #)) of
    (# _, result #) -> result

{-# NOINLINE runXchg #-}
runXchg :: Int# -> Int# -> Int# -> Int#
runXchg initSel updateSel observation =
  case runRW# (\s0 ->
    case newPinnedByteArray# 8# s0 of
      (# s1, cellArr #) ->
        case newPinnedByteArray# 16# s1 of
          (# s2, t0Arr #) ->
            case newPinnedByteArray# 16# s2 of
              (# s3, t1Arr #) ->
                let cell = mutableByteArrayContents# cellArr
                    t0 = mutableByteArrayContents# t0Arr
                    t1 = mutableByteArrayContents# t1Arr
                    selToAddr :: Int# -> Addr#
                    selToAddr s = case s of
                      0# -> nullAddr#
                      1# -> t0
                      _# -> t1
                    initial = selToAddr initSel
                    update = selToAddr updateSel
                in case writeIntOffAddr# t0 0# 101# s3 of
                  s4 -> case writeIntOffAddr# t1 0# 202# s4 of
                    s5 -> case writeAddrOffAddr# cell 0# initial s5 of
                      s6 -> case atomicExchangeAddrAddr# cell update s6 of
                        (# s7, witness #) -> case tagOf witness s7 of
                          (# s8, witnessTag #) ->
                            case readAddrOffAddr# cell 0# s8 of
                              (# s9, finalPtr #) -> case tagOf finalPtr s9 of
                                (# s10, finalTag #) ->
                                  case touch# cellArr s10 of
                                    s11 -> case touch# t0Arr s11 of
                                      s12 -> case touch# t1Arr s12 of
                                        s13 -> case observation of
                                          0# -> (# s13, witnessTag #)
                                          _# -> (# s13, finalTag #)) of
    (# _, result #) -> result

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n0 =
  let caseIdx = n0 `quotInt#` 2#
      observation = n0 `remInt#` 2#
  in case caseIdx of
    0# -> runCas 1# 1# 2# observation
    1# -> runCas 1# 2# 2# observation
    2# -> runCas 0# 0# 1# observation
    3# -> runCas 1# 0# 2# observation
    4# -> runXchg 1# 2# observation
    5# -> runXchg 1# 0# observation
    6# -> runXchg 0# 1# observation
    7# -> runCas 2# 2# 1# observation
    _# -> (-987654321#)
