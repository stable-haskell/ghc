<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.13-r2 ByteArray# evidence

## BA-1 (Char width) — failing-first
- MemCheck reproducers P1/P1b/P1c/P1d match review tip b64eae73 probe values.
- RED log: `ba1-memcheck-RED.log` (Char→Word32: `0 0 0 0 65 0 0 0`, index/asChar=16961, 1-byte write throws).
- GREEN log: `ba1-memcheck-GREEN.log` after routing Char/AsChar through Word8; WideChar remains Word32.
- Corpus `ByteArrayChar` writes `'A'` at Char index 1 and WideChar `U+1F600` at element 1; catches 4-byte Char mutants.

## BA-2 — tool capture O0+O1 threaded
- `scripts/run_conformance.py --capture --features bytearray` (master harness).
- Every transcript: `rts=threaded`, command includes `-threaded`, no hand `note` key.
- Levels `-O0` and `-O1` for all 7 cases (14 transcripts). Distinct `captured_at` seconds across the run.

## BA-3 — wrong-answer shapes
- Char/WideChar: `ByteArrayChar`
- Signed Int8/16/32 + Float/Double LE + As* at offsets 1 then 3: `ByteArrayLEWidths`
- setByteArray# interior/exterior + overlap copy both dirs: `ByteArrayCopy`
- compare less/equal/greater via signum: `ByteArrayCompare` (always-0 mutant fails; expected 12)

## BA-4 — RO-8
- `ByteArrayCompare` writes every compared byte via `setByteArray#` before `compareByteArrays#`.

## BA-5 — conformance-check wire
- Makefile `conformance-check` runs validate/census/check-native/check-jvm for `exception,bytearray`.

## BA-7 — no profile edit
- `profiles/initial-profile.json` untouched. Endianness pinned by `ByteArray.NATIVE_ORDER = LITTLE_ENDIAN` and MemCheck `le-i32-bytes`.

## BA-8 — index×width overflow
- `elem()` uses `Math.multiplyExact`; overflows become `IndexOutOfBoundsException`.
- MemCheck `ba8-P5-indexWord32-overflow` RED then GREEN with BA-1 evidence logs.

## Spec / inventory
- Primops.java ByteArray Spec emitters present; Char#/WideChar# value lanes are
  `Rep.WORD` (matches `chr#`/`eqChar#` and frontend); digest pinned for 344 rows.
- `primops/**` and `generate_primops.py` **not** on tip (governor integrate).
- CompilerAbiCheck TABLE×Spec cross-check for ByteArray family.

## Gates (this tip)
- validate + census: 7 cases / 7 shapes
- check-native: see `check-native.log` (14/14 same)
- MemCheck: 173 cases after BA-1/BA-8
- check-jvm: see `check-jvm.log` / `ba-char-jvm.log` (Char fingerprint 131596551)

## Residuals (follow-ups BA-9..BA-16)
- Target-defined OOB/shrink/frozen rows; pinned resize semantics; payload() hook; inventory regen.
