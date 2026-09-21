<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.13-r3 ByteArray# evidence (BB-1..BB-3)

- Branch: `agent/grok/w1.13-bytearray-r3`
- Base tip (not amended): `eb1447d7`
- Authority: `coord/verdicts/W1.13-r2-eb1447d7.md` (DO-NOT-INTEGRATE; focused r3)
- BA-1 kept closed (1-byte Char / 4-byte WideChar).

## BB-1 — SPEC_ABI × CompilerAbiCheck

`Primops.SPEC_ABI = "ghc-jvm-spec-w1.13"` and `CompilerAbiCheck` expect the same
id in one commit. `compiler-abi.log`: `ok spec: ABI id`. GOAL-0024 freeze text
re-pin remains governor-owned at integrate (MV-5).

## BB-2 — cross-width corpus + replayable mutants RED

Corpus:
- `ByteArrayLEWidths`: write Word16/Int16/Float/Double/AsWord16/Word64/Int64/Int/Word;
  read back via **Word8 dumps** (incl. Float `0x80`/`0x3f`, Double `0xf0`) plus
  typed Float/Double/Int64/Int/Word reads. Expected `105799952348839391`.
- `ByteArrayCompare`: unsigned compare of `0x05` vs `0x80` at offset 3; equal
  slice at offset 3 while byte 0 differs (offset-ignoring mutant fails). Expected `12`.

Replayable patches: `scripts/bytearray_mutations/*.patch`  
Make target: `make bytearray-mutation-check`  
Probe: `ghcjvm.rts.ByteArrayCorpusProbe` (mirrors fingerprints; gated via `goal0011-tests`).

| Mutant | Result |
|---|---|
| float-noop | RED-ok |
| float-width-8 | RED-ok |
| float-width-2 | RED-ok |
| double-noop | RED-ok |
| as-word16-be | RED-ok |
| as-word16-scaled-off | RED-ok |
| int16-width-1 | RED-ok |
| int16-be | RED-ok |
| compare-signed | RED-ok |
| compare-ignore-off | RED-ok |
| char-4byte | RED-ok (also BB-3) |

Logs under `mutants/*.log` / `*.verdict`. Tip probe GREEN; `bytearray-mutation-check: 11 mutants RED`.

## BB-3 — Char `--check-jvm` RED under 4-byte accessor

Applied `char-4byte.patch` into a scratch RTS jar, swapped
`.build/jvm/ghc-jvm-rts.jar`, ran `--check-jvm --features bytearray`.

FACT (`ba-char-jvm-RED.log`):
- `bytearray/ByteArrayChar -O0: DIFFERENT (132110338)`
- `bytearray/ByteArrayChar -O1: DIFFERENT (132110338)`
- expected remains `131596551` (matches reviewer sim 132110338 vs 131596551).

Jar restored after the run. Tip `check-jvm.log` is GREEN (14/14 same).

## Gates (this tip)

- `make compiler-test` — ABI id ok
- `make bytearray-mutation-check` — 11 RED
- `--capture` / `--check-jvm` bytearray — see logs
- BA-1 MemCheck parent-red/green retained from r2 evidence dir

## Follow-ups (note only; BB-4..BB-16)

BB-4 Copy fingerprint packing; BB-5 inventory regen at integrate; BA-9
target-defined; BA-10 pinned resize; BA-12 slice; BA-13 `payload()` seam;
BA-15/16 per round-1.
