<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.13-r4 ByteArray# evidence (BC-1..BC-4)

- Branch: `agent/grok/w1.13-bytearray-r4`
- Start tip (cherry-pick stack, not amended): `d94be2aa`
- DNI parent: `65fec962` / `coord/verdicts/W1.13-r3-65fec962.md`
- Base master: `d026d413`
- INTEGRATE FREEZE: tip frozen + READY only (no integrate)

## BC-1 — W1.13-only stack + trailers

`git log d026d413..HEAD` is only W1.13 commits (no pre-reword `4a86bde5`/`6e0b771c`).
Every `jvm/rts` / `jvm/compiler` commit has `Goal-0005-Category: none`.
Makefile has no conflict markers; `conformance-mutation-check` coexists with other families.

## BC-2 — CM is the only kill channel

- Patches: `conformance/mutants/bytearray/*.patch` (21) + `MIN=1`
- Kill gate: `make conformance-mutation-check FEATURE=bytearray`
- Full log: `conformance-mutation-check.log` and per-mutant files under `mutants/`
- Deleted: `scripts/bytearray_mutations/`, `scripts/bytearray_mutation_check.py`,
  Makefile `bytearray-mutation-check`
- `ByteArrayCorpusProbe` remains as a unit test under `goal0011-tests` only
  (not mutant evidence)

## BC-3 — 32-bit coverage restored

`ByteArrayLEWidths` again exercises:

- `writeInt32Array#` / `readInt32Array#` (minBound at element 8; LE bytes 32/35)
- `writeWord8ArrayAsWord32#` / `readWord8ArrayAsWord32#` at odd offset 11;
  LE dump `04 03 02 01` for `0x01020304`
- Recapture `-O0`/`-O1` threaded (expected fingerprint unchanged:
  `105799952348839391`)

## BC-4 — Mut3 survivors killed (or equivalent)

Corpus changes vs r3:

- Word16 write at **element index 1** (kills `w16-width1`)
- Word64/Int/Word **LSB+MSB** Word8 dumps (kills symmetric BE / width-4)
- Compare: unequal offsets `fc@3` vs `fe@4`; length-2 equal with differ at byte 2
  (kills `cmp-bo-uses-ao`, `cmp-len-plus1`)

### Equivalence justifications (one line each)

- **i64-BE** (value `-1`): `Long.reverseBytes(-1L) == -1L` and all payload bytes stay
  `0xFF`, so symmetric BE is observationally identical on this corpus row.
- **set-noop** (Compare): JVM zero-init + later Word8 writes make the Compare
  fingerprint independent of the initial `setByteArray# 5` fill; Copy still
  discriminates set-noop.

## Gates

- `--validate` / `--census` bytearray: 7 cases / 7 shapes
- `--check-jvm --features bytearray`: 14/14 same
- `make conformance-mutation-check FEATURE=bytearray`: see log (all RED-ok, exit=1)
- Probe unit: GREEN (fingerprint mirror only)

## Follow-ups (non-blocking)

BC-5 mutation target placement; BC-6 typed reads print values; BC-7 no hand jar
swaps; BB-4 Copy fingerprint; BB-5 governor names regen; BA-13 payload() hook.
