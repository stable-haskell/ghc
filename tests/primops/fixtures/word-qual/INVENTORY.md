# word-qual registered-op inventory (Goal 0024, base 98baa195)

Scope: the 34 bit operations registered in
`jvm/compiler/src/ghcjvm/compiler/Primops.java` at base `98baa195` —
population count, leading/trailing zero counts, byte swap, bit reverse,
and parallel deposit/extract, at widths 8/16/32/64/word — qualified
through the six EXISTING check drivers. All rows are plain emitters
(`codegen_owned=false`, `control_effect=false`, `parks=false`) claimed
in `primops/families/word.json`.

Reps: `WORD` = `Word#` word-lane long; `WORD64` = `Word64#` word-lane
long (pinned 64-bit machine model: physically the same lane).

## Wide unary bit ops (10) — WordBitOpsCheck / WordBitSlice

Spec shape: `(1, 1, [WORD], [WORD])`. Slice entries take `Int#` and
return `Int#` over the launcher's one-word protocol.

| primop | family claim | slice entry | corpus |
|---|---|---|---|
| `popCnt8#` | `PopCnt8Op` | `population8` | `unary-word-inputs.txt` (20) |
| `popCnt16#` | `PopCnt16Op` | `population16` | same |
| `popCnt32#` | `PopCnt32Op` | `population32` | same |
| `popCnt#` | `PopCntOp` | `population` | same |
| `clz#` | `ClzOp` | `leading` | same |
| `ctz#` | `CtzOp` | `trailing` | same |
| `byteSwap16#` | `BSwap16Op` | `swap16` | same |
| `byteSwap32#` | `BSwap32Op` | `swap32` | same |
| `byteSwap#` | `BSwapOp` | `swap` | same |
| `bitReverse#` | `BRevOp` | `reverseBits` | same |

Corpus lines: `ENTRY SIGNED_INPUT SIGNED_OUTPUT`, 200 lines.
Note: narrow swaps mask to the low 16/32 result bits (`and#` in the
slice); the check applies the same `observable` masking. There is no
`byteSwap8#` primop (single-byte swap is the identity).

## Narrow clz/ctz (6) — WordBitNarrowCheck / WordBitNarrowSlice

Spec shape: `(1, 1, [WORD], [WORD])`. Only the low 8/16/32 input bits
count; contaminated high bits must not leak into the result.

| primop | family claim | slice entry | corpus |
|---|---|---|---|
| `clz8#` | `Clz8Op` | `leading8` | `unary-narrow-inputs.txt` (24) |
| `clz16#` | `Clz16Op` | `leading16` | same |
| `clz32#` | `Clz32Op` | `leading32` | same |
| `ctz8#` | `Ctz8Op` | `trailing8` | same |
| `ctz16#` | `Ctz16Op` | `trailing16` | same |
| `ctz32#` | `Ctz32Op` | `trailing32` | same |

Corpus lines: `ENTRY SIGNED_INPUT SIGNED_OUTPUT`, 144 lines.

## Narrow bit-reverse (3) — WordBitReverseCheck / WordBitReverseSlice

Spec shape: `(1, 1, [WORD], [WORD])`. Reversal is within the low
8/16/32 bits; the check masks with the same `observable` rule.

| primop | family claim | slice entry | corpus |
|---|---|---|---|
| `bitReverse8#` | `BRev8Op` | `reverse8` | `unary-narrow-inputs.txt` (24) |
| `bitReverse16#` | `BRev16Op` | `reverse16` | same |
| `bitReverse32#` | `BRev32Op` | `reverse32` | same |

Corpus lines: `ENTRY SIGNED_INPUT SIGNED_OUTPUT`, 72 lines.

## Wide pdep/pext (2) — PdepPextCheck / PdepPextSlice

Spec shape: `(2, 1, [WORD, WORD], [WORD])`. Argument order is
`(src, mask)`, matching GHC's BMI2 deposit/extract.

| primop | family claim | slice entry | corpus |
|---|---|---|---|
| `pdep#` | `PdepOp` | `deposit` | `pairs-pdep-inputs.txt` (33) |
| `pext#` | `PextOp` | `extract` | same |

Corpus lines: `ENTRY UNSIGNED_SRC UNSIGNED_MASK UNSIGNED_OUTPUT`,
66 lines.

## Narrow pdep/pext (6) — NarrowPdepPextCheck / NarrowPdepPextSlice

Spec shape: `(2, 1, [WORD, WORD], [WORD])`. Deposit/extract touch the
low 8/16/32 bits only; mask/source bits at or above the width are
ignored and upper result bits are zero.

| primop | family claim | slice entry | corpus |
|---|---|---|---|
| `pdep8#` | `Pdep8Op` | `deposit8` | `pairs-narrow-pdep-inputs.txt` (77+64) |
| `pdep16#` | `Pdep16Op` | `deposit16` | same |
| `pdep32#` | `Pdep32Op` | `deposit32` | same |
| `pext8#` | `Pext8Op` | `extract8` | same |
| `pext16#` | `Pext16Op` | `extract16` | same |
| `pext32#` | `Pext32Op` | `extract32` | same |

Native corpus lines: `ENTRY SRC MASK OUTPUT` (unsigned), 846 lines per
O-level (6 ops x 141 pairs). This check has no `--native-corpus` mode;
phase 2 replays the native file via `--emitter-corpus` (emitter) and
`--haskell` (program artifact).

## Word64 lanes (7) — Word64BitOpsCheck / Word64Slice

Unary count ops return `Word#`; wide ops stay in `Word64#`.

| primop | Spec shape | family claim | slice entry | corpus |
|---|---|---|---|---|
| `popCnt64#` | `(1, 1, [WORD64], [WORD])` | `PopCnt64Op` | `popcount64` | `unary-word64-inputs.txt` (26) |
| `clz64#` | `(1, 1, [WORD64], [WORD])` | `Clz64Op` | `leading64` | same |
| `ctz64#` | `(1, 1, [WORD64], [WORD])` | `Ctz64Op` | `trailing64` | same |
| `byteSwap64#` | `(1, 1, [WORD64], [WORD64])` | `BSwap64Op` | `bswap64` | same |
| `bitReverse64#` | `(1, 1, [WORD64], [WORD64])` | `BRev64Op` | `brev64` | same |
| `pdep64#` | `(2, 1, [WORD64, WORD64], [WORD64])` | `Pdep64Op` | `deposit64` | `pairs-pdep-inputs.txt` (33) |
| `pext64#` | `(2, 1, [WORD64, WORD64], [WORD64])` | `Pext64Op` | `extract64` | same |

Corpus lines unsigned, 196 lines (5x26 + 2x33).

## Check-driver mode map (existing, base 98baa195)

| check | default | `--native-corpus` | `--program JAR` | other |
|---|---|---|---|---|
| `WordBitOpsCheck` | emitter verify | yes | yes (links `WordBitSlice`) | — |
| `WordBitNarrowCheck` | emitter verify | yes | yes (links `WordBitNarrowSlice`) | — |
| `WordBitReverseCheck` | emitter verify | yes | yes (links `WordBitReverseSlice`) | — |
| `PdepPextCheck` | emitter verify | yes | yes (links `PdepPextSlice`) | — |
| `Word64BitOpsCheck` | emitter verify + refusal probes | yes | yes (links `Word64Slice`) | `--registered` (Spec shapes) |
| `NarrowPdepPextCheck` | emitter verify | NO | NO | `--emitter-corpus NATIVE`, `--registered`, `--haskell PROGRAM NATIVE` (links `NarrowPdepPextSlice`) |

## Excluded from this scope (explicit)

- `timesWord2#` / `mulIntMayOflo#`: other delivered slices (see
  `/tmp/TIMESWORD2-REPORT.md`, `/tmp/INT-MAYOFLO-REPORT.md`); both are
  unregistered at base 98baa195 (no `Primops.java` row, no family
  claim). Not duplicated here.
- Registered Word arithmetic/compare/shift/conversion ops
  (`plusWord#`, `minusWord#`, `timesWord#`, `quotWord#`, `remWord#`,
  `quotRemWord#`, `addWordC#`, `subWordC#`, `plusWord2#`,
  `quotRemWord2#`, `and#`/`or#`/`xor#`/`not#`, shifts, `eq/ne/lt/le/gt/geWord#`,
  `int2Word#`/`word2Int#`): owned by other qual lanes, not bit ops.
- Sized `Word64` arithmetic (`quotWord64#`, `remWord64#`, sized shifts):
  `SizedFamily`/Integer lane, not bit ops.
- `castDoubleToWord64#` / `castWord64ToDouble#`: float-conversion lane.
- Array `Word64` ops (`index/read/writeWord64Array#`, …): memory lane.
