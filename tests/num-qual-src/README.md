<!-- SPDX-License-Identifier: Apache-2.0 -->
# num-qual-src: signed Int boundary sources (PREP, source-only)

Goal 0024 numeric qual-source PREP, new lineage. Standalone `Main` Haskell
sources (`base` only, deterministic `TAG=value` stdout) for the future
differential corpus. Source-only deliverable: **ZERO execution performed**.
All predictions below are marked **UNVERIFIED** by design; the coordinator
owns compilation and runs.

Assumptions: 64-bit `Int` (`finiteBitSize == 64`, two's complement wrap for
`+`/`-`/`*`/`negate`). Every program is total: division by zero is guarded,
shifts stay in the defined range (see open questions).

## Cases

### 1. `IntExtrema.hs` — extrema, width, negation

Intent: anchor `minBound`/`maxBound`, bit width, and `negate`/`abs`/`signum`
at the low edge.

Why boundary: `-minBound` is unrepresentable; wrap-vs-exception decides the
negation edge. Width fixes every other prediction in this directory.

Predicted stdout (UNVERIFIED):

```text
INT_BITS=64
INT_MIN=-9223372036854775808
INT_MAX=9223372036854775807
INT_MIN_AS_INTEGER=-9223372036854775808
INT_MAX_AS_INTEGER=9223372036854775807
NEG_MIN=-9223372036854775808
NEG_MAX=-9223372036854775807
ABS_MIN=-9223372036854775808
SIGNUM_MIN=-1
```

### 2. `IntWraparound.hs` — add/sub/mul overflow

Intent: pin two's complement wraparound for `+`/`-`/`*` at extrema, each row
paired with the exact `Integer` reference.

Why boundary: `maxBound+1`, `minBound-1`, double-extrema sums, and
`maxBound*maxBound`/`minBound*minBound`/`minBound*(-1)` are the smallest
inputs whose true results leave the `Int` range.

Predicted stdout (UNVERIFIED):

```text
ADD_HI_1 int=-9223372036854775808 integer=9223372036854775808
SUB_LO_1 int=9223372036854775807 integer=-9223372036854775809
ADD_HI_HI int=-2 integer=18446744073709551614
ADD_LO_LO int=0 integer=-18446744073709551616
SUB_LO_HI int=1 integer=-18446744073709551615
MUL_HI_2 int=-2 integer=18446744073709551614
MUL_LO_2 int=0 integer=-18446744073709551616
MUL_HI_HI int=1 integer=85070591730234615847396907784232501249
MUL_LO_LO int=0 integer=85070591730234615865843651857942052864
MUL_LO_NEG1 int=-9223372036854775808 integer=9223372036854775808
```

### 3. `IntDivision.hs` — division edges, zero guarded

Intent: pin `quot`/`rem`/`quotRem`/`div`/`mod`/`divMod` for `minBound/(-1)`,
anchor trunc-vs-floor sign rules with `7/(-3)`, keep zero-division total.

Why boundary: `minBound/(-1)` overflows (true result `2^63`); `quot` vs `div`
rounding and zero-divisor exceptions are the classic differential traps.

Predicted stdout (UNVERIFIED):

```text
QUOT_MIN_NEG1=-9223372036854775808
REM_MIN_NEG1=0
QUOTREM_MIN_NEG1=(-9223372036854775808,0)
DIV_MIN_NEG1=-9223372036854775808
MOD_MIN_NEG1=0
DIVMOD_MIN_NEG1=(-9223372036854775808,0)
QUOT_MAX_NEG1=-9223372036854775807
REM_MAX_NEG1=0
QUOT_7_NEG3=-2
REM_7_NEG3=1
DIV_7_NEG3=-3
MOD_7_NEG3=-2
QUOT_1_0=guarded:DivideByZero
REM_1_0=guarded:DivideByZero
DIV_1_0=guarded:DivideByZero
MOD_1_0=guarded:DivideByZero
```

Zero rows print `guarded:DivideByZero` instead of throwing; unguarded
`quot`/`rem`/`div`/`mod` by zero is documented to throw `DivideByZero`.

### 4. `IntBitCounts.hs` — popCount/CLZ/CTZ on 0/-1/extrema

Intent: pin `popCount`, `countLeadingZeros`, `countTrailingZeros` on
all-zero, all-one, one-bit, and single-edge values.

Why boundary: `0` (all zero), `-1` (all one), `minBound` (only top bit),
`maxBound` (all but top bit) exhaust the count extremes; `1` anchors low-bit.

Predicted stdout (UNVERIFIED):

```text
INT_BITS=64
V=0 CLZ=64 CTZ=64 POP=0
V=-1 CLZ=0 CTZ=0 POP=64
V=1 CLZ=63 CTZ=0 POP=1
V=-9223372036854775808 CLZ=0 CTZ=63 POP=1
V=9223372036854775807 CLZ=1 CTZ=0 POP=63
```

### 5. `IntBitOps.hs` — and/or/xor/complement/shift/testBit

Intent: pin bitwise `and`/`or`/`xor`/`complement`, defined-range shifts, and
`testBit` at extrema. Shifts stay defined: `shiftL`/`shiftR` in `[0,63]`,
`shift` in `[-63,63]` (negative `shift` = opposite direction).

Why boundary: extrema pairs (`0x8000...` vs `0x7FFF...`) flip every AND/OR/XOR
bit class; shift amounts `0`/`62`/`63` and `-1`/`-2` hit the top-bit and
sign-extension edges without entering undefined territory.

Predicted stdout (UNVERIFIED):

```text
INT_BITS=64
AND_LO_HI=0
OR_LO_HI=-1
XOR_LO_HI=-1
AND_HI_NEG1=9223372036854775807
OR_LO_0=-9223372036854775808
COMP_0=-1
COMP_NEG1=0
COMP_LO=9223372036854775807
COMP_HI=-9223372036854775808
SHL_1_0=1
SHL_1_62=4611686018427387904
SHL_1_63=-9223372036854775808
SHR_NEG1_63=-1
SHR_LO_63=-1
SHR_HI_62=1
SHIFT_8_NEG2=2
SHIFT_NEG8_NEG2=-2
SHIFT_1_63=-9223372036854775808
SHIFT_1_NEG1=0
TESTBIT_LO_63=True
TESTBIT_HI_63=False
TESTBIT_NEG1_0=True
TESTBIT_0_0=False
```

## Open questions (for coordinator/oracle, not decided here)

1. Width: 32-bit vs 64-bit `Int`? All predictions assume 64-bit.
2. `minBound quot/div (-1)`: wrap to `minBound` (predicted) vs exception?
3. `rem`/`mod` of `minBound` by `-1`: `0` (predicted) in both trunc and floor?
4. Shifts: `Data.Bits` documents out-of-range (`>=` width, negative
   `shiftL`/`shiftR`) as undefined. What does native GHC actually do
   (mask, zero, platform-specific)? This corpus intentionally omits them.
5. `shiftR` on negative `Int`: arithmetic (sign-extending, predicted) on all
   supported GHC/JVM paths?
6. `popCount`/`CLZ`/`CTZ` on signed `Int`: two's complement view (assumed)?
   `CTZ 0 == width`?
7. `succ maxBound` / `pred minBound`: omitted to keep programs total;
   future corpus decides whether to add them (wrap vs throw).
8. `abs minBound`: wrap to `minBound` (predicted) vs exception?
9. `testBit` out of range: undefined per docs; kept in range here.

## Constraints honored

- New files only under `tests/num-qual-src/`; no edits elsewhere.
- `base` only, standalone `Main`, deterministic stdout tags.
- No compilation, no runs, no output claims, no tolerances, no permanence
  claims. Predictions are UNVERIFIED until the coordinator executes them.
