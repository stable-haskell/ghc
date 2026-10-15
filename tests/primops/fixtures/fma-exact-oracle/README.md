<!-- SPDX-License-Identifier: Apache-2.0 -->
# Exact scalar FMA oracle preparation

Status: source preparation only. No compiler, frontend, native executable or
JVM has run for this corpus. Inputs, selectors and observation policy are fixed
before execution. This adds no compatibility claim or vector-capture exception.
It neither imports nor edits VecFmaEdgeModel, its 193-row launcher, old oracles,
or JVM helpers. The future compiled vector consumer is still needed.

FmaExactOracle imports only GHC.Exts. Each result comes directly from one actual
pinned-GHC scalar FMA primitive. It does not reconstruct FMA with separately
rounded arithmetic, implement an IEEE evaluator, or consult JVM behavior.
FmaExactOracleNativeMain uses standard base printing and emits `selector value`
in decimal, one line per selector, with no trailer or aggregate.

## Stable selector map

There are 24 explicit triples per width, 2 widths and 4 variants: 192 scalar
cases. Each has a bits observation and a separate NaN flag: 384 observations.
One default-arm probe makes **385 printed rows**, selectors 0 through 384.

`n = 192*obs + 96*width + 24*variant + row`, where:

- `obs = 0`: canonicalized raw result bits; `obs = 1`: NaN flag (0 or 1).
- `width = 0`: Float/binary32; `width = 1`: Double/binary64.
- `variant = 0,1,2,3`: fmadd, fmsub, fnmadd, fnmsub respectively.
- `row = 0..23`: exact input triple in the table below.

Thus 0..95 are Float bits, 96..191 Double bits, 192..287 Float flags,
288..383 Double flags. Each 24-row block keeps variant order above.
Selector 384 returns -1. Every negative or >=384 entry argument also returns
-1; other out-of-range inputs are not printed. There is no selector masking.
The numeric selector preserves the complete case identity; nothing is folded.

## Observation policy fixed before capture

- For a NaN result, bits are exactly `0x7fc00000` (Float) or
  `0x7ff8000000000000` (Double). The paired flag is 1. NaN payload and sign
  are intentionally unconstrained, including after signaling inputs.
- Every non-NaN result, including finite values, subnormals, both zero signs
  and both infinities, keeps its exact raw bits. The paired flag is 0.
- Float bits are converted Word32# -> Word# -> Int#, zero-extended on the
  frozen 64-bit machine model. Double bits use Word64# -> Word# -> Int#;
  decimal values with bit 63 set are negative signed Int# bit patterns.
- Classification uses the scalar result's self-inequality. One entry call
  computes its result once. Bits and flag selectors are separate calls to
  the same deterministic case; flags are not inferred from oracle decimals.
- No rounding mode, NaN payload, native-vector parity, complete IEEE
  conformance, or JVM execution is qualified by these source files.

## Exact raw input triples

Each cell is `x,y,z` in hexadecimal, without `0x`. The source contains the same
literal triples as Word# values, then bitcasts each operand to the chosen width.
All four variants receive each triple unchanged. Hexadecimal spelling is raw
IEEE encoding, not a decimal conversion or expected-result table.

| Row | Purpose | Float x,y,z | Double x,y,z |
|---|---|---|---|
| 0 | product cancellation, negative z | 3f800001,3f7ffffe,bf800000 | 3ff0000000000001,3feffffffffffffe,bff0000000000000 |
| 1 | product cancellation, positive z | 3f800001,3f7ffffe,3f800000 | 3ff0000000000001,3feffffffffffffe,3ff0000000000000 |
| 2 | square residual | 3f800001,3f800001,bf800002 | 3ff0000000000001,3ff0000000000001,bff0000000000002 |
| 3 | halfway, even significand | 3f800000,3f800000,33800000 | 3ff0000000000000,3ff0000000000000,3ca0000000000000 |
| 4 | halfway, odd significand | 3f800001,3f800000,33800000 | 3ff0000000000001,3ff0000000000000,3ca0000000000000 |
| 5 | +0,+1,-0 | 00000000,3f800000,80000000 | 0000000000000000,3ff0000000000000,8000000000000000 |
| 6 | -0,+1,+0 | 80000000,3f800000,00000000 | 8000000000000000,3ff0000000000000,0000000000000000 |
| 7 | -0,-1,-0 | 80000000,bf800000,80000000 | 8000000000000000,bff0000000000000,8000000000000000 |
| 8 | +0,-1,-0 | 00000000,bf800000,80000000 | 0000000000000000,bff0000000000000,8000000000000000 |
| 9 | subnormal halfway | 00000001,3f000000,00000001 | 0000000000000001,3fe0000000000000,0000000000000001 |
| 10 | half min-subnormal | 00000001,3f000000,00000000 | 0000000000000001,3fe0000000000000,0000000000000000 |
| 11 | max-subnormal to min-normal | 007fffff,3f800000,00000001 | 000fffffffffffff,3ff0000000000000,0000000000000001 |
| 12 | subnormal residual | 00800000,3f000000,807fffff | 0010000000000000,3fe0000000000000,800fffffffffffff |
| 13 | deep underflow with -0 | 00800000,00800000,80000000 | 0010000000000000,0010000000000000,8000000000000000 |
| 14 | overflow cancellation | 7f7fffff,40000000,ff7fffff | 7fefffffffffffff,4000000000000000,ffefffffffffffff |
| 15 | overflow/cancellation mirror | 7f7fffff,40000000,7f7fffff | 7fefffffffffffff,4000000000000000,7fefffffffffffff |
| 16 | exact max-finite cancellation | 7f7fffff,3f800000,ff7fffff | 7fefffffffffffff,3ff0000000000000,ffefffffffffffff |
| 17 | infinity times zero | 7f800000,00000000,3f800000 | 7ff0000000000000,0000000000000000,3ff0000000000000 |
| 18 | opposite infinities | 7f800000,3f800000,ff800000 | 7ff0000000000000,3ff0000000000000,fff0000000000000 |
| 19 | negative infinity operand path | ff800000,bf800000,ff800000 | fff0000000000000,bff0000000000000,fff0000000000000 |
| 20 | quiet NaN in x | 7fc12345,40000000,3f800000 | 7ff8123456789abc,4000000000000000,3ff0000000000000 |
| 21 | signaling NaN in y | 3f800000,7f800001,bf800000 | 3ff0000000000000,7ff0000000000001,bff0000000000000 |
| 22 | negative quiet NaN in z | 3f800000,40000000,ffc54321 | 3ff0000000000000,4000000000000000,fff8fedcba987654 |
| 23 | asymmetric signed finite | bfc00000,40100000,3f400000 | bff8000000000000,4002000000000000,3fe8000000000000 |

Rows 0 and 1 are sign mirrors so cancellation is exercised for every variant.
With u = 2^-23 (Float) or 2^-52 (Double), their product is exactly 1-u^2;
rounding the multiplication first loses that residual. Row 2 uses
(1+u)^2-(1+2u), another cancellation discriminator. Rows 14 and 15 put the
exact product outside the destination range before cancellation. These are
input-design rationales, not recorded native outcomes.

## Qualification still pending

Pinned source: GHC 9.14 revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`.
`compiler/GHC/Builtin/primops.txt.pp:1507-1531` declares the eight scalar
primops; the bitcast signatures are at 1286-1292 and 1456-1462. Primitive
variants are x*y+z, x*y-z, -x*y+z, -x*y-z, each with one final rounding.
These descriptions do not implement the oracle: all eight calls are direct.

After a coordinator heavy-slot grant, compile the native launcher with the
matching pinned GHC at O0 and O1 with `-mfma`, under the existing resource and
sandbox wrappers. Capture exact commands, tool/source hashes, outputs and
runtime environment. Inspect final STG to establish all eight primitive sites
survive with runtime operands. NOINLINE on input selection, operation helpers
and observations is source intent; survival has not been measured.
Do not use fast-math flags or assume an unqualified C-library fallback is IEEE
exact. Do not change the triples, comparison policy or expected outputs after
observing a failure to make it pass. A later vector consumer must independently
show every observed lane reaches its matching scalar row; this corpus alone
does not establish that transport or any vector backend's correctness.
