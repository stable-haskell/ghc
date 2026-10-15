<!-- SPDX-License-Identifier: Apache-2.0 -->
# Exact scalar FMA oracle

Status: the fixed 385 observations now have qualified independent scalar-native
O0/O1 captures and ordinary scalar producer captures on the pinned GHC profile.
`native-exact385.expected` preserves the exact native bytes, promoted before any
target JVM execution. Inputs, selectors and observation policy were sealed at
commit `68846bcb8210867e076870bce91c7f1933ef4bdf` before capture and remain
unchanged. Preparation-only comments in those immutable Haskell sources record
their earlier sealing state; the current evidence is recorded below.

This adds no native-vector, JVM, registration or compatibility qualification,
and no vector-capture exception. It neither imports nor edits VecFmaEdgeModel,
its 193-row launcher, older oracles or JVM helpers. The separate vector consumer
preparation still needs its actual producer and execution evidence.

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

## Native qualification, 2026-10-15

Pinned source: GHC 9.14 revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`.
`compiler/GHC/Builtin/primops.txt.pp:1507-1531` declares the eight scalar
primops; the bitcast signatures are at 1286-1292 and 1456-1462. Primitive
variants are x*y+z, x*y-z, -x*y+z, -x*y-z, each with one final rounding.
These descriptions do not implement the oracle: all eight calls are direct.

The corrected six-command attempt passed native compile/run at **both `-O0`
and `-O1`, with `-mfma`**, and ordinary frontend captures at both levels. Each
native run produced exactly 385 rows, byte-identical between levels. All eight
named scalar FMA sites survived with runtime operands in both native final-STG
dumps. Each ordinary JSTG document passed the full document validator and
contained exactly one site for each of the eight operations: three `float`
operands and one `float` result, or three `double` operands and one `double`
result. The captured entry is `[int] -> [int]` in both documents.

The native target is the pinned GHC's AArch64 Darwin profile; the promotion
host observed using pinned Python 3.12.14 was Darwin arm64, kernel 25.5.0.
Captured documents identify GHC 9.14, ordinary `ghc-jvm-frontend 0.1`,
`stable-ghc-9.14`, JSTG ABI `jstg-2.2-draft`, `jvm64`, word_bits 64.
No `--jstg-only`, LLVM overlay or fast-math flag was used.

All native compiles used `-no-user-package-db -package-env -`, the pinned
libiconv search path, `-mfma -ddump-stg-final -Wall -Werror -fforce-recomp`,
`-threaded -rtsopts`, snapshot input and product directories, and
`+RTS -N1 -M256M -RTS`. Native executables ran with the same RTS flags.
Ordinary frontend invocations used explicit `--ghc-libdir` pointing to the
pinned GHC libdir, `--jstg-out`, the same package isolation, libiconv path,
`-mfma -Wall -Werror -fforce-recomp`, `-O0` or `-O1`, and `-no-link`.
Complete argv vectors and resource observations are retained in the bound
receipts below. Final-STG output was captured on stdout, not dumped to files.

| Phase | Result | Wall seconds |
|---|---|---:|
| native compile O0 | PASS | 25.926 |
| native run O0 | PASS, 385 rows | 8.062 |
| native compile O1 | PASS | 10.329 |
| native run O1 | PASS, identical 385 rows | 2.071 |
| ordinary frontend O0 | PASS | 7.594 |
| ordinary frontend O1 | PASS | 8.479 |

The corrected attempt took **63.327 seconds overall**, with 62.461 seconds
summed command wall time and sampled peak process-group RSS **317.3 MiB**.
These are observations from one attempt, not a benchmark. Commands ran under
the existing network-denied sandbox with per-command 90-second wall,
60-second CPU, 512-MiB process-group RSS, 24-process, 256-MiB product and
2-MiB-per-stream caps. Separate producer validation passed; its resource
receipt records 1.096 seconds wall time. Both receipts record their owned
process groups absent after cleanup.

The first attempt's dump-file setup failure remains preserved. The correction
removed only `-ddump-to-file` and `-dumpdir`, retaining `-ddump-stg-final` in
bounded captured streams. It did not change Haskell source, input triples,
observation policy, expected results or sandbox permissions. This is no Nix
packaging or general toolchain-qualification claim.

## Exact source, tool and receipt bindings

The Root-owned capture cache is
`/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0024-root-fma-exact-oracle/.cache/root-fma-exact-oracle-dumpstdout-20261015`.
Its unmodified receipts and raw captures remain outside Git; only the controlled
385-row observation fixture is promoted here.

| Source or tool | SHA-256 |
|---|---|
| FmaExactOracle.hs, source commit 68846bcb | `3b221105d9addca259b6d68252804af088c39e15a74b20798c0d26664cc429dc` |
| FmaExactOracleNativeMain.hs, source commit 68846bcb | `d55282fcd664978e6dfdd982aea191ef2c29fe59915337f6d0fcbc5b688491fd` |
| pinned GHC executable, store yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` |
| ordinary frontend executable | `ebd31c5ced3ef1b44b9c444ff55f0048fcae1efb574963e361288fcc1aa6332b` |
| pinned Python 3.12.14 | `d5f14903a8b6e91546cb6928a1b92845ba30369ad37f87a7fd2297eefb457c44` |
| pinned clang wrapper 21.1.8 | `e9df60878ae974e7c475fd921f33cc819c04e569c2162e38b0070ef31edba68d` |
| scripts/jvm_sandbox.py | `26bf79cb8e940b85f3bcef16f2d7eee76bc513c444c9cf1232084643e43b0b58` |

`config.json` retains exact executable paths and source/tool bindings, SHA-256
`9e906bc16589178f8ee61671428e602259c5d644053112680b7d4aab6d2370d5`.

| Receipt or captured artifact | SHA-256 |
|---|---|
| corrected combined-result.json | `83a11948bea3bd0f3f6e5ec203c029954a43459fbfcb8eae48653f3662f580b5` |
| producer-validation.json, including full validator/source bindings | `522dcd4c3fd137d0e0326c669ef764be0694f9efca19a83177e93c6b80def68e` |
| native-exact385.txt, copied byte-for-byte to native-exact385.expected | `4756a38eb9164cced1203610dc6d55298dc3cdc87bf88947eb9f1f614666ca1d` |
| O0 FmaExactOracle.jstg.json | `34c7604d3398944e2a5fd4da39310c9f9b51f7c04bd420fd207dde9ec8a42986` |
| O1 FmaExactOracle.jstg.json | `d11477b1d2b0efc821efd4ae479992f082584eee93c6da1e9935e54456c411db` |
| O0 native final-STG stdout | `162949dc62d03c9de166093cbbf9203623a9fd9a3a63080d67f9f0c7491f6a94` |
| O1 native final-STG stdout | `4496c1aba1286f1097d427b409b697a4e99c2cbdfafbc46f3c4021ec28cf4631` |
| first-attempt combined-result.json, sibling root-fma-exact-oracle-20261015 cache | `94e43332b23a55ae2a6fcab81e83b20026e7ee74c4bf9be2daf05ef2c88e05a6` |

## Protected expectation and future vector comparison

`native-exact385.expected` is a controlled independent scalar-native expectation:
**4239 exact bytes, 385 LF-terminated ASCII rows**, canonical decimal `index value`
columns, indices 0..384 in order, Float-bit rows zero-extended to unsigned Word32,
Double-bit rows signed Int64 patterns, 192 separate 0/1 NaN flags with their fixed
canonical bit words, and final `384 -1`. It was captured independently before any
target JVM execution, not derived from target output or a JVM FMA helper.

The target implementation must never rewrite this expectation, the input tables
or the observation policy to accommodate a mismatch. Preserve both original
native captures and failed target output. A proposed oracle correction requires
independent evidence and a separately authorized decision; target failures do not
authorize regenerating the expected file.

The source-prepared consumer at commit
`1a9f26b4dc092be6fd2dcce9a407e4a2541684c7` uses its own Java shape/selector map
for the separate `FmaExactVector` corpus. For all 8064 vector observations it
looks up scalar index `192*obs + 96*width + 24*variant + ((baseRow+lane)%24)`;
the vector default selector 8064 maps to scalar default row 384. It does not
trust target `scalarSelector` or an aggregate. Main owns the independent
pre-target expansion into 8065 expected rows and future reg-suite wiring.

Actual vector producer-route adoption, per-lane compiled execution and JVM
agreement remain pending. This scalar evidence qualifies no native-vector
parity, registration, compatibility profile, complete IEEE behavior or release.
