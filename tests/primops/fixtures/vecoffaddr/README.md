# VecOffAddr native-MEM Haskell corpus (MEM180)

STATUS: **blocked-on-producer-adoption**. The `.hs` files in this directory
are authored for review and parked unexecuted: zero GHC compilations or
executions of this vector Haskell were performed in the authoring lane
(forbidden blind retry). The scalar model (`VecOffAddrScalarModel.py`) and
its committed suite (`tests/primops/test_vecoffaddr_scalarmodel.py`) run
NOW (pure stdlib Python) and pin every arm's expected fold.

## Lineage (retained)

Base sources verified by full SHA-256 at authoring time:

- `jvm/rts/src/ghcjvm/rts/VecOffAddrOps.java`
  `d776c1a83a0ac406db48899c7542a0b1603f7447da71b10b382a44a681e6f249`
- `jvm/rts/test/ghcjvm/rts/VecOffAddrCheck.java`
  `22d4b5f510242fd5cd2101ee39eddf4440f4e00945d3282704fb22d7983327e2`
- `jvm/compiler/test/ghcjvm/compiler/VecOffAddrEmitCheck.java`
  `20e287056397f32533a39c6e51c615bef25f51ec51cec559af831a497a533916`

Narrow suites re-run green from this base at authoring time (OUTROOT
`/tmp/nmem-hs-out/logs/`): `vecoffaddr-checks 1438`,
`vecoffaddr-emit-checks 997`, `vecoffaddr refusals passed`
(4 fixture refusals + positive shapes pinned). The `registered` mode stays
red pre-wiring by design (coordinator-owned failing-first signal) and was
not run as a gate.

## Files

- `VecOffAddrSlice.hs` — 71 workers: 60 roundtrips (30 shapes x Reg/As,
  each exercising write+read+index of its concrete triple), 4 raw-pattern
  workers, 7 geometry-edge workers, plus shared `fillBytes`/`fold4` helpers.
- `VecOffAddrEntry.hs` — `entry :: Int# -> Int#`, arms 0-130 plus the default
  probe (`987654321#`).
- `VecOffAddrNativeMain.hs` — native oracle launcher (arms 0-131).
- `VecOffAddrScalarModel.py` — scalar-model differential driver (runnable
  now): bytearray simulation vs closed-form arithmetic on all 131 arms plus
  parked-source lints; emits `expected.json`, `coverage.json`, `lint.json`.
- `README.md` — this file.

Committed companions outside this directory:

- `tests/primops/test_vecoffaddr_scalarmodel.py` — 22-test suite (runnable
  now, discovered by `primops-check`).
- `tests/primops/reg_cases/vecoffaddr-nmem-hs.json` — reg case, status
  `wired-unproven`, all five Haskell legs `pending` with
  `blocked-on-producer-adoption` reasons (suite reports partial/skip, rc=0).

## Coverage

All 180 concrete vec-offaddr names appear in `VecOffAddrSlice.hs`
(machine-checked by the model's coverage lint, 180/180):

- 6 templates x 30 shapes: `index/read/write<E>X<N>OffAddr#` (regular,
  indices count vectors, `byteOffset = index*B`) and
  `index/read/write<E>OffAddrAs<E>X<N>#` (scalar-element indices,
  `byteOffset = index*S`).
- Geometry edges: negative-in-span regular (`W64x4` mid-token -1) and As
  (`-8`, `-1`), exact-start boundary (`I8x16` token+16, -1), exact-end
  regular/As (`F32x8` 3B array), reg1-alias-AsN (`I32x8`, same-span
  rewrites), As1 S-byte shift with exact-end witness.
- Raw patterns: `F32x4` qNaN payload/`-0.0`/`+0.0`/`-inf`, `F64x2` qNaN
  payload/`-0.0`, `I64x2` signed extrema, `W32x4` zero/all-ones/high-bit/
  mixed nibbles — all as exact lane bits through scalar lane stores and
  bit-exact scalar readback.

## Construction constraint (scalar only)

The backend implements the 180 vec-offaddr names plus the scalar OffAddr
rows, but NOT vector-construction primops (`broadcast/pack/unpack/insert`
are unimplemented — verified 0 hits in `primops/implemented-names.txt`).
Every worker therefore builds its vector operand without them: scalar
stores fill a span, a vector read/index loads it, vector writes move it to
witness spans, and scalar reads fold witness bytes/lanes into one `Int#`.
A dedicated test fails the suite if any construction primop is referenced
by corpus code. Post-adoption execution needs no new lanes beyond the
optional vector producer.

## Claim boundary

This corpus pins transfer, geometry, read/index agreement (F-P1), and
little-endian byte layout. Narrow-lane canonicalization (sign/zero
extension) is byte-invisible through a write/read roundtrip and stays owned
by the Java narrow codec legs (`VecOffAddrCheck` carrier equality), which
cover all 30 palettes. Out-of-bounds, overflow, profile/owner-refusal, and
lifted-intersection behavior likewise stay with the narrow suites: every
corpus span is in-bounds by construction (the JVM profile is F-B1
fail-closed while native bounds are unchecked, so faulting arms would
diverge by design and are absent).

## Run now (no GHC)

```sh
# Scalar model: 131/131 arms agree + all lints green, emits JSON to OUTROOT.
python3 tests/primops/fixtures/vecoffaddr/VecOffAddrScalarModel.py \
  --outroot /tmp/nmem-hs-out

# Committed suite (also runs under primops-check discovery).
python3 -m unittest tests.primops.test_vecoffaddr_scalarmodel -v

# Reg case parks cleanly (partial/skip, rc=0).
python3 tests/primops/reg_suite.py --case vecoffaddr-nmem-hs \
  --outroot /tmp/nmem-hs-out/regcase
```

## Run post-adoption (parked recipe, do not run before the gate)

Gate: coordinator-owned VEC admission/codegen wiring (incl. the `vec`
feature flag), `Primops.spec` registration of the 180 specs
(`VecOffAddrEmitCheck registered` green), and frontend vec-rep export.

1. Native oracle capture with the pinned GHC 9.14
   (`artifacts/native-ghc/manifest.json`):
   `VecOffAddrSlice.hs + VecOffAddrNativeMain.hs` at `-O1`, stdout lines
   `n fold` for arms 0-131; byte-compare folds against
   `/tmp/nmem-hs-out/expected.json`.
2. JVM FE builds of `VecOffAddrEntry.entry` at `-O0` and `-O1`
   (`VecOffAddrSlice.hs + VecOffAddrEntry.hs`).
3. Entry differentials `diff-O0`/`diff-O1` (native vs JVM, 131 arms +
   default probe; no UNDEF expected).
4. Convert the five `pending` legs in
   `tests/primops/reg_cases/vecoffaddr-nmem-hs.json` to heavy
   native/febuild/haskell-diff legs mirroring `offaddr.json`, and flip the
   case status per coordinator review.

## File inventory (sha256 at authoring)

- `VecOffAddrSlice.hs` (1331 lines)
  `ab05d8ec159280077abefbff25bc2d208efa88d62f54afa59d22ed8557fdb07a`
- `VecOffAddrEntry.hs` (171 lines)
  `195943934ce02497fda7c0df36f49da6d820a624ee1922e608ca28beb4b1a0ed`
- `VecOffAddrNativeMain.hs` (17 lines)
  `eeed9d3a405d66a1b8dc56d63f173805f4681a4f349d497c6056e211769ae23b`
- `VecOffAddrScalarModel.py` (528 lines)
  `1e79aaf96749d5da5d755a11365a8ae981c6b3f13fb4766cb70d1f914f553c0c`
- `tests/primops/test_vecoffaddr_scalarmodel.py` (210 lines)
  `c4b10172f46428c3cc82ec5f504005b80d5ef5f1d81fb7a2f20317d38189ef9b`
- `tests/primops/reg_cases/vecoffaddr-nmem-hs.json`
  `16696ba93cdfdbb21a7867159e99550e8d12310e52a81d1bcbe62410b3e87f6e`

(This README is excluded from its own inventory to avoid self-hash churn.)
