# PrimFloatEncode native oracle capture — INT64_MIN analysis (Goal 0028)

SPDX-License-Identifier: Apache-2.0

Agent distinction: NEW agent. Prep lineage is file copy ONLY: the three
seed files were copied from the prep worktree
(subagent-...-01a1424e-.../tests/primops/fixtures/primfloatencode/) and
verified with `diff -r` (clean) plus per-file `cmp` (OK). Nothing else
was inherited; no prep-note claim is trusted over this capture.

## Capture bindings (canonical, direct pinned route)

- Script: tests/primops/fixtures/primfloatencode/capture-native.sh
  (loan edit: added `-L"$LIBICONV_DIR"` only; bounds unchanged)
- Oracle GHC: /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
  ("The Glorious Glasgow Haskell Compilation System, version 9.14
  (Stable Haskell Edition)"); NOT PATH GHC (9.8.4).
- GHC flags: -O1 -L/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib
  -i<fixture-dir> PrimFloatEncodeSliceNativeMain.hs -o <bin>
- Linker: default-PATH nix clang-wrapper 21.1.8 (GHC settings: plain
  "clang", --target=arm64-apple-darwin).
- Env: sanitized allowlist (PATH, HOME, TMPDIR only); SDKROOT unset;
  no `nix develop`; no network.
- Bounds: 1200s compile + 300s run (script), outer timeout 1500s +
  tee/pipefail. Full log: capture-native.log (this dir).
- Attempt history (all preserved here): attempt1 (default env, no -L:
  `ld: library not found for -liconv`, link failed); attempt2
  (SDKROOT + system clang: 86 lanes, sha c0b4e72a...); canonical
  (direct + nix libiconv -L: 86 lanes, byte-IDENTICAL via cmp).
  The SDK run is non-canonical corroboration only, not packaging
  qualification.

## Result

- Lanes: exactly 86 (0..85, each once, verified).
- sha256: c0b4e72a8e9ff4d22a54505d8ab0bba1858f228aebee481e9b1b3f24b558ed90
  (primfloatencode-native.txt, preserved uncooked + .sha256)
- Order witnesses: lane 49 = 2, lane 85 = 2. Native shows 0x2: the
  convert-then-scale double-rounding premise HOLDS (no ADR trigger).

## INT64_MIN rows (captured bytes — the profile arbiter)

intD (Double bits as signed int64):
- lane 15 (minInt, e=0):     4890909195324358656 = 0x43E0000000000000 = +2^63
- lane 16 (minInt, e=1):     4895412794951729152 = 0x43F0000000000000 = +2^64
- lane 17 (minInt, e=-2000): 0                   = 0x0000000000000000 = +0.0
- lane 18 (minInt, e=2000):  9218868437227405312 = 0x7FF0000000000000 = +inf
- lane 14 (maxInt, e=0):     4890909195324358656 — BIT-IDENTICAL to lane 15.

intF (Float bits as signed int32):
- lane 62 (minInt, e=0):     1593835520 = 0x5F000000 = +2^63f
- lane 63 (minInt, e=-2000): 0          = 0x00000000 = +0.0f
- lane 64 (minInt, e=200):   2139095040 = 0x7F800000 = +inf
- lane 61 (maxInt, e=0):     1593835520 — BIT-IDENTICAL to lane 62.

## Source-line analysis (pinned StgPrimFloat.c, ghc-src 2c2ebfa8...)

- Line 49: `#define __abs(a) (( (a) >= 0 ) ? (a) : (-(a)))`
- Lines 84-100 (`__int_encodeDouble`): `r = (StgDouble)__abs(j)`,
  then `ldexp` scaling, then `if (j < 0) r = -r;`
- Lines 103-119 (`__int_encodeFloat`): identical shape.
- Wrap reading for j = INT64_MIN: `__abs(MIN)` stays MIN (negative),
  conversion stays negative, `ldexp` scales the negative value, and the
  final `if (j<0)` negation yields POSITIVE (+2^63 / +2^64 / +inf, +0 on
  underflow). A NEGATIVE output would be a magnitude-based reading.
- Captured outputs are ALL POSITIVE (incl. +0.0/+0.0f on underflow and
  +inf on overflow): the oracle CONFIRMS the wrap-consistent reading.
  No UB root-cause claim is made; C overflow behavior is toolchain-
  defined and THIS capture decides the profile.
- Mismatch note: the slice's inline lane comments ("minInt -> -(2^63)",
  "-> -0.0", "-> -inf", etc.) state magnitude-based expectations and
  disagree with the captured bytes. Per the slice header the capture is
  the arbiter; expectations were NOT edited here (no silent fitting).
  Integrator owns any comment/expectation update.

## Queued remainder

JVM-leg byte comparison stays QUEUED: it needs the integrator's adapter
rows (FFIAdmission/Codegen/Loader/Spec/registration are DENIED to this
slice and land separately). Not blocked on; no JVM work attempted.
