<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated DX3 P-DIAG-OPTP-STRINGS review

Fresh read-only adversarial review at HEAD
`6615ca5a2a5da1cb2de0c09382f94b69cda2a214`
(subject: Record DX3 Dummy -optP strings: y7 vs d6 cabal_macros
paths.). Isolation: Goal 0020 active, Goal 0001 blocked, AC6
checkbox empty, `oracle/expected/0001/` absent. No nix-build, no
native-ghc, no `d6gjiy0/bin/ghc`, no E5 `COPY/bin/ghc`, no live-recipe
edit, no wiring `P-DET-OPTP-OUT-STABLE`, no children, no post-process,
no push, no E6/E7 as a live recipe. Writer `conclusion.json` booleans
were not trusted.

**VERDICT: MUST NOT complete Goal 0020.** DX3 is diagnosis only.

- `e6_may_proceed=false`
- `e7_may_proceed=false`
- `goal_0020_may_complete=false`
- `goal_0001_may_unblock=false`

Draft `proposal.md` `P-DET-OPTP-OUT-STABLE` exists and is **not
wired**. It MUST NOT be treated as authorized wiring.

## Q1–Q5

- **Q1 FACT:** Independently reconstructed `fingerprintStrings` from
  live 2c2ebfa8 GHC (each Char as 4 BE bytes, then MD5; then MD5 of
  concatenated 16-byte BE Fingerprints). Cabal Dummy `-optP-include`
  then `-optP<path>` plus `addOptP` prepend hashes
  `[path, "-include"]`.
  Y list =
  `9711c37daff6e712ea20f13bdb59235e`.
  D list =
  `b0625122fab652163853820b259a17cb`.
  Confirmed in **raw** DX1 `Dummy_bignum` dumps and DX3 fwrite Dummy
  dumps. Sandbox `_build/stage2` paths do **not** match: logged
  `setupDistPref` is `$out`, not the sandbox source tree. Store
  `cabal_macros.h` bytes are equal; the hashed input is the path
  string.
- **Q2 FACT:** check Dummy `includePaths` /
  `cpp-options.includes` still print `y7gqq93d`, not `d6gjiy0`. That
  field is `ifaceCppIncludes` (`-I`), not the hashed `-optP` string.
- **Q3 FACT:** live `nix/native-ghc.nix` SHA-256
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
  with `THREADS=1`, `enableParallelBuilding=false`, `Do not add E6-E7`;
  wrapper SHA-256
  `13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8`
  has no `P-DET-OPTP-OUT-STABLE` and no `/output/stage2`;
  `proposal.md` is draft not wired; pin `2c2ebfa8`; Goal 0020 AC6
  checkbox empty; Goal 0001 blocked; `oracle/expected/0001` absent.
- **Q4 FACT:** `nix-rebuild.log` `setupDistPref` uses `d6gjiy0`;
  `nix-build.log` uses `y7gqq93d`; error says output `y7` differs.
  E2 `map_builddir` sends `--builddir` to `$out/stageN`.
- **Q5 DECISION:** `e6_may_proceed=false`. `e7_may_proceed=false`.
  `goal_0020_may_complete=false`. `goal_0001_may_unblock=false`.
  Draft proposal MUST NOT be treated as authorized wiring.

## Independent fingerprintStrings (FACT)

Live 2c2ebfa8 source, not writer Python:

- `fingerprintString`: each `Char` as 4 big-endian bytes, MD5.
- `fingerprintStrings`: MD5 of concatenated 16-byte BE `Fingerprint`
  encodings (Storable is fixed big-endian 128-bit, so that is raw
  MD5 digest bytes).
- `addOptP` prepends, so Cabal `["-optP-include", "-optP"++path]`
  hashes `[path, "-include"]`.

Named lists (152-char ASCII paths):

| Side | ordered `-optP` values | stored Dummy fingerprint |
|---|---|---|
| first | `.../y7gqq93d.../ghc-bignum-1.4/build/autogen/cabal_macros.h`, `-include` | `(9711c37daff6e712ea20f13bdb59235e) []` |
| check | `.../d6gjiy0.../ghc-bignum-1.4/build/autogen/cabal_macros.h`, `-include` | `(b0625122fab652163853820b259a17cb) []` |

DX3 fwrite Dummy dumps contain those same signatures. Their
`includes` are `/tmp/dx3-optp-proof/{y7,d6}`, which is further
proof that `includes` is not the hashed `-optP` string.

Sandbox paths logged as
`/nix/var/nix/builds/nix-65628-524483053/source` (first) and
`/nix/var/nix/builds/nix-19665-1464732888/source` (rebuild) are
working directories. Host `setupDistPref` is `$out/stageN/build/...`.

`independent_fingerprint.py` encodes this function without importing
the writer module. This isolation did not spawn it. Coordinator may
run `python3 independent_fingerprint.py`.

## includePaths vs -optP (FACT)

Check Dummy `cpp-options.includes` still concatenates registered
`y7gqq93d` `-I` directories. No `d6gjiy0` in that dump. Signature is
`b0625122`. Cabal emits `-I` from `includePaths` and `-optP-include`
from `ghcOptCppIncludes` as separate argv.

## Live recipe (FACT)

Catalog SHA-256 from root `SHA256SUMS` / `MANIFEST.json` / DX3 tests
(not recomputed; no process-exec hashlib):

- `nix/native-ghc.nix`
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
  (5636 bytes)
- `nix/cabal-e1-storedir-wrapper.py`
  `13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8`
  (13166 bytes)

`THREADS=1`. `enableParallelBuilding = false`. Comment
`Do not add E6-E7`. Wrapper `exec … {OBJDET} {FWRITE} "$@"`.
`rewrite_argv` rewrites only `--store-dir` and `--builddir`.
`nix/` has no `ghcversion-file`, no `P-DET-OPTP-OUT-STABLE`, no
`/output/stage2`. Pin `2c2ebfa8a18a017f023d3681efc98e6731281abd`.

## Tests (source review; not executed)

`tests/provenance/test_dx3_optp_strings.py` covers:

- **+ Dummy y7/d6** via writer `fingerprint_strings.py`
- **− sandbox** paths
- **+ fwrite** raw dumps contain the Dummy fingerprints
- **− live recipe / E6-E7 / wiring**

Several asserts go through writer `conclusion.json` booleans. This
isolation confirmed the underlying dump/log/source facts and did not
trust those booleans.

## After this review (governor only)

MUST NOT complete Goal 0020. MUST NOT unblock Goal 0001. MUST NOT
start E6/E7 as a live recipe. MUST NOT wire `P-DET-OPTP-OUT-STABLE`
from this draft. MUST NOT write `oracle/expected/0001`. MUST NOT
push.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`.

Coordinator: `python3 hash_review.py` then
`python3 independent_fingerprint.py`. May delete `hash_review.py`.
