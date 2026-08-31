<!-- SPDX-License-Identifier: Apache-2.0 -->
# UsageFile remap locus pin (037000Z)

Coordinator-scoped **read-only** control/locus characterization under
**036000Z** permission (`another_control_or_locus_characterization_permitted=true`).

Focus: the **199** `usagefile_out_selfref_nix_scratch_to_canonical_remap`
seeds only. Preserved outs `6zcyg977…` (baseline) vs `r6za2zfb…` (check).
Installed compilers only. No Nix build, Rule-14, retry, AC6, or push.

## Noncoverage (explicit)

- **34** minority / non-remap corrected seeds (token-not-sole, build/build 9084, self-consistent-time, etc.)
- **88** stage1 non-hi channels (cabal cache/config, tool exe, logs, package-db, setup exe)

## Method

1. Census absolute UsageFile basenames across all 199 baseline `.hi` via `--show-iface`.
2. Deep-pin representative `Data/Array/Base.hi` + 16-module / 12-package sample.
3. Write-site restore probe (baseline→check hash subst in UsageFile paths only).
4. Trace CPP argv (`clang -E` `-I` / `-include`) and UsageFile print order offline.
5. Offline equal-length-root controls under `/tmp` (not `$TMPDIR`): copy vs symlink,
   relative `-I`/`-optP`, module-cwd shadow, absolute `-I`, plus forced-`ghcversion` confound.

## Store pins

- baseline: `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14`
- check: `/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14`
- drv: `/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv`
- authorizing impl: `f940e27`

## Key facts

- Every remap seed records absolute `$out/.../lib/rts-1.0.3/include/ghcversion.h`.
- Absolute UsageFiles are under `rts-1.0.3/include/` (`ghcversion` 199, `ghcautoconf` 35,
  `MachDeps` 34, plus rare `ghcplatform`/`Signals`); **zero** absolute non-rts paths.
- Relative SHADOW UsageFiles (e.g. `cabal_macros.h`) **coexist** with those absolute rts paths.
- L1 `inject_rts_headers_shadow_include` targets `rts-headers-*`, whose include tree
  lacks the triple — **not** the 199 channel.
- GHC always adds absolute `-include $out/.../rts-1.0.3/include/ghcversion.h` to CPP.
- Restore probe on representative: check as-is recomputes to baseline stored hash;
  restoring check `$out` token recovers check stored hash.
- Offline controls: relative copy/symlink/`-optP`/cwd-shadow → relative probe UsageFile
  and equal iface across equal-length roots; absolute `-I` → absolute probe UsageFile
  and unequal iface across equal-length roots; confound still abs `ghcversion`.

## Smallest controllable locus (199 only)

Stabilize or rewrite the absolute **`rts-1.0.3` include-dir / forced `-include ghcversion.h`**
UsageFile channel (package `rts` include-dirs and/or driver `-include` path), distinct
from L1 rts-headers shadow `-I` and from relative SHADOW package-local includes
(already relative).

## Artifacts

- `locus-pin.json`, `run_locus_pin.py`
- `controls/offline-control-results.json`, `run_locus_controls.py`
- `cpp-argv-usagefile-order-trace.json`
- `probe/restore-rep.json` (+ `.hs` source; no committed binary)
- `conclusion.json`, `experiment-summary.json`, `SHA256SUMS`
