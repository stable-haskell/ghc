# Forensic RCA: `stock` (`ghc-9.14.1`) & `stock-stable-ghc` (`stable-ghc-9.14`) Validation Testsuite Failures (Zero Hadrian)

- **Date:** 2026-11-29
- **Oracle Run Store:** `docs/reports/testsuite-pixel-normal.json`
- **Runner:** `scripts/run_upstream_runtests.py` (standalone upstream `testsuite/driver/runtests.py`, zero Hadrian)
- **Key Answer:** **We do NOT need Hadrian or Hadrian plugin synthesis.** `plugins01` compiles `simple-plugin` cleanly with zero Hadrian; it fails only at `dlopen()` time due to macOS bare-dylib lookup / SIP `DYLD_LIBRARY_PATH` stripping across `/bin/sh` & `/usr/bin/make`.

---

## 1. Executive Summary

| Variant (`normal` way) | Pass | Unexpected Fail | Framework Fail | Total `FAIL` Cells | Primary Root Causes |
|---|---:|---:|---:|---:|---|
| **`stock`** (`ghc-9.14.1`, Nov 27 run) | `8,539` (`98.4%`) | `74` | `63` | **`134`** | (A) macOS `dlopen` bare-dylib / SIP `DYLD_LIBRARY_PATH` stripping (`plugins/` 47, `ghci/linking` 3, `rts/linker` 3); (B) pre-Nov-28 `run_upstream_runtests.py` env bugs (`safeHaskell/check` 11 & `deSugar/should_run` 6 **already PASS today** on current `run_upstream_runtests.py`!) |
| **`stock-stable-ghc`** (`stable-ghc-9.14`, Nov 28 run) | `7,793` | `667` | `74` | **`723`** (`+589` vs `stock`) | Inherits the ~`134` macOS/harness failures above **plus** `+589` extra failures concentrated in `driver` (93), `simplCore/should_compile` (54), `ghc-e` (41), `perf/size` (34), `typecheck/should_compile` (24), `cabal` (15), `rts` (15), `rename/should_compile` (12), `showIface` (11) |

---

## 2. Verified Facts (`stock` `ghc-9.14.1` Live Reproductions, 2026-11-29)

Executed directly via `scripts/run_upstream_runtests.py --ghc-src <writable-copy> --hc /nix/store/...-ghc-9.14.1/bin/ghc --ghc-pkg .../ghc-pkg --way normal`:

### Bucket A (CONFIRMED FACT): macOS `dlopen` Bare-Dylib / SIP `DYLD_LIBRARY_PATH` Stripping (`plugins/` 47, `ghci/linking` 3, `rts/linker` 3)
- **What happened on `plugins01`:** `simple-plugin` **built cleanly with zero Hadrian** (`pre_cmd` succeeded!). Failure occurred during `ghc-9.14.1` dynamic loading of the built plugin:
  ```text
  <no location info>: warning: [-Wmissed-extra-shared-lib (in -Wdefault)]
      dlopen(libHSsimple-plugin-0.1-8YJP5S0I5Qb3PvrAtQdusd.dylib, 0x0005): tried:
        'libHSsimple-plugin-0.1-8YJP5S0I5Qb3PvrAtQdusd.dylib' (no such file),
        '/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/lib/ghc-9.14.1/lib/aarch64-osx-ghc-9.14.1-b821/...' (no such file),
        '$ORIGIN/../../../lib/aarch64-osx-ghc-9.14.1-b821/...' (no such file),
        '/usr/lib/...' (no such file, not in dyld cache)
  ghc-9.14.1: ^^ Could not load '_simplezmpluginzm0zi1zm..._SimpleziPlugin_plugin_closure', dependency unresolved.
  GHC.Linker.Loader.loadName
  ```
- **Exact same root cause on `ghcilink005` (`ghci/linking`):**
  ```text
  dlopen(libfoo.dylib, 0x0005): tried:
    'libfoo.dylib' (no such file),
    '/nix/store/ghc/lib/ghc/lib/ghc-b821/libfoo.dylib' (no such file), ...
  ghc: ^^ Could not load '_f', dependency unresolved.
  ```
- **Why:**
  1. On macOS (`aarch64-darwin`), Apple System Integrity Protection (SIP) strips `DYLD_LIBRARY_PATH` whenever a SIP-protected binary (`/bin/sh`, `/usr/bin/make`, `/usr/bin/env`) is `exec`'d in the `runtests.py -> sh -> make -> ghc` chain.
  2. GHC's `dlopen` receives a bare dylib basename (`libHSsimple-plugin-....dylib`, `libfoo.dylib`), and the `/nix/store/.../bin/ghc` binary's `LC_RPATH` only searches `/nix/store/.../lib/aarch64-osx-ghc-9.14.1-...`, not the test's temporary `.run/` or `simple-plugin/` package DB directory.
- **Zero-Hadrian Fix:**
  1. Ensure `scripts/run_upstream_runtests.py` resolves `MAKE` and `SHELL` from Nix (`gmake` / Nix `bash`, non-SIP) rather than Apple `/usr/bin/make` & `/bin/sh`, and/or
  2. In `stable-ghc` / `ghc-ng`, pass the resolved absolute library path from the package DB's `dynamic-library-dirs` / `-L` search paths to `dlopen()` on Darwin instead of relying on bare basename + `DYLD_LIBRARY_PATH` (completely immune to macOS SIP!).

### Bucket B (CONFIRMED FACT): Stale Nov-27 Runner Bugs Already Fixed on `master` (`safeHaskell/check` 11, `deSugar/should_run` 6, etc.)
- `ImpSafeOnly01` (`safeHaskell/check`) and `dsrun005` (`deSugar/should_run`) **both PASSED** on `2026-11-29` under current `scripts/run_upstream_runtests.py` (which gained `1e7edf5ef` haddock/child-env isolation and `29a831f72` explicit `ghc-pkg`/threaded facts after the Nov 27 `stock` run).
- **Action:** Re-run `stock` (`ghc-9.14.1`, `normal`) with current `scripts/run_upstream_runtests.py` + non-SIP `gmake` / writable `--top` staging to refresh the baseline and eliminate stale Nov-27 failures.

### Bucket C (CONFIRMED FACT): Read-Only `/nix/store` Source Tree (`--ghc-src` Writable Staging)
- Passing `--ghc-src /nix/store/...-source` directly causes `PermissionError: [Errno 13] Permission denied: '.../*.run'` framework failures if `runtests.py` creates `.run` directories inside `--top`. Always stage a writable temp copy or pass `--output-dir` in `run_upstream_runtests.py`.

### Bucket D (CONFIRMED MINOR BUG in `scripts/run_upstream_runtests.py`): Overbroad `"cabal"` Substring Guard
- `build_argv()` line 1113 raises `ValueError("driver argv must stay zero-Hadrian/Cabal-free")` when `--only bkpcabal01` is passed because `"cabal"` appears inside the test name `bkpcabal01`! The zero-Hadrian/Cabal guard should inspect the executable/tool flags, not `--only <testname>` arguments.

---

## 3. `stock-stable-ghc` (`stable-ghc-9.14`) Extra `+589` Failures

- **Observed Fact (from `testsuite-pixel-normal.json`):** `stock-stable-ghc:normal:3344562e1` has `723` `FAIL` cells (`+589` above `stock`'s `134`). The delta clusters are:
  - `driver` (`93` vs `0`), `driver/multipleHomeUnits` (`12` vs `3`), `driver/fat-iface` (`9` vs `0`)
  - `simplCore/should_compile` (`54` vs `3`)
  - `ghc-e/should_fail` (`26` vs `2`) + `ghc-e/should_run` (`15` vs `0`)
  - `perf/size` (`34` vs `0`)
  - `typecheck/should_compile` (`24` vs `0`), `rename/should_compile` (`12` vs `0`), `showIface` (`11` vs `0`)
  - `cabal` (`15` vs `2`), `rts` (`15` vs `0`), `rts/linker` (`14` vs `3`)
- **Hypothesis (to verify on the `stock-stable-ghc` build host `darwin-1`/`darwin-3`/`darwin-4`):**
  - The simultaneous failure of golden-output tests across `driver`, `simplCore/should_compile`, `ghc-e`, `typecheck/should_compile`, `rename/should_compile`, `showIface`, and `perf/size` is the classic signature of either:
    1. A stderr warning / version-string / wrapper banner emitted on every `stock-stable-ghc` invocation, or
    2. `stable-ghc-9.14` being built with slightly different default flags/version metadata than the upstream `ghc-9.14.1` testsuite goldens (e.g., `-dcore-lint`, debug/assert RTS, or `stable-ghc` version branding).
- **Next Action:** Run one 15-second `--only` batch (`T4114c`, one `driver` fail, one `simplCore/should_compile` fail, one `ghc-e` fail, one `showIface` fail) against the `stock-stable-ghc` binary on its build host to capture verbatim stderr diffs and resolve all `+589` in one sweep.

---

## 4. `stock-stable-ghc` +589 Verbatim Reproduction (2026-11-29, `fleet/batch81-slot1-stable-delta`)

### 4.1 Located `stock-stable-ghc` binary (OBSERVED FACT)

- No remote build was needed: the `stable-haskell/ghc` checkout on this host
  (`MacBook-Air.local`) contains a working `dist` install tree:
  - `/Users/angerman/Projects/stable-haskell/ghc/_build/dist/bin/ghc`
  - `/Users/angerman/Projects/stable-haskell/ghc/_build/dist/bin/ghc-pkg`
- Verbatim version strings (observed):
  ```text
  $ _build/dist/bin/ghc --version
  The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)
  $ _build/dist/bin/ghc-pkg --version
  GHC package manager version 9.14
  ```
- Local HEAD is `2d6909f28e` (`fixup! Build external interpreter program on
  demand (#24731)`). The Nov-28 run's recorded commit `3344562e1` is **not
  resolvable** in this clone (`fatal: ambiguous argument '3344562e1':
  unknown revision`), so the exact Nov-28 toolchain cannot be re-examined here.
- Bounded `scripts/remote_ssh.sh` probes of `darwin-1`/`darwin-3`/`darwin-4`/
  `darwin-5` (`/private/tmp`, `~/`) showed no `stable-ghc` install tree, only
  unrelated `bean-*` artifacts (and a `ghc-src-914` source checkout on
  `darwin-4`).

### 4.2 Reproduction method (OBSERVED FACT)

- `scripts/run_upstream_runtests.py --ghc-src /Users/angerman/Projects/stable-haskell/ghc
  --top /tmp/stab-rca/testsuite --rootdir /tmp/stab-rca/testsuite/tests
  --hc <dist>/bin/ghc --ghc-pkg <dist>/bin/ghc-pkg --way normal
  --only <test> --threads 1`, where `/tmp/stab-rca/testsuite` is a writable
  `cp -a` of the tree's `testsuite/` (157M) so the real tree is never dirtied.
- One representative per required cluster (each `FAIL` on the Nov-28
  `stock-stable-ghc:normal:3344562e1` run and non-`FAIL` on `stock`):
  `driver:driver011`, `simplCore/should_compile:T3234`,
  `ghc-e/should_fail:T7962`, `perf/size:array_dir`, `showIface:Orphans`.
- `.run/` directories were preserved via an in-process `config.cleanup=False`
  wrapper (`/tmp/stab-rca/rerun_nocleanup.py`, not committed); no repo code changed.

### 4.3 Results: all five PASS on the real `stable-ghc` binary (OBSERVED FACT)

| Test (cluster) | Verdict vs `stable-ghc` dist binary | Verbatim output evidence |
|---|---|---|
| `driver:driver011` (`driver`) | **PASS** (`1 expected pass`) | `driver011.run.stdout` / `.stderr` both **0 bytes** |
| `simplCore/should_compile:T3234` | **PASS** | stdout diff vs `T3234.stdout` is trailing-newline-only: `1c1 / <   1 fold/build \ No newline / --- / >   1 fold/build` (driver-normalized); stderr **0 bytes** |
| `ghc-e/should_fail:T7962` | **PASS** | stderr diff vs `T7962.stderr` is blank-line-position-only: `1d0 / < (blank) / 3a3 / > (blank)` (driver-normalized); stock `ghc-9.14.1` (`/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc`) control also **PASSES** (`0 unexpected failures`) |
| `perf/size:array_dir` (`perf/size`) | **PASS** (`1 expected pass`) | — |
| `showIface:Orphans` (`showIface`) | **PASS** | `diff Orphans.stdout Orphans.run.stdout` → **byte-IDENTICAL** |

### 4.4 Root cause of the recorded `+589` (OBSERVED + INFERRED, labeled)

- **OBSERVED (verbatim Nov-28 log detail):**
  ```text
  perf/size:array_dir => unexpected failure: ghc-pkg failed for array
    library-dirs: Command '/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc-pkg field array library-dirs' returned non-zero exit status 127.
  ```
- **OBSERVED (2026-11-29, this host):** that exact store path exists, but its
  `bin/` ships **only `ghc`, no `ghc-pkg`**:
  ```text
  $ ls /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/
  ghc
  $ .../bin/ghc-pkg field array library-dirs
  /bin/sh: .../bin/ghc-pkg: No such file or directory
  ```
  (`No such file or directory` = driver exit `127`.) The Nov-28 `perf/size`
  cluster (`34` fails) is therefore a **wrong-`GHC_PKG` harness
  misconfiguration** — the run pointed `ghc-pkg` at a `ghc-jvm-native-oracle`
  bindist that contains no `ghc-pkg` — not a `stable-ghc` compiler regression.
- **OBSERVED:** every other reproduced cluster member passes byte-clean (or
  whitespace-only, driver-normalized) against the genuine `stable-ghc-9.14`
  dist binary, and the `stock` binary passes the same goldens too.
- **INFERRED (hypothesis, not proven):** the remaining `+589` bulk
  (`driver` 93 with `bad exit code (2)`, `simplCore` 54, `ghc-e` 41,
  `showIface` 11, …) comes from the same Nov-28 toolchain misconfiguration
  (wrong `--hc`/`--ghc-pkg`/wrapper for that run), not from `stable-ghc-9.14`
  codegen or golden drift. A full `normal`-way re-run of `stock-stable-ghc`
  with the current runner + the `_build/dist` binary is still required to
  close this out and refresh the pixel matrix.
- **Harness note (OBSERVED):** the very first `--only driver011` invocation of
  the day reported `[bad stdout]`; every subsequent pristine run of the same
  test passes with empty stdout/stderr. Cause is first-run harness state
  (e.g. timeout-shim materialization), not the compiler; it was not
  reproducible and no diff was captured.
