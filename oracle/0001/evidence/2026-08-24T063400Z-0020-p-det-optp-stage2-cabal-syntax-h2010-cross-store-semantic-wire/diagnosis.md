<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 cross-store semantic wire — diagnosis (063400Z)

## Verdict (FACT)

Supervised NEW-drv of live helper `2c780da1…` **failed before** stage2-host
Cabal-syntax. H2010 ord=1 falsifier **unevaluated**. Failure class is
**unrelated** to 044400Z `rel_has_store_hash` / cwd-escape.

Stop: nix exit **1**, supervise `stop=None`, wall **1215.0s** (caps unused).

## Timeline (FACT)

| Event | UTC | KST (UTC+9) |
|-------|-----|-------------|
| Supervise start (python 45871; nix child 45872) | 2026-08-24T06:36:42Z | 15:36:42 |
| Done exit=1 stop=None | 2026-08-24T06:56:57Z | 15:56:57 |
| Wall | 1215.0s | |

Caps: `no_output=3600s`, `wall=14400s`, `--max-jobs 1`, `--cores 4`, offline.
Neither cap fired.

## Failure site (FACT)

| Field | Value |
|-------|--------|
| Capture drv | `izqnk22fvnh1pgfxcn9byw2fxq4l0hwd-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `plgjvy5hynp8hqf44lhkz2qvhh3a457l-ghc-jvm-native-oracle-9.14` |
| Package | `host:rts-1.0.3-threaded-debug` |
| Cabal error | `[Cabal-7125]` |
| Python | `FileExistsError: [Errno 17] File exists: '…/source/rts/.p-det-optp-out-stable'` |
| Stack | `unique_rsp_path` → `shadow.mkdir(parents=True, exist_ok=True)` |
| Helper in out | SHA `2c780da1…` (matches live) |

Path under NIX_BUILD_TOP unpacked GHC source (`…/source/rts/`), not `$out`.

## Concurrent host:rts flavours (FACT)

Stage2 host logs under incomplete out show four other `rts-1.0.3*` flavours
**completed install** without `FileExistsError`. Only
`rts-1.0.3-threaded-debug` raised the exception. Flavours share
`…/source/rts` as package cwd.

Python 3.14 `Path.mkdir(..., exist_ok=True)` raises `FileExistsError` when the
path exists and is **not** a directory. Therefore at failure time
`.p-det-optp-out-stable` was a non-directory inode. The build sandbox is gone;
the inode type/creator is **not** preserved beyond the exception text.

## H2010 falsifier (FACT)

| Check | Result |
|-------|--------|
| Stage1 host Cabal-syntax | **completed** (log preserved; not the falsifier) |
| Stage2-host Cabal-syntax log | **absent** |
| `h2010_stage2_host_cabal_syntax_reached` | false |
| `h2010_falsifier_evaluated` | false |
| `OptPShadowRelTrace` ord=1 | not observed this attempt |

## Distinction from prior classes (FACT)

| Slice | Class |
|-------|--------|
| 044400Z | stage2-host Cabal-syntax exit 2; gate `rel_has_store_hash` |
| 060700Z | offline semantic for that gate (`exec_cwd` fallback) |
| **063400Z** | stage2 `host:rts` FileExistsError on shadow mkdir; H2010 unevaluated |

## Recipe hygiene (FACT)

Live `flake.nix` / `nix/native-ghc.nix` restored from `prev_*`. Helper
`2c780da1…` retained. No `--rebuild`. Capture orphans: none (child 45872
reaped). PPID-1 **44488** / **47476** remain (preflight; not this build).

## Inference (labeled)

Shared cwd + concurrent rts flavour GHC wrappers racing on
`.p-det-optp-out-stable` is the proximate operational context for a non-dir
inode at the shadow path. Exact race creator is **unknown** without a
reproducer; do not treat this as proof that the 060700Z cross-store fix is
wrong or right for Cabal-syntax.

## MUST-NOT infer

- H2010 ord=1 evaluated or met.
- Cross-store semantic falsified by this rts failure.
- Authorization for another heavy build or helper edit.
