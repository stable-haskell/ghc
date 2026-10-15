<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028-llvmtrial: heavy-window ledger (ONE supervised window)

Lease: coordinator `state/leases/0028-llvmtrial.json` (LLVM vector trial,
same struct lineage; the staged U1 defect in `tests/primops/structcap/`
— pinned oracle GHC refuses every vector driver on AArch64 through NCG
at -O1/-O0 and the bytecode interpreter — is why this trial exists).
Serial window, wall 1800 s total, per-command 600 s, offline, no
fetch/build (all cached/locked), supervised, owned mirror/scratch under
`/tmp` only.

- Window: first heavy command `2026-10-15T22:54Z` (model control build),
  last heavy command `2026-10-15T22:55Z` (trial run + diff). Total heavy
  wall well under 60 s of 1800 s. All commands serial, foreground, each under
  `timeout` (180 s GHC legs, 60 s runs); every command completed inside
  its timeout — nothing killed, nothing timed out.
- Baseline: base `92367ec5c9728b9c74e62ab3318b6a3a507539f5` + EXACT
  overlay freeze copy from the coordinator parent
  (`state/leases/0028-overlay-freeze.json`, 218 paths, list sha
  `3d35ebcdeae8` recomputed locally and matched; 218/218 copied,
  0 missing, 0 errors). Owned delta is ADDITIVE ONLY: 2 NEW records
  under `tests/primops/llvmtrial/`. No existing file modified; no
  fixture/expected touch (read-only; trial sources were copied to
  scratch); no `MANIFEST.json`/`SHA256SUMS` touch; coordinator worktree
  untouched (read-only freeze-copy source + lease/record reads only).
- Branch note: `git checkout -b agent/grok/0028-llvmtrial` fails in this
  sandbox (worktree git storage outside the writable root: `cannot lock
  ref 'HEAD'`; same denial the structcap lane reported); work proceeded
  detached at the base commit with the overlay applied. Owned delta is
  reported by path below; integration remains coordinator-owned.
- Adopted LLVM-oracle configuration (EVERY hash verified before use):
  - Oracle GHC `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`,
    `9.14 (Stable Haskell Edition)`, invoked directly (never rebuilt).
  - Owned readonly mirror `/tmp/llvmtrial-mirror`: `bin` -> original
    `bin`; `lib/` holds one symlink per original entry (6/6:
    `aarch64-apple-darwin`, `ghc-usage.txt`, `ghci-usage.txt`,
    `package.conf.d`, `settings`, `template-hsc.h`) plus exactly two
    added symlinks to the same pinned GHC source
    (`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`):
    `llvm-targets`, `llvm-passes`. Verified through the mirror:
    settings `0c89773c...cea3a`, llvm-targets `a98a271b...5648f8`,
    llvm-passes `4ce393c8...20ba6fb` (all match the lease pins).
  - Toolchain (binaries hashed, all match the lease pins): LLVM
    `/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8`,
    `opt` `edf045b1...e697236`, `llc` `9832d8bd...14c4842`, clang
    wrapper `/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang`
    `e9df6087...31edba68d` (also first `clang` on PATH).
  - GHC flags: `-B/tmp/llvmtrial-mirror/lib -fllvm -pgmlo <llvm>/bin/opt
    -pgmlc <llvm>/bin/llc -pgmlas <clang-wrapper>/bin/clang` (Darwin
    pgmlas is Clang, per the lease; default `llvm-as` not used). Link
    legs add only `-L.../libiconv-115.100.1/lib` (same `-liconv` gap
    the structcap lane hit).
  - No store mutation (store paths read-only by construction); mirror
    holds zero regular files after the trial (symlinks only; verified
    with `find`); all build outputs under `/tmp/llvmtrial-work`
    (25 MB incl. three linked binaries).
- Supervision: foreground `timeout(1)` on every step; no background
  jobs; every child reaped with an observed exit status. `ps` is
  sandbox-denied, so no-live-procs is attested via foreground-only
  execution + every exit status observed (no kill ever needed).
- Scratch retained for integrator inspection: `/tmp/llvmtrial-mirror`
  (adopted config), `/tmp/llvmtrial-work` (sources, binaries, logs,
  outputs). Rebuild recipe is six shell lines, fully quoted in
  `10-trial.md`; evidence SHAs live durably in these records.
- Outcome: trial PASS — the ACTUAL 128-bit retained-vector slice builds
  rc 0 through the adopted `-fllvm` route (NCG panics on the identical
  sources) and its 17-row output is byte-exact vs the frozen
  scalar-model oracle (see `10-trial.md`). Verdict scope: the 128-bit
  LLVM route only; wide vectors untested; full-driver retry staged,
  not run (ONE tiny trial spent).
