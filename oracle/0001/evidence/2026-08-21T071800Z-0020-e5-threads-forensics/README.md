<!-- SPDX-License-Identifier: Apache-2.0 -->
# E5 AC6 forensics (read-only; no check-compiler execution)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No E6/E7. No post-process.
AC6 / I-063 are **not** weakened.

Raw check output of drv `0qpldayc` remains at
`.cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14`
(invalid Nix path). First realization `llniv2pm` remains valid.

## Method

- Exact relative-path inventory, SHA-256, `cmp` offsets.
- `otool -l` and `codesign -d` on **files**. The check/forensic
  `bin/ghc` was **not** executed.
- `--show-iface` used only the known-good matching compiler
  `/nix/store/llniv2pm…/bin/ghc` against original and copied `.hi`
  files (read; no mutation).

**Observed limitation (not a root cause):** an earlier attempt to run
the copied check compiler `--show-iface` received SIGKILL. This slice
did not repeat that. AC6 already failed as Nix exact-hash mismatch
before any copied-ghc execution.

## Facts

- File list equal (22025 regular/symlink entries each). Content
  differs in 13486 paths: every `.hi` (11367), 1640 `.o`, 22 `.a`,
  `bin/ghc`, and other caches/binaries.
- `bin/ghc` 160999632 bytes both; SHA-256 `775adac5…` vs `6ec02fac…`;
  first `cmp` offset 1864. Load-command **types** equal. LC_UUID
  `538DF664-…` vs `58999E2B-…`. `LC_CODE_SIGNATURE` dataoff equal
  (159751440). Codesign both adhoc/linker-signed; CDHash differs.
  UUID/CDHash are recorded; they are **not** independently proven as
  a cause versus an effect of other payload diffs.
- Zero sandbox nonce and zero `9zx9g6p3` in either `bin/ghc`. Both
  embed registered `llniv2pm` (303). Wrap scripts remain byte-identical.
- `.hi` first-diff histogram includes offset 13 (4796 files).
  `Paths_Cabal.hi` and `Dummy.hi` first differ at 13. Dummy ABI hashes
  match; Dummy flags fingerprints do not.

Wrap identity, nonce-free `$out`, `THREADS=1`, Dummy ABI match, and
first-realization success are **not** AC6.
