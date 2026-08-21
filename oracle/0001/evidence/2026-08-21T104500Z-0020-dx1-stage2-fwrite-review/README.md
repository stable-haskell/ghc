<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated DX1 P-DIAG-STAGE2-FWRITE review

Fresh read-only adversarial review at HEAD
`0d572f78df55b6fc0dbb4960eacca5d3f7eb1f2b`
(subject: Record DX1 P-DIAG-STAGE2-FWRITE diagnostic proposal (not
executed).). Isolation: Goal 0020 active, Goal 0001 blocked, AC6
checkbox empty, `oracle/expected/0001/` absent. No nix-build, no
native-ghc, no COPY/bin/ghc, no live-recipe edit, no AUTHORIZED, no
children, no post-process, no push, no E6/E7.

**VERDICT: DX1 P-DIAG-STAGE2-FWRITE MAY proceed after this review**
(bounded diagnostic only).

- `dx1_may_proceed=true`
- `e6_may_proceed=false`
- `e7_may_proceed=false`
- `goal_0020_may_complete=false`
- `goal_0001_may_unblock=false`

No critical/high finding opposes the wrap-only mapping. Standing
AC6 failure of drv `0qpldayc` still forbids completing Goal 0020.
DX1 is a **new drv** (wrap NAR change). It is **not** a re-check of
`0qpldayc` and **not** an AC6 fix.

## Q1–Q5 (independent of writer JSON booleans)

- **Q1 FACT:** wrap-only `-fwrite-if-self-recomp-flags` after
  `-fobject-determinism` in `wrapper_script` only is the smallest
  mapping that cannot reach build GHC 9.8.4. Compile-mode reject is
  proven (`-c` rc 1, stderr `ghc-9.8.4: unrecognised flag:
  -fwrite-if-self-recomp-flags`). `--version` rc 0 is recorded and
  is **not** treated as sufficient.
- **Q2 FACT:** E1–E5 remain; E6/E7 absent from live `nix/`; Goal
  0001 blocked; `oracle/expected/0001/` absent; AC6 of `0qpldayc`
  still failed and is not re-run. DX1 is diagnosis, not an AC6 fix.
- **Q3 FACT:** live recipe is still E5 with no fwrite. Contract test
  `test_contract_live_wrapper_script_prepends_fwrite` is red by
  design. `make check` does not include `native-ghc-recipe`. Pin
  `2c2ebfa8a18a017f023d3681efc98e6731281abd`. Supervise scripts
  refuse without `AUTHORIZED`. `AUTHORIZED` absent.
- **Q4 DECISION:** MAY the governor wire `wrapper_script` only,
  write `AUTHORIZED` in the proposal directory, and run two
  supervised realizations (nix build then nix build `--rebuild`)
  under wall 14400s / no-output 1200s / one heavy job / offline.
- **Q5 DECISION:** MUST NOT complete Goal 0020, unblock 0001, start
  E6/E7, write `oracle/expected/0001`, or push. Even matching DX1
  realizations are not Goal 0020 completion.

## Mapping (FACT)

Live `wrapper_script` (`nix/cabal-e1-storedir-wrapper.py`):

```text
exec "<real-stage1-ghc>" -fobject-determinism "$@"
```

Authorized DX1 wiring (proposal `proposed_wrapper_script.py` /
`proposed_live_wiring.diff`):

```text
exec "<real-stage1-ghc>" -fobject-determinism -fwrite-if-self-recomp-flags "$@"
```

Never CLI `--ghc-options -fwrite-if-self-recomp-flags`. Never live
`strip_fwrite`. A leak must remain visible to GHC 9.8.4.

`is_stage1_ghc14_given` is false when `ghc-9.8.4` is in the path.
`apply_host_farm` materializes the wrap only after that predicate.
`--with-build-compiler` stays bootstrap 9.8.4 and is never wrapped.

## Live recipe (FACT)

Independently read full `nix/native-ghc.nix` and
`nix/cabal-e1-storedir-wrapper.py`. Catalog SHA-256 (root
`SHA256SUMS` / `MANIFEST.json` / tests / proposal measurements;
digest not recomputed this isolation):

- `nix/native-ghc.nix`
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
- `nix/cabal-e1-storedir-wrapper.py`
  `c56eb455a930f394f0abc8075c9535bddf2cb1c16560110ecc36ea57cb0c0131`

`nix/` grep: no `fwrite-if-self-recomp-flags`, no `ghcversion-file`,
no `no_uuid`, no `codesign`. `THREADS=1`.
`enableParallelBuilding = false`. Comment `Do not add E6-E7`.

Pin remains `stable-ghc-9.14` @
`2c2ebfa8a18a017f023d3681efc98e6731281abd` (`flake.lock`,
`sources/manifest.json`).

## GHC 9.14 store-source (FACT)

Pinned store tree
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source` (same identity
as `artifacts/native-ghc/manifest.json` `ghc-src-store`):

- `Opt_WriteSelfRecompFlags` is **not** in `codeGenFlags`
- `Opt_WriteSelfRecompFlags` is **not** in `optimisationFlags`
- `mkSelfRecomp` stores `Just IfaceDynFlags` only when that flag is
  on; otherwise dumps print `no detailed info`

fwrite stores detail. It must not be treated as changing the flags
fingerprint. Prior E5 probe table already recorded fwrite does not
change flags hashes.

## Guards (FACT)

- `make check` = `validate source-verify foundation-tests` only
- `make native-ghc-recipe` includes
  `tests.provenance.test_dx1_stage2_fwrite` and is **red** on the
  contract until wiring
- Supervise `GATE = EV/AUTHORIZED`; `is_file` false → rc 2
- Proposal dir listing has no `AUTHORIZED`
- Goal 0020 AC6 checkbox still
  `- [ ] A second clean build (or Nix substitution from the same`
- `oracle/expected/` lists only `smoke.json`

## After this review (governor only)

1. Wire **only** `wrapper_script` (one exec line). Do not pass CLI
   fwrite. Do not add `strip_fwrite`. Do not edit E5 / E6 / E7 in
   `nix/native-ghc.nix`.
2. Same commit: invert/update SHA-pin / no-fwrite snapshot tests
   (`test_dx1_stage2_fwrite.test_live_recipe_unchanged_e5_no_fwrite`,
   `test_e5_threads.PRE_E5_WRAP_SHA`, and other provenance modules
   pinning wrapper `c56eb455…`) **or** accept
   `native-ghc-recipe` remaining red. `make check` stays green
   either way.
3. Write `AUTHORIZED` in
   `oracle/0001/evidence/2026-08-21T102500Z-0020-dx1-stage2-fwrite/`
   only after this MAY.
4. Run `supervise_nix_build.py`, then preserve representative `.hi`
   from the first `$out`, then `supervise_nix_rebuild.py`. Serialize.
   Wall 14400s / no-output 1200s / `--max-jobs 1 --cores 4 --offline`.
5. If the Nix log contains `ghc-9.8.4: unrecognised flag:
   -fwrite-if-self-recomp-flags`, fail closed.
6. Decode field-by-field from raw `--show-iface` using the
   **first-realization** compiler. Never E5 `COPY/bin/ghc` /
   `9zx9g6p3…/bin/ghc`.
7. Do not treat wrap identity, fwrite presence, or a matching DX1
   pair as Goal 0020 AC6 / completion.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`.
