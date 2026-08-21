<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated P-DET-OPTP-OUT-STABLE review

Fresh read-only adversarial review at HEAD
`4d875fc6da7dd7c8f762e7958543e043222917ff`
(subject: Propose P-DET-OPTP-OUT-STABLE wrap-only -optP shadow
copies.). Isolation: Goal 0020 active, Goal 0001 blocked, AC6
checkbox empty, `oracle/expected/0001/` absent. No nix-build, no
native-ghc, no live-recipe edit, no E6/E7, no children, no
post-process, no push, no git commit. Writer `conclusion.json`
booleans were not trusted.

**VERDICT: MUST NOT proceed for live wrap wiring of
P-DET-OPTP-OUT-STABLE.**

- `e6_may_proceed=false`
- `e7_may_proceed=false`
- `goal_0020_may_complete=false`
- `goal_0001_may_unblock=false`

The `-optP` shadow-copy idea is diagnosis-aligned. The proposed
helper **as written** is not a wrap program. Wiring it would break
CPP (host `ghc` would not run). A later revised helper may be
re-reviewed. This artifact MUST NOT be copied into the live wrap.

## Q1–Q5 (independent of writer JSON booleans)

- **Q1 FACT:** Live `nix/cabal-e1-storedir-wrapper.py` still
  `exec "{real_ghc}" {OBJDET} {FWRITE} "$@"`. Catalog SHA-256
  `13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8`.
  `nix/native-ghc.nix` catalog SHA-256
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
  has `THREADS=1`, `enableParallelBuilding = false`,
  `Do not add E6-E7`. No `ghcversion-file`, no `no_uuid`. Proposed
  helper is **not** imported by the live wrap.
- **Q2 FACT:** `proposed_optp_out_stable.py` recursive `@` expansion
  matches `GHC.Driver.CmdLine.processArgs` (not one-level
  `GHC.ResponseFile.expandResponse`). `unescape_args` / `escape_args`
  match `GHC.Internal.ResponseFile` documented example
  `hello "world"` / `hello\\ \\"world\\"\n`. Fail closed on missing
  rsp, symlink rsp, empty `@`, depth. Shadow copy is `lstat` regular
  file under `$out` plus `realpath` still under `$out`. Replacement
  is a cwd-relative path. Non-`$out` `-optP` (including `-optP-D` /
  `-optP-Wno-…` / non-`$out` files) unchanged.
  `proposed_wrapper_script` has no fwrite. **The file has no
  `main` / CLI / `exec` of real GHC.**
- **Q3 FACT:** `tests/provenance/test_optp_out_stable.py` covers
  + Dummy-like rsp, + Id extra `-optP-D`/`-Wno` unchanged,
  − symlink/traversal, − missing rsp, − depth; live wrap still has
  fwrite. Makefile `native-ghc-recipe` lists the module. Tests do
  **not** cover a wrap CLI, unique re-emitted rsp names, or 9.8.4
  leak of the helper.
- **Q4 FACT:** DX1 fwrite is separated (removed in proposed wrap,
  still on live wrap). 9.8.4 is never wrapped
  (`is_stage1_ghc14_given` is false when `ghc-9.8.4` is in the path;
  `apply_host_farm` materializes only after that predicate;
  `--with-build-compiler` stays bootstrap 9.8.4). AC6 of a new drv
  would be two realizations of **that** drv after a MAY, not
  `0qpldayc` / `1wax7zhy`.
- **Q5 DECISION:** MUST NOT wire wrap-only (helper + remove fwrite +
  objdet) after this review. `e6_may_proceed=false`.
  `goal_0020_may_complete=false` even if a later MAY wires a
  revised helper.

## Holes that forbid wiring (FACT / INFERENCE)

1. **CPP break (FACT):** `proposed_wrapper_script` is
   `exec python3 "{helper}" --real-ghc "{real_ghc}" --out "{out}" -- "$@"`.
   `proposed_optp_out_stable.py` has no `if __name__ == "__main__"`,
   no argparse, no `os.execv` of real GHC. Python would load the
   module and exit 0. Cabal would treat host `ghc` as success
   without compiling. CPP would not run. That is a hole that
   **would break CPP**.
2. **`@rsp` on error (INFERENCE if a governor-written main is
   added outside review):** the transform functions raise
   `OptPOutStableError` and do not pass the original `@file`
   through. Tests assert the raise. A wrap `main` was not
   reviewed. Wiring this file cannot satisfy fail-closed exec.
3. **Shared re-emitted rsp (FACT in helper; concurrency is
   HIGH):** `ghc_argv_after_transform` always writes
   `{cwd}/.p-det-optp-out-stable/ghc.rsp`. Cabal Dummy raw argv is
   a single absolute `@/tmp/…/ghcNNNN-NN.rsp`. `mbWorkDirLBI` is
   `setupWorkingDir` and is unset in the GHC Makefile Cabal
   invocation, so wrap cwd is Cabal cwd (source root) for every
   package. Cabal `determineNumJobs NoFlag` is 1 (Serial). GHC
   package-wide `-j` in `cabal.project.common` `program-options` is
   **intra-process**. Sequential reuse of a fixed `ghc.rsp` is
   therefore not a proven live race. It remains a wrap contract
   defect: unique names (Cabal already uses unique temp rsp files)
   were not proposed. Proposal cleanup of the whole shadow directory
   would delete other invocations' copies if wrap cwd is shared.
4. **Traversal (FACT: rejected):** `-optP$out/../…`, symlink under
   `$out`, and `-optP$out` itself raise. Prefix check uses
   `$out + "/"`. `realpath` must stay under `realpath($out)`.
5. **9.8.4 (FACT: not wrapped by live farm predicates).** Removing
   fwrite also removes the DX1 unrecognised-flag tripwire **if**
   9.8.4 were ever wrapped. Guards must stay. Bare `python3` on
   PATH is a new wrap PATH dependence; live wrap uses an absolute
   `real_ghc`.

## Live recipe (FACT)

Catalog SHA-256 from root `SHA256SUMS` / `MANIFEST.json` (not
recomputed; no process-exec hashlib):

- `nix/native-ghc.nix`
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
  (5636 bytes)
- `nix/cabal-e1-storedir-wrapper.py`
  `13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8`
  (13166 bytes)

`THREADS=1`. `enableParallelBuilding = false`. Comment
`Do not add E6-E7`. Wrapper
`exec "<real-stage1-ghc>" -fobject-determinism -fwrite-if-self-recomp-flags "$@"`.
Pin `2c2ebfa8a18a017f023d3681efc98e6731281abd`.

## After this review (governor only)

MUST NOT edit `nix/cabal-e1-storedir-wrapper.py` or
`nix/native-ghc.nix` from this proposal. MUST NOT complete Goal
0020. MUST NOT unblock Goal 0001. MUST NOT start E6/E7. MUST NOT
write `oracle/expected/0001`. MUST NOT push.

A revised helper that is a real wrap program (fail-closed CLI,
never pass original `@` through, unique re-emitted rsp, absolute
interpreter, 9.8.4 still unwrapped, fwrite still separated) needs
its own isolated review before any MAY.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`.
