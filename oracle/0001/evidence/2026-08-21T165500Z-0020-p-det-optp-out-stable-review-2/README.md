<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated P-DET-OPTP-OUT-STABLE review 2

Fresh read-only adversarial review at HEAD
`c35c213fbc1cb1d783450038ec921b9074e2fbff`
(subject: Add fail-closed CLI main to the unwired optP helper.).
Isolation: Goal 0020 active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. No nix-build, no native-ghc, no
live-recipe edit, no E6/E7, no children, no post-process, no push, no
git commit. Writer `conclusion.json` booleans were not trusted. Prior
review at `4d875fc6` / MUST NOT 6d4ecb9 (helper had no `main`) is not
re-used as the verdict.

**VERDICT: MUST NOT proceed for live wrap wiring of
P-DET-OPTP-OUT-STABLE.**

- `e6_may_proceed=false`
- `e7_may_proceed=false`
- `goal_0020_may_complete=false`
- `goal_0001_may_unblock=false`

The 6d4ecb9 no-`main` hole is closed in source: `main` parses
`--real-ghc` `--out` `--`, transforms, `subprocess.run`s real GHC,
cleans the shadow directory, returns 2 on `OptPOutStableError`,
re-emits a unique `@rsp`, and refuses to forward the original `@`.
`proposed_wrapper_script` requires an absolute python/helper/real_ghc.
That is not enough to wire. A remaining CPP hole still forbids live
wrap wiring.

## Q1–Q5 (independent of writer JSON booleans)

- **Q1 FACT:** Live `nix/cabal-e1-storedir-wrapper.py`
  `wrapper_script` is still
  `exec "{real_ghc}" {OBJDET} {FWRITE} "$@"`. Catalog SHA-256
  `13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8`
  (13166 bytes). Full-file read: no import of
  `proposed_optp_out_stable`, no `P-DET-OPTP-OUT-STABLE`, no
  `.p-det-optp-out-stable`. `nix/native-ghc.nix` catalog SHA-256
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
  (5636 bytes) has `THREADS=1`, `enableParallelBuilding = false`,
  `Do not add E6-E7`. No `ghcversion-file`, no `no_uuid`.
- **Q2 FACT:** `proposed_optp_out_stable.py` now has `main` /
  `if __name__ == "__main__"`. `parse_helper_argv` requires
  `--real-ghc` and `--out` (absolute) and `--` user argv.
  `ghc_argv_after_transform` prepends `-fobject-determinism` and,
  when the original argv had `@`, writes a `tempfile.mkstemp` rsp
  under `.p-det-optp-out-stable/` (not a fixed `ghc.rsp`). `main`
  raises `OptPOutStableError` if any remaining `@` argv does not
  start with `@.p-det-optp-out-stable`. On transform error there is
  no `subprocess` of real GHC (`rc = 2`). `finally` deletes the
  shadow directory. `proposed_wrapper_script` is
  `exec "{python}" "{helper}" --real-ghc "{real_ghc}" --out "{out}" -- "$@"`
  and rejects a non-absolute python/helper/real_ghc and any `fwrite`
  in those identity strings. Recursive `@` and unescape/escape still
  match the 2c2ebfa8 excerpts. Traversal/symlink/missing `@` still
  raise.
- **Q3 FACT:** `tests/provenance/test_optp_out_stable.py` contains
  `test_main_runs_fake_ghc_and_does_not_forward_original_rsp`.
  Other argv/`@rsp` tests remain: unescape/escape example, nested
  `@`, missing/symlink/empty `@`/depth, Dummy-like rsp, Id extra
  `-optP-D`/`-Wno` unchanged, space-separated `-optP`, concurrent
  copy, live wrap still has fwrite. There is **no** test that
  Darwin `clang -E -include` of a cwd-relative shadow path succeeds
  when the primary source is a nested module.
- **Q4 FACT:** DX1 fwrite is still separated (present on the live
  wrap, absent from `proposed_wrapper_script` and from
  `ghc_argv_after_transform`). 9.8.4 is never wrapped:
  `is_stage1_ghc14_given` is false when `ghc-9.8.4` is in the path;
  `apply_host_farm` materializes only after that predicate;
  Makefile `STAGE2_CABAL_BUILD` keeps `--with-build-compiler=$(GHC0)`
  (bootstrap 9.8.4). `test_e4_object_determinism` records
  `ghc-9.8.4: unrecognised flag: -fobject-determinism`, so OBJDET
  remains a 9.8.4 tripwire if the farm predicate ever fails.
- **Q5 DECISION:** MUST NOT wire wrap-only (helper + remove fwrite +
  objdet) after this review. `e6_may_proceed=false`.
  `goal_0020_may_complete=false` even if a later MAY wires a
  revised helper.

## Remaining hole that forbids wiring (FACT / INFERENCE)

1. **CPP break for nested modules (FACT of argv + GHC/clang
   pipeline; INFERENCE of search failure):** Cabal emits
   `-optP-include` then `-optP<absolute $out cabal_macros.h>` for
   **every** module, not Dummy only. Live DX2 `clang-E.txt` is
   `clang -E … -include /ABS/cabal_macros.h … Dummy.hs`. GHC
   `runSourceCodePreprocessor` (SCPHsCpp) passes `opt_P` through
   `augmentImports`. `workingDirectory` stays `Nothing` because
   Cabal 3.17 `ghcInvocation` uses `programInvocationCwd` (process
   cwd = package srcdir) and does **not** pass GHC `-working-dir`
   (explicit TODO in `Program/GHC.hs`). Dummy argv has `-i.` and
   `-I $out/.../build{,/autogen}` and **no** `-I.`. The helper
   rewrites the hashed `-optP` file to a **relative**
   `.p-det-optp-out-stable/$out-suffix` string. GCC documents
   `-include file` as if `#include "file"` appeared as the first
   line of the **primary source file**. Nested GHC modules (for
   example `libraries/ghc-internal/src/…`) would then search
   `dirname(source)/.p-det-optp-out-stable/…`, which does not
   exist. Absolute `$out` `-include` opens the file. Relative
   rewrite changes that. Dummy.hs at package cwd would likely
   still resolve; the wrap is not Dummy-only. Tests never invoke
   clang. That is a remaining hole that **would break CPP**.
2. **`@rsp` on error (FACT: fail-closed in this `main`):**
   `OptPOutStableError` returns 2 and does not `subprocess` real
   GHC. The original `@file` is not forwarded. The 6d4ecb9
   “python import and exit 0” hole is closed.
3. **Unique re-emitted rsp (FACT):** `tempfile.mkstemp` under the
   shadow directory. The prior fixed `ghc.rsp` name is closed.
   `cleanup_shadow` still deletes the **whole** shadow directory
   after GHC exits. E5 Cabal Serial plus GHC intra-process `-j`
   means this is not a proven live race. It remains a wrap
   contract defect if wrap cwd is ever shared concurrently.
4. **Traversal (FACT: rejected):** `-optP$out/../…`, symlink under
   `$out`, and `-optP$out` itself raise.
5. **9.8.4 (FACT: not wrapped by live farm predicates).** OBJDET
   remains an unrecognised-flag tripwire on 9.8.4. Removing fwrite
   still removes the DX1 fwrite tripwire **if** 9.8.4 were ever
   wrapped. Guards must stay. Not by itself a 9.8.4 leak of this
   helper.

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

A revised helper that keeps a hashed string free of `$out` **and**
keeps CPP opening the same bytes for nested modules (for example
absolute open of the shadow file plus a hashed alias that is not
cwd-relative quote-include, or an explicit `-I.` that is not an
`-optP` string, **plus** a clang nested-module `-include` test)
needs its own isolated review before any MAY.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`.
