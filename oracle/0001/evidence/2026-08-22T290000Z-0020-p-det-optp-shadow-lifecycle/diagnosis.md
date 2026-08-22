<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-SHADOW-LIFECYCLE — diagnosis (after review-146)

Parent: `6bd704d` (evidence after annotated `review-146` on `7edd669`).
Live helper SHA-256 still
`6740cc618f201df561c3562610b689f92e1545599d556384c6b85481a0f5e57a`.
No live helper edit in this evidence. No `--rebuild`. Not E6/E7.

## FACT — GHC 2c2ebfa8 CmdLine

From `compiler/GHC/Driver/CmdLine.hs` (store
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`, rev
`2c2ebfa8…`):

- `runEwM` seeds the current parse arg with
  `panic "processArgs: no arg yet"`.
- `@rsp` handling calls `handleRespFile` / `parseResponseFile`
  **without** `setArg`.
- On open failure, `parseResponseFile` calls `addErr`, which
  pattern-matches `L loc _` and forces the seed → **panic**, not
  `Could not open response file` as a normal diagnostic path.

Oracle GHC
`/nix/store/llniv2pm…/bin/ghc` (E5 first realization, 9.14) with a
missing `@rsp` reproduces that panic (`EXIT:1`). See
`captured/missing-rsp-processArgs.txt`.

## FACT — live helper lifecycle

- `unique_rsp_path` places transformed `@rsp` files under shared
  `cwd/.p-det-optp-out-stable/ghc.*.rsp`.
- `main()` `finally` always calls `cleanup_created` then
  `cleanup_shadow(os.getcwd())`.
- `cleanup_shadow` walks and unlinks **every** file under the shared
  shadow directory, then `rmdir`s it.

## FACT — 0rmxc88s

Drv `0rmxc88s` / incomplete `fin8mr4i`: C-library install completed
(0× `OptPOutStableError`); three of four concurrent `rts-1.0.3`
flavour configures panicked `processArgs: no arg yet`;
`threaded-nodebug` succeeded. No `--rebuild`.

## PROOF (deterministic concurrent reproducer)

`reproducer_concurrent_cleanup.py` (same evidence dir):

1. Materialize a Cabal-like `@rsp` transform into a unique shadow rsp
   (invocation A).
2. Hold that rsp path.
3. Call `cleanup_shadow(cwd)` as if invocation B finished.
4. Observe A's rsp path is gone.
5. Feed `@` that missing relative path to oracle GHC 9.14 →
   `processArgs: no arg yet`.

That closes the hypothesis: shared-tree `cleanup_shadow` **can**
unlink another invocation's in-flight transformed `@rsp`, and the
pinned GHC driver panics exactly as recorded on `0rmxc88s`.

## INFERENCE (fix direction — not wired)

- Unique per-invocation rsp cleanup only (`cleanup_created` filtered
  to `ghc.*.rsp`).
- Shared immutable shadow headers remain for the build phase.
- Do not call `cleanup_shadow` from `main()` finally.
- Bounded explicit cleanup outside concurrent GHC, or Nix sandbox
  discard.
- Preserve stable hashed `-optP` relative strings and CPP bytes.
- No `-I.` / `-iquote`, no fwrite restore, no E6/E7.

See `proposal.md` and `proposed_optp_out_stable.py` (rev 7).
