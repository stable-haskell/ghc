# AC8/AC9 overlay build: UNRESOLVED, now building by the no-wrapper route

Verdict: **UNRESOLVED**. Not FAIL, and no longer fully blocked.

**UPDATE, 2026-09-06 01:44.** The E4-WRAPPED route is blocked as described
below. The NO-WRAPPER route is not: directed to run once and stop rather than
retry, it configured and is now building
(`no-wrapper-progress.log`, 23 KB: `Installing splitmix-0.1.3.2`,
`Building unordered-containers-0.2.21`, `Building cabal-install-3.17.0.1`).
Six ghc/cabal/make processes live at the time of writing.

So the governor decision below narrows: nothing needs to change in `nix/` to
GET A BUILD. What still needs deciding is what the no-wrapper build COSTS,
because the E4 wrapper is what normalises generated tool paths.

**The cost, stated plainly so AC9 cannot quietly overclaim.** A compiler built
without the E4 wrapper has tool paths pointing at its own store path rather
than a normalised declared out. It is therefore NOT byte-comparable with the
pinned oracle, and no determinism claim of the kind Goal 0001 established for
the oracle transfers to it. AC9 asks whether the adapter patch is "small,
documented, and isolated enough for a future release adapter" -- that question
is answerable about the PATCH from a no-wrapper build, but any statement about
reproducibility of the resulting compiler is not.

AC8 and AC9 remain NOT DEMONSTRATED until the build completes and the seam is
exercised. A build in progress is not a result.

## What actually happens

The overlay derivation builds far enough to invoke its E4 bootstrap wrapper,
which then refuses. Verbatim in `e4-wrapper-failure.txt`:

    ValueError: live_out must be an oracle store path
      nix/tool_paths_out_normalize.py:139 resolve_declared_out_from_live_out
      via optp_out_stable.py:5559 apply_tool_paths_normalize
      inside /nix/store/...-ghc-jvm-overlay-9.14/e4-bootstrap-ghc/bin/

`nix/tool_paths_out_normalize.py:30` pins
`ORACLE_OUT_NAME = "ghc-jvm-native-oracle-9.14"`, and line 138 rejects any
`live_out` that does not contain it. The overlay's out is
`ghc-jvm-overlay-9.14`, so the refusal is BY DESIGN: the wrapper exists to keep
generated tool paths pinned to the oracle, which is what makes the Goal 0001
oracle reproducible.

## The bypass that must not be used

`resolve_declared_out` honours `GHC_JVM_ORACLE_DRV`, which would skip the
`live_out` check entirely. `nix/tool_paths_out_normalize.py:20` documents it as
overriding discovery **for tests**.

Setting it here would pin the OVERLAY's tool paths to the ORACLE's declared
out. The build would go green while emitting a compiler whose recorded tool
paths point at a different derivation. That is a false green of exactly the
kind this goal has been correcting all day, and it is not to be used to
unblock AC8.

## Why this is a governor decision

Both remaining routes touch `nix/`:

  * give the overlay its own declared-out handling, or
  * build the overlay without the E4 wrapper and accept that its tool paths are
    not normalised, which needs a documented statement of what that costs.

The delegate lease for `0002-overlay` denies `nix/`, and the lease is NOT being
widened: `nix/` carries the determinism harness the Goal 0001 oracle rests on,
and a delegate editing it could invalidate six PASS-WITH-BOUND verdicts to
unblock one criterion. That trade is not worth making silently.

## Cost of the wrong call

Roughly 13 minutes were spent retrying a command that fails in 8.2 seconds,
because the failure was inside a subtask whose stderr the pane does not render.
The retry loop was stopped and the delegate directed to capture the
no-wrapper error once, to `/private/tmp/ov-nowrap.log`, and stop.

## Status of the criteria

  * AC8 -- NOT STARTED. No seam exists until a patched compiler runs.
  * AC9 -- NOTHING TO MEASURE. `patches/ghc/0001-adapter-export-hook.patch`
    exists (55 lines, uncommitted in `.worktrees/0002-overlay`) but has not
    been built, so no claim about it being "small, documented and isolated
    enough for a release adapter" is supported yet.
