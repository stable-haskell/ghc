<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-PATH-TRACE proposal (770000Z, not wired)

## Problem (FACT)

760000Z combined capture proved **one** stage2 host `Cabal-syntax-3.17.0.0`
OptP invocation (ordinal 1) with:

```
OptPOutStableError
OptPCaptureExc v1 err=other msg=source dir is not writable
OptPArgvCapture v2 modes=--make leftover=140 rsp=1 n=215 err=other
```

v2 argv shows `-outputdir`, `-odir`, `-hidir`, `-hiedir`, `-stubdir` tokens
(redacted). **UNKNOWN:** which candidate path fails `os.access(W_OK)`, whether
`library_make_shadow_root` or `materialize_one` raises, and cwd vs dir-flag
topology.

## Hypothesis (falsifiable)

When `GHC_JVM_OPTP_CAPTURE=1`, `GHC_JVM_OPTP_CAPTURE_V2=1`, and
`GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1` inside one supervised NEW-drv
`.#native-ghc-capture` build (helper `8436b95e…` proposed), the host
Cabal-syntax package log exports deterministic `OptPPathTrace v1` lines that
conclusively identify:

1. process cwd role and parsed dir-flag candidates;
2. raw-vs-realpath / symlink / exists / is_dir / w_ok / under_root per candidate;
3. selected `library_make_shadow_root` (if any);
4. each `materialize_one` `dest_root` attempt;
5. exact `branch=` on rejection (`no_writable_candidate` vs
   `dest_root_not_writable` vs `not_a_directory`);
6. invocation `ord=` matching the single proved host call.

Falsifier: capture build reaches Cabal-syntax failure with path-trace env on but
zero `OptPPathTrace v1` lines in package log, or lines omit the rejection
branch for `source dir is not writable`.

## Trace line format (deterministic; no raw store paths)

```
OptPPathTrace v1 ord=<n> evt=<kind> role=<role> flag=<flag> branch=<branch>
  topo=<suffix-topology> topo_h=<16-hex> raw_eq_real=<0|1> symlink=<0|1>
  exists=<0|1> is_dir=<0|1> w_ok=<0|1> under_root=<0|1>
```

- `topo`: last 8 path components with `/nix/store/<hash>-name` anonymized to
  `<store>/name` (no store hash semantics).
- `topo_h`: SHA-256 of `topo` (first 16 hex) for stable cross-run comparison.
- Secrets: `topo=<redacted>`, `topo_h=redacted`.
- Cap: 64 lines per invocation; default off unless all three capture env vars set.

## MAP (bounded; not wired; requires fresh 780000Z MAY)

1. Copy `proposed_optp_out_stable.py` (`8436b95e…`, base `d55edb4a…` + path trace)
   over `nix/optp_out_stable.py` only.
2. Apply `proposed_native_ghc_path_trace.fragment` to capture drv (adds
   `GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1` beside existing v1/v2 flags).
3. One supervised NEW-drv `.#native-ghc-capture --offline --max-jobs 1 --cores 4`
   (see `capture-plan.md`).
4. Extract `OptPPathTrace v1` lines from host `Cabal-syntax-3.17.0.0` package log.
5. Revert helper to `de900dd4…` and remove all capture enablement.

## MUST NOT

- Wire before 780000Z MAY
- Semantic rule change beyond `d55edb4a` combined helper embedded in proposal
- Leave path-trace or v2 capture env on routine `.#native-ghc`
- `--rebuild` incomplete outs (`d4x8nwk`, `5qbzcn4a`, `d3402mv6`, etc.)
- E6/E7, Goal completion, oracle/expected change, push

## Live diff summary (proposed helper only)

- `path_trace_enabled()` requires v1 + v2 + `GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1`
- `OptPPathTrace v1` instrumentation in `library_make_shadow_root`,
  `materialize_one`, and error flush in `main()`
- No change to default-off capture or semantic behavior when path trace off

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_path_trace_proposal.py`
