<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-PATH-TRACE adversarial review (780000Z)

Isolated read-only review of `770000Z` path-trace proposal at parent `a5fae00`.
Reviewer did not wire, build, or mutate live helper/nix/flake.

## Verdict

**MAY** wire diagnostic path-trace capture only after operator authorization.
**MUST NOT** wire in this slice. `semantic_wire_may_proceed: false`.

## Scope of MAY

Copy `proposed_optp_out_stable.py` (`8436b95e…`) over `nix/optp_out_stable.py`
and add `GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1` to capture drv only. One supervised
NEW-drv per `capture-plan.md`. Revert helper and all capture enablement
post-run.

## Checklist

| Check | Result |
|-------|--------|
| Conclusive rejection locate | PASS — `branch=no_writable_candidate` vs `dest_root_not_writable` distinct |
| Redaction safety | PASS — no raw `/nix/store/` in trace; secrets → `<redacted>` |
| Diagnostic non-interference | PASS with caveat — trace gated on triple env; default off; semantic path unchanged when off |
| Ordering/determinism | PASS — fixed key order; `ord=` per invocation; capped 64 lines |
| Cleanup | PASS — round-trip tests pin live SHA-256 |
| Repeated-failure scope | PASS — addresses 760000Z single-invocation gap only; no AC6 claim |

## Caveats (INFERENCE)

- In-build trace cannot prove post-error Cabal continuation behavior.
- `topo_h` distinguishes topology, not inode identity across runs.
- If all candidates share `w_ok=0`, trace proves aggregate failure but operator
  must still map `topo` suffix to Nix layout manually.

## MUST NOT

- Wire before operator authorizes 780000Z MAY slice
- Semantic change beyond embedded `d55edb4a` combined helper
- `--rebuild` `d4x8nwk` / `5qbzcn4a` / `d3402mv6` / other incomplete outs
- Leave `GHC_JVM_OPTP_CAPTURE*` on routine `.#native-ghc`
- E6/E7, Goal 0020 completion, oracle/expected/0001, push
