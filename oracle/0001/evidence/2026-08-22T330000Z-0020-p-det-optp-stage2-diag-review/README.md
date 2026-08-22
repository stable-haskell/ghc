<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-DIAG review

**VERDICT: MAY wire** — copy
`oracle/0001/evidence/2026-08-22T320000Z-0020-p-det-optp-stage2-diag/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py` only (`ARGV_SHAPE_ON_ERROR=True` + Rev 8 docstring).

## MUST NOT

- Broaden `QUERY_PASSTHROUGH_TOKENS`
- Treat shape enable as a semantic fix for `OptPOutStableError`
- `--rebuild` until subclass known and a separate MAY for any semantic fix
- Leave `ARGV_SHAPE_ON_ERROR=True` into any AC6 run (set `False` in a dedicated commit after diagnostic capture / trusted wrap-probe `err=`)
- Start E6 / E7
- Complete Goal 0020 / fill AC6 / write `oracle/expected/0001/`
- Unblock Goal 0001
- Add `-I.` / `-iquote .` / restore fwrite / restore `cleanup_shadow` into `main()` `finally`
- GC incomplete out `izarymsg` / discard DX1 untracked evidence
- Push

## Checks

1. Diff proposed vs live is **only** Rev 8 docstring + `ARGV_SHAPE_ON_ERROR False→True`.
2. Shape line remains fail-closed redacted (prior `ArgvShapeDiagnosticTests` + `test_optp_stage2_diag`).
3. Full `native-ghc` first-realization is **not** required if an isolated wrap probe recovers a trusted `err=`; otherwise one supervised first realization of the new drv (no `--rebuild`) is the MAP capture path.
4. After capture: MUST flip flag `False` before AC6.
5. Shape enable is diagnostic-only; transform still raises.
6. E6/E7 forbidden; Goal 0020 incomplete; AC6 empty.

Isolation: worktree `stage2-diag-may` @ `f9a33f4e…` branch `agent/cursor/0020-p-det-optp-stage2-diag-review`. `children_active=false`. No live nix edit in this review.
