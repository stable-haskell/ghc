<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 cross-store semantic production wire (063400Z)

Exactly one supervised NEW-drv from HEAD `84487ec` with live helper
`2c780da1…` (060700Z). Temporary capture package for stage2-host Cabal-syntax
ord=1 traces. Caps: **no_output=3600s**, **wall=14400s**. No `--rebuild`.

**Prior:** 044400Z forensic (`rel_has_store_hash`); 060700Z semantic in live.

## Outcome (FACT)

| Field | Value |
|-------|--------|
| Result | **failed** before stage2-host Cabal-syntax |
| Wall | 1215.0s; `stop=None`; nix exit 1 |
| Failure | `host:rts-1.0.3-threaded-debug` — `FileExistsError` on `.p-det-optp-out-stable` mkdir |
| Drv / out | `izqnk22…` / `plgjvy5h…` (preserved; no `--rebuild`) |
| H2010 falsifier | **unevaluated** (no stage2-host Cabal-syntax log) |
| Recipe | restored; helper `2c780da1…` retained |

See `diagnosis.md`, `measurements.json`, `orphan-cleanup.md`, `preflight.md`.
