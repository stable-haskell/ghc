# One-shot D9c execution clearance (170000Z)

Append-only successor to consumed/invalid `2026-08-28T150000Z-0020-rev47-d9c-one-shot-execution-clearance-v5`.

- Deny-by-default until exact external review permits live+execution.
- Client argv pins `--option sandbox true`.
- Preflight verifies effective sandbox with the same option.
- Authoritative staged digest: external-only `git diff --cached --binary` (never self-embedded).
- Standing envelope: wall 14400 / no-output 3600 / jobs 1 / cores 4 / offline / no rebuild / one attempt.
- P0-03 and D9C-IMPL-P1-06 remain open_outcome_based_until_capture.

## Consumed / refused

Attempt budget consumed with probe-refused (Darwin packed-comm identity). AUTHORIZED removed. Do not retry under this evidence id.

## Outcome artifacts

Preserved and hashed: `attribution-probe-result.json`, `bounded-discovery-trace.json`, `process-shape-snapshot.json`, `supervised-capture-outcome.json`, empty `probe.stdout` / `probe.stderr` (with `.meta.json`). Raw `ps` stdout bytes from the attempt were not captured; Darwin packed-column diagnosis is inferred from those records plus a current read-only Darwin reproduction (current Darwin `lstart` = `Fri Aug 28 14:04:55 2026`; historic packed-row truncation remains inferred, not verified).
