# One-shot D9c execution clearance (180000Z)

Append-only successor to consumed/refused `2026-08-28T170000Z-0020-rev47-d9c-one-shot-execution-clearance-v5`.

- Deny-by-default until exact external review.
- Pins `--option sandbox true`.
- Darwin packed-ps identity fix: `effective_normalized_nix_comm` uses args argv0 when packed `comm` truncates.
- Authoritative staged digest: external-only `git diff --cached --binary`.
- Standing envelope: 14400/3600, jobs1, cores4, offline, no rebuild, one attempt.
- P0-03 / D9C-IMPL-P1-06 remain open_outcome_based_until_capture.
