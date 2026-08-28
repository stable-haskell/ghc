# One-shot D9c execution clearance (180000Z)

Append-only successor to consumed/refused `2026-08-28T170000Z-0020-rev47-d9c-one-shot-execution-clearance-v5`.

- Deny-by-default; live/probe execution prohibited.
- Pins `--option sandbox true`.
- Post-`60f19aa` rejection: topology-before-args redesign — existing per-candidate args query is the post-topology exact identity check (no sixth command; Slice1 5-command expectation unchanged).
- Darwin `lstart` wording: `Fri Aug 28 14:04:55 2026`. Historic packed truncation remains inferred.
- Invalidated gate record: `invalidated-gate-slice1-protected-surface-2026-08-28T1320Z.json` (failed make check + prohibited Slice1 edit attempt; not green).
- Distinct flaky gate record: `invalidated-gate-preflight-launchbinding-flake-2026-08-28T135600Z.json` (`LaunchBindingError: exited child cannot bind to reserved slot` on `test_default_execution_preflight_deps_are_concrete`; later green rerun does not overwrite).
- Authoritative staged digest: external-only `git diff --cached --binary`.
- Standing envelope: 14400/3600, jobs1, cores4, offline, no rebuild, one attempt.
- P0-03 / D9C-IMPL-P1-06 remain open_outcome_based_until_capture.
- Residual limits: `residual-identity-observability-limits.json` (P2 same-second observability; P3 basename-only daemon portability).
- Post-`110907d` rejection: topology full canonical path must match discovery + args canonical paths.
- Post-`f1443fc` rejection: clearance `nix_tree_attribution_sha256` must equal committed sampler (`2a36e24c…`).
