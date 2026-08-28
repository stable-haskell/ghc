# One-shot D9c execution clearance (180000Z)

Append-only successor to consumed/refused `2026-08-28T170000Z-0020-rev47-d9c-one-shot-execution-clearance-v5`.

- Deny-by-default; live/probe execution prohibited.
- Pins `--option sandbox true`.
- Darwin packed-ps identity remediation (post-`362caee` rejection): args argv0 is used only when truncated `/nix/store` `comm` is an exact prefix of a fully valid canonical argv0; `ProcessIdentitySnapshot.canonical_executable_path` is preserved; topology tolerance requires that same exact path prefix-match.
- 170000Z diagnosis: **verified** from preserved parsed outcome records + current Darwin `ps` reproduction (`lstart` = `Fri 28 Aug 14:04:55 2026`); **inferred** mechanism (raw 170000Z `ps` bytes were not preserved).
- Independent review of `362caee`: REJECTED; remediation gated for fresh review.
- Authoritative staged digest: external-only `git diff --cached --binary`.
- Standing envelope: 14400/3600, jobs1, cores4, offline, no rebuild, one attempt.
- P0-03 / D9C-IMPL-P1-06 remain open_outcome_based_until_capture.
