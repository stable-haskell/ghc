# One-shot D9c execution clearance (151000Z)

Append-only successor to deny-by-default `2026-08-28T180000Z-0020-rev47-d9c-one-shot-execution-clearance-v5`.

- Deny-by-default; no AUTHORIZED / authorized.json; live/probe/clearance false.
- Binds accepted commits through LaunchBinding race fix `2e79a40` and progress HEAD `b73e9f8` (at package).
- Pins committed sampler / subprocess budget / preflight / runner hashes and protected Slice1 `602d20ca…`.
- Preserved 135600Z LaunchBinding flake log (`a02088af…`) and race diagnosis (not erased by green).
- Standing envelope: 14400/3600, jobs1, cores4, offline, sandbox true, substitute false, no rebuild, one attempt.
- Operational: process-group cleanup, preserve incomplete evidence, restore wiring, post-run gates.
- Authoritative staged digest: external-only `git diff --cached --binary`.
- Do not reuse 170000Z or 180000Z for a new clearance attempt.
