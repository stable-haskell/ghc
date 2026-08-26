# Exact future D9b launch contract (not authorized by 035000Z)

Standing-auth for **one** instrumented realization only. Not a 170000Z check-rebuild retry. Not Wire20. Not a recipe semantic fix. AGENTS.md §14 standing capture-retry auth does **not** auto-authorize this instrumentation launch.

## Preconditions

1. Design+tests on tree with `nix/paths_srchash_capture.py` + characterization suite green.
2. P1/P2 remediations present (IO swallow; absolute non-store `CAPTURE_DIR`; no JSON truncation).
3. Explicit operator authorization naming D9b launch (separate from this review package).

## Ordered steps

1. Preflight host resources per `docs/operations/RESOURCE-BUDGETS.md`.
2. Copy pinned GHC `Downsweep.hs` and apply `apply_downsweep_capture_hook` (temporary overlay only).
3. Wire overlay into the stage build **only for this attempt**; plan restore of stock pin contents.
4. Set `GHC_JVM_PATHS_SRCHASH_CAPTURE=1`.
5. Prefer stderr markers surviving Nix logs; optionally set `GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR` to an absolute path **outside** `$out` and `/nix/store`.
6. Run **one** supervised offline build: `--max-jobs 1`, `--cores 4`, **no** `--rebuild`, wall ≤14400s, combined no-output ≤3600s, process-group cleanup.
7. Preserve incomplete outputs, stderr markers, and any JSON evidence; restore temporary Downsweep wiring.
8. Post-run gates + fresh adversarial review of capture vs check Paths `mi_src_hash` / file MD5 before any further authorization.

## Hard false

- `fix_permitted`: false
- `retry_permitted`: false (no automatic second attempt)
- `wire20_permitted`: false
- `ac6`: false
- push / attribution: false
