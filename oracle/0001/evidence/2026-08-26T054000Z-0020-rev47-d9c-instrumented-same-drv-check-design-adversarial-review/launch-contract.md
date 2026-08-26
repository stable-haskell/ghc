# D9c launch contract (design-held; not authorized)

Standing authorization for **one** instrumented-drv `nix-build --check --keep-failed` only. Not stock Rev47 check-rebuild. Not Wire20. Not a recipe semantic fix.

**063000Z correction review:** `integration=false`, `launch=false`, `live-proof=false`. Cancellation targets **only** the owned client session/PGID. External nix-daemon builders are observed (identity tuples) but never signaled or killed.

## Purpose

Smallest same-derivation diagnostic on drv `c6x86xrq…` after first out `j3dw1avd…`. Compare first vs check pass for `Paths_Cabal` / `Paths_haddock_api` markers, autogen MD5, and lib `.hi` src hashes.

## Outcome taxonomy (required)

| outcome | meaning |
|---------|---------|
| `identical` | `--check` succeeds; first vs check hashes equal |
| `mismatch` | hash comparison fails; `--keep-failed` output retained and allowlisted paths copied+hashed |
| `builder-failure` | Nix/builder error unrelated to hash equality |
| `supervisor-stop` | wall/no-output/log/process/memory/disk cap or attribution structured stop |
| `attribution-error` | ps/parse/OSError during owned-client sampling |
| `attribution-unavailable` | owned PGID empty while child live, or descendants not coverable |
| `attribution-refused` | unrelated token decoy, concurrent same-drv ambiguity, or PID reuse |
| `network-preflight-failure` | closed closure / sandbox / offline preflight not satisfied |
| `negative-canary-pending` | future reviewed negative network canary not yet run |

## Preconditions

1. 053000Z D9b post-run accepted; first out preserved (`.cache/native-ghc-standing-auth-rev47-d9b-capture`).
2. Separate explicit operator authorization for **D9c launch** (not AGENTS.md rule 14 alone).
3. Host `nix show-config` records current `sandbox=false`; launch requires verified `sandbox=true` for the attempt plus documented non-fixed-output and `allowLocalNetworking=false`.

## Network denial (Darwin / Nix 2.35.2)

All required before argv:

| check | required |
|-------|----------|
| closed store closure for drv | yes (`nix path-info` / `nix-store -qR`) |
| `--offline` | yes |
| `--option substitute false` | yes |
| `--option sandbox true` (verified at launch) | yes |
| non-fixed-output builder | yes (recorded) |
| `NIX_BUILD_SANDBOX_ALLOW_LOCAL_NETWORKING=false` | yes |
| negative network canary | future reviewed gate (not blocking design) |

`substitute=false` alone is **not** network-off proof. D9b `offline_substitute_false` label did **not** prove network denial.

## Ordered steps

1. Preflight resources per `docs/operations/RESOURCE-BUDGETS.md`.
2. **Pre-launch preservation (before argv):** copy into evidence `first-pass/` + `manifest.sha256`:
   - full package logs (`Cabal-3.17.0.1`, `haddock-api-2.33.0`);
   - raw `Paths_Cabal.hs`, `Paths_haddock_api.hs`, `Paths_Cabal.hi`, `Paths_haddock_api.hi`.
3. Build launch plan from `fixtures/launch-contract-schema.json` via `scripts/d9c_launch_contract.py` (**do not execute** until separately authorized).
4. Run **one** supervised `nix-build --check --keep-failed` on drv `c6x86xrqcx6f5sdcdcwyzcmk8phsy82i-ghc-jvm-native-oracle-9.14.drv`:
   - `--max-jobs 1`, `--cores 4`, `--offline`, `--option substitute false`, `--option sandbox true`, **no** `--rebuild`;
   - no-output **≤ 1200s**; wall ≤ 14400s;
   - `--no-out-link` or evidence out link `.cache/native-ghc-standing-auth-rev47-d9c-check`.
5. **Mismatch preservation:** after failure with retained `.check` output, copy+hash fixed allowlist paths from `mismatch_preservation.keep_failed_allowlist` into evidence `keep-failed/`.
6. Supervisor records **owned-client scope only** for caps:
   - `peak_nproc_client_pgid`, `peak_rss_client_pgid_bytes` (simultaneous poll peaks only);
   - `attribution_worst_state` preserved across polls (`ok` < `unavailable` < `refused` < `error`);
   - unavailable/error/refused → structured stop (never counted as zero);
   - decoy/ambiguity/PID-reuse → `attribution-refused`;
   - disk scopes: non-overlapping, low-frequency `statvfs` floors + shallow footprint growth caps (no per-0.2s rglob);
   - `client_cleanup` record after owned-client-only termination;
   - `wait_process_group_gone` inspects PGID membership.
7. Post-run gates + fresh adversarial review.

## Required supervisor fields

- `peak_nproc_client_pgid`
- `peak_rss_client_pgid_bytes`
- `attribution_worst_state`
- `disk_growth_bytes`
- `stop_reason`
- `client_cleanup`
- `decoy_detected` / `same_drv_ambiguity` / `pid_reuse_detected`

## Hard false

- `fix_permitted`: false
- `retry_permitted`: false
- `wire20_permitted`: false
- `integration`: false
- `launch_permitted_now`: false
- `live_proof`: false

## Non-goals

- Does not explain 170000Z stock Rev47 check drift.
- Does not kill or signal token-matched daemon/build PIDs.
- Does not claim complete-tree supervision or network denial until live proof.
