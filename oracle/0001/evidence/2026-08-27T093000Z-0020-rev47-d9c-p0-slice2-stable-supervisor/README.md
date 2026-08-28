# D9c P0 slice 2: stable owned-client supervisor teardown (093000Z)

Bounded remediation slice from parent integration commit `f8798c9ce90df699822d9ccaf61655f85644caad` (Goal 0020 slice 1 integrated). Adds append-only contract schema v4 (`080000Z` label), `OwnedProcessGroupLease.launch` ownership machine, `run_supervised_d9c_stable` production cancellation, `D9cSupervisionTimeline` typed 180s deadlines, and focused regressions.

**Directory labels `093000Z` and `080000Z` are opaque evidence identifiers, not UTC timestamps.**

## Scope

| Artifact | Role |
|---|---|
| `113500Z/.../probe-contract.json` (design) | Frozen `schema_version: 2` (`69ec5809…`) |
| `061000Z/.../probe-contract.json` (label) | `schema_version: 3`, append-only deadlines block |
| `080000Z/.../probe-contract.json` (label) | `schema_version: 4`, P0-02 stable supervisor enforcement fields (append-only; cleanup enforcement evidence pending eleventh review) |
| `080000Z/.../execution-v4` (label) | Append-only execution binding record (denied; binding commit null pending integration); local `SHA256SUMS` + `artifact-hashes.json` included in reviewed-path digest |
| `scripts/owned_process_group_lease.py` | reaper admission before Popen, kqueue anchor, total finalize HOLD |
| `scripts/agent_supervisor.py` | `run_supervised_d9c_stable` production SIGTERM/SIGINT + launch machine |
| `tests/provenance/test_d9c_p0_slice2_stable_supervisor.py` | focused regressions + eleventh-remediation tests |
| `tests/provenance/test_d9c_p0_slice2_parent_red_characterization.py` | 6 parent-compatible failing-first characterization tests |

## First through tenth adversarial rejection

Recorded in `first-adversarial-rejection-record.json` through `tenth-adversarial-rejection-record.json`: **commit_permitted false**, **live_probe_permitted false**. Ops incident: `third-adversarial-rejection-ops-incident-2026-08-28T031800Z.json`. Staging hygiene: `staging-hygiene-record.json`.

**Second adversarial rejection:** a second read-only review occurred historically, but **no standalone rejection record is preserved** under this evidence directory (searched; reconstructibility **false**; theme count unavailable). Do not invent a `second-adversarial-rejection-record.json`.

**Invalid gate captures:** ninth make-ready (`invalidated-make-ready-ninth-*`); combined tail pipeline PGID 84759 (`invalidated-gate-combined-slice2-slice1-2026-08-28T021400Z-*`); Slice1 admission hang PGID 94847 (`invalidated-slice1-separate-2026-08-28T022620Z-*`).

v4 cleanup enforcement evidence remains **pending until eleventh adversarial review**.

## Red evidence (parent f8798c9)

| | Value |
|---|---|
| Parent tree | detached worktree at `f8798c9`; main tree unmodified |
| Test module | `test_d9c_p0_slice2_parent_red_characterization.py` only |
| Structural | **4/4 FAIL** — legacy D9c wiring, missing stable modules (`structural-red-test-output.txt`) |
| Behavioral | **1/1 FAIL** — leader exit returns with `client_cleanup=None`; same-group descendant live (`behavioral-red-test-output.txt`) |
| Pre-fix diff | **not captured / not reconstructible** |

## Green evidence (twelfth-rejection pre-review gates)

| | Value |
|---|---|
| Focused failfast Slice2 | **115/115** |
| Separate Slice2 + parent | **121/121** |
| Separate Slice1 | **142/142** |
| Protected Slice1 pair | **2/2** (`TenthReviewExecutorTests` admission + concurrent retain) |
| Broader / D9c | **450/450** = 187+142+121 |
| Make ready | bounded 600s external capture only; full final staged SHA **external/non-self-embeddable** |
| Same-process combined green | **not claimed** |
| Staged SHA at eleventh rejection | `7449f122fd6b01910d2e4a0f5b0956896a44543bb28e02268187fd2645e05a8a` |
| Reviewed digest at eleventh rejection | `61c4063faf22df6a5e8569606c4e03aed559db3f6e66c4dce9e11d31fdfba863` |
| Staged diff binding command | `git diff --cached --binary` |
| Frozen v2 hash | `69ec5809e433a18e596506caaeeefa5a9c8b6204b175c5890c114a3ecced04d7` |
| v4 contract hash | `bd2a9896f317bb4eb762c457441c1763f677f991e78f1ea63ef0047c94dfea42` |
| Slice 1 | byte-identical to HEAD |

**Invalid gate captures:** ninth make-ready (`invalidated-make-ready-ninth-*`); eleventh stale-manifest meta-only (`invalidated-make-ready-eleventh-2026-08-28T025800Z-stale-manifest.meta.json`); twelfth make-ready expected-set and artifact-hashes meta-only (`invalidated-make-ready-twelfth-2026-08-28T041200Z-*`, `invalidated-make-ready-twelfth-2026-08-28T041800Z-*`); combined tail pipeline PGID 84759; Slice1 admission hang PGID 94847; identity order-dependent failure; failfast tearDownModule stale slot meta.

## Adversarial review

**First through eleventh review final rejections recorded** (second: review occurred, standalone record not preserved). Eleventh remediation complete including post-Popen bind and global reaper pollution scrub; gated for **twelfth** fresh read-only adversarial review. **commit_permitted false**; **live_probe_permitted false**.

## Hard false

live probe / nix build / P0-01 closed / P0-02 cleared / P0-03 fixed / push / commit until eleventh review / pkill or pattern kill
