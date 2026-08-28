# D9c clearance-prep: verified open-blocker matrix (non-live)

Parent HEAD: `776ee25`. Immutable sources only — **does not edit** 003500Z denial or v4 contract.

Label mapping (v4 `label_mapping_note`): operator P0-02 = stable client (003500Z P0-03 wording); operator P0-03 = daemon tree (003500Z P0-02 wording).

## Operator / contract blockers (still open for live)

| ID | Source | Status after Slice1–4 | Non-live closeable? | Notes |
|---|---|---|---|---|
| Operator P0-01 (003500Z P0-01) | Blocking ps before wall | **Mitigated by Slice1** subprocess budgets; `claims_p0_01_fixed` still false on Slice1 record | Partial only | Slice1 accepted mechanism; contract does not claim fixed |
| Operator P0-02 (003500Z P0-03 wording) | Stable identity teardown | **Slice2 claims_p0_02_fixed true** for owned-client path | Mechanism yes | Does not close 003500Z daemon-tree wording |
| Operator P0-03 (003500Z P0-02 wording) | Daemon-owned builder **tree** disappearance | Slice3 builder-set + Slice4 tree prove **non-live**; v4 `p0_03_daemon_disappearance_status=open`; `claims_p0_03_fixed=false` | **No — live clearance required** | Slice4 alone does **not** close P0-03 |
| 105/75/180 supervision/teardown evidence | v4 `hard_105_75_180_split_enforced_by_supervisor=false` | **OPEN** — timeline used work=105 but cleanup cap +15s, not +75s; finalize ignored `p0_03_reserve_end` | **Yes (this slice)** | Must prove supervisor enforces 105 work + 75 cleanup = 180 wall with final-evidence reserve |
| `cleanup_reserve_seconds_status` | v4 `pending_p0_02_adversarial_review` | Slice2 accepted cleanup evidence but **immutable v4 string unchanged** | New contract only after prove | Do not edit v4 |
| `final_evidence_reserve_seconds_status` | v4 `target_pending_p0_03` | OPEN until reserve enforced + live | Enforce non-live; status flip only on new contract | 2s reserve before hard wall |
| D9C-IMPL-P1-06 | Live Darwin drv-token association | **open_blocks_launch** | **No** | Remains launch blocker until authorized live probe succeeds |
| New immutable execution clearance | Required before live | Absent | Draft dir/contract only after supervision blockers proven; default live/execution **false** | |

## Immutable 003500Z P1 carry-forward (launch/clearance context)

| ID | Title | Non-live note |
|---|---|---|
| P1-01 | verify_execution_review ignores binding commit | Preflight/binding; not this slice's 105/75/180 scope |
| P1-02 | PATH tools unpinned; HOME/NIX_PATH kept | Env sanitize; not closed by Slice1–4 |
| P1-03 | Incomplete cross-poll identity coverage | Attribution; teardown uses session identity on owned client |
| P1-04 | Resource telemetry incomplete | Preflight-only |
| P1-05 | Heavy-job exclusion non-atomic | Preflight |
| P1-06 | Output-absence proof race | Preflight |
| P1-07 | Daemon sandbox not re-attested live | Needs live |
| P1-08 | Artifacts not preserved on all exception paths | Probe paths |
| P1-09 | Dirty tree at review time | Operational |

## Required 105 / 75 / 180 evidence (this slice)

Falsifiable obligations:

1. `normal_work_deadline_seconds=105` → supervisor stops normal work at `work_end` (`work-deadline`).
2. `cleanup_reserve_seconds=75` → `client_cleanup_cap = t0 + 105 + 75 = t0 + 180` (equals `hard_end` when split holds).
3. `wall_seconds=180` → `hard_end = t0 + 180`.
4. `final_evidence_reserve_seconds=2` → cleanup `operation_deadline` capped by `p0_03_reserve_end = hard_end - 2`.
5. v4 remains immutable with `hard_105_75_180_split_enforced_by_supervisor=false` until a **new** append-only contract records enforcement after proof.
6. Slice1 byte digest unchanged; Slice3/4 prove semantics not weakened.

Directory label `120000Z` is opaque, not a UTC timestamp.
