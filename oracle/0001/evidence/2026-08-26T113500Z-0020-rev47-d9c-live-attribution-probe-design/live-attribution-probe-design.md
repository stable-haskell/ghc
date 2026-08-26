# Live Darwin attribution probe (P1-06) — revision 2

Normative design for the smallest dedicated supervised diagnostic that validates **live** drv-token daemon association and **complete-tree** process-cap observation on Darwin **without** starting the Rev47 `native-ghc` build.

**Revision 2 (114700Z coordinator correction):** generic cached `runCommand` rejected; stimulus derivation must force one fresh realization with a deliberate bounded observation window; preflight must fail-closed when output already exists; diagnostic caps require `no_output_seconds ≤ wall_seconds`.

## Carried findings

| ID | Source | Status |
|----|--------|--------|
| D9C-IMPL-P1-06 | 193000Z | open, blocks launch |
| D9C-WIRE-COMPLETE-P1-01 | 173000Z | open, fixture-only association |
| D9C-PROBE-P1-03 | 113500Z rev2 | open, blocks execution — stimulus window |

## Purpose (narrow)

Prove on a live host that during an **active owned nix-build client** executing a **forced one-shot realization**:

1. Preflight proved probe **output absent** (no cached short-circuit).
2. Bounded comm normalization accepts store-path `nix-daemon` comm.
3. Exactly **one** drv-token daemon candidate is discovered via per-PID args queries **during the build-phase observation window**.
4. Complete-tree count includes externally parented daemon + ppid-descendant builders when present.
5. Telemetry distinguishes **no builder window** from **token-association failure**.

This probe **does not** close Rev47 reproducibility, D9c `--check` mismatch preservation, or launch-contract telemetry wiring (173000Z P1-02/P1-03 remain separate).

## Stimulus derivation (normative)

Future flake attr `.#d9c-attribution-probe-stimulus`:

| Property | Requirement |
|----------|-------------|
| Kind | Deterministic pinned `runCommand` (non-fixed-output) |
| Build phase | **`sleep 45`** before writing `$out/probe-stimulus.txt` |
| Observation window | ≥ **45s** client+daemon activity; poll interval **0.2s** → ≥225 sample opportunities |
| Rev47 | **explicitly excluded** |
| Cache hazard | Output path **must not exist** at preflight; otherwise **HOLD** |

`drv_token` = 32-char store hash prefix from pinned drv basename (recorded in `probe-contract.json` at implementation pin time).

## Exact supervised client argv

Resolved at implementation pin time; normative shape:

```text
nix build --no-link --max-jobs 1 --cores 4 \
  --offline --option substitute false \
  /nix/store/<probe-drv-hash>-d9c-attribution-probe-stimulus.drv
```

**Forbidden:** Rev47 oracle drv; flake attr shortcut without pinned store path in executed evidence; `--rebuild`; any argv that skips builder when output absent preflight passed.

## Caps (diagnostic-appropriate)

| Cap | Value | Rationale |
|-----|-------|-----------|
| `wall_seconds` | **180** | 45s sleep + nix/daemon overhead + teardown margin; ≪ 14400 oracle |
| `no_output_seconds` | **180** | **Equal to wall** (diagnostic: silence cap must not exceed wall) |
| `max_jobs` | **1** | Serialize observation |
| `cores` | **4** | Goal 0020 standing default |
| `poll_seconds` | **0.2** | Sufficient samples across 45s window |

Constraint: **`no_output_seconds ≤ wall_seconds`** always for this probe.

## Fail-closed preflight (before argv)

1. Resource check per `docs/operations/RESOURCE-BUDGETS.md`.
2. `AUTHORIZED` marker present (else `HOLD_NO_LAUNCH`).
3. Closed closure for probe drv (`nix path-info --recursive`).
4. **`preflight_probe_output_absent`:** resolve drv output path; if output store path **exists** → **`HOLD_OUTPUT_PRESENT`** (do not argv — cached completion would falsify P1-06).
5. If output absence **cannot be guaranteed** (path resolution failure, ambiguous outputs) → **`HOLD_PREFLIGHT_INCONCLUSIVE`**.
6. Offline + `substitute=false` recorded; sandbox snapshot.
7. No concurrent supervised heavy job.

## Telemetry (distinguish failure classes)

Sidecar **`attribution-probe-result.json`** must include:

| Field | Role |
|-------|------|
| `stimulus_window_observed` | true iff ≥1 poll while client alive during build phase |
| `polls_while_client_alive` | count |
| `polls_with_daemon_candidate` | count with drv-token daemon match |
| `polls_with_external_builder_pids` | count with builder pids outside client PGID |
| `builder_window_classification` | `ok` \| `no_builder_window` \| `token_association_failure` |
| `classification_reason` | structured string (e.g. `client_exited_before_first_poll`, `zero_daemon_candidates_while_alive`, `attribution_refused_while_alive`) |
| `first_poll_elapsed_seconds` | float |
| `client_exit_elapsed_seconds` | float |
| `build_phase_seconds_expected` | 45 |

**Classification rules:**

- **`no_builder_window`:** client exited before first poll, or zero polls while alive, or build phase completed before any poll (`client_exit_elapsed_seconds < first_poll_elapsed_seconds`).
- **`token_association_failure`:** ≥1 poll while alive but (`polls_with_daemon_candidate == 0` OR `attribution_worst_state != ok` OR `same_drv_ambiguity` OR `pid_reuse_detected`).
- **`ok`:** stimulus window observed + single daemon candidate + attribution ok at least once.

## Success criteria (P1-06 closure candidate)

All required:

1. Preflight `output_absent_proven: true`.
2. `builder_window_classification == ok`.
3. `stimulus_window_observed == true`.
4. `associated_daemon_pid` non-null.
5. `peak_nproc_complete_tree > peak_nproc_client_pgid` (external daemon/builder chain observed).
6. External PIDs never in `signal_pids`.

## Hard false

implementation / execution / Rev47 build / launch / commit / push / retry / wire20
