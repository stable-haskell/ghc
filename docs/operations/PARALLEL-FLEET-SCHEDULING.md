<!-- SPDX-License-Identifier: Apache-2.0 -->
# Parallel Fleet Scheduling, Resource Estimation & Multi-Tier Coordination

This document codifies the operating model for running high-concurrency parallel
agent lanes across local worktrees and remote build hosts while keeping AI
credit consumption minimal and host CPU/RAM well within budget.

## 1. Four-Role Multi-Tier Architecture

| Tier | Role Title | Model / Engine | Cadence & Budget | Ownership |
|---|---|---|---|---|
| **Tier 1** | **Strategic Supervisor** | `Gemini 4 Neon` | Event-driven + 2h cron (`1` batched shell check per cycle) | Architecture invariants, critical-path DAG prioritization (`P0`/`P1`/`P2`), UI/UX & quality audits, remote fleet balancing, transcript archival |
| **Tier 2** | **Execution Dispatcher** | `Gemini 4 Hydrogen` | Rolling queue (`1` visible queue runner + `3600s` wakeup) | Disjoint worktree allocation, batch integration & cherry-picks onto `master`, build-lock serialization, routine test verification |
| **Tier 3** | **Parallel Worker Fleet** | `Muse Spark 1.3` (`8+` local lanes) + Remote `-j8` Hosts | Continuous parallel execution (`0` supervisor credits) | End-to-end feature slices, `INV-QUAL-007` `+`/`-`/regression test triads, isolated commits in disjoint worktrees, `-j8` testsuite/perf campaigns |
| **Escalation** | **Senior Adversarial Reviewer** | `GPT-6 Astra` (`codex exec -m gpt-6-astra -s read-only`) | On-demand only | Architectural forks, JMM/concurrency/ABI soundness audits, and unresolved blockers after `2+` failed attempts |

### Escalation Paths
1. **Routine failure (1st attempt):** Retained `Muse` worker diagnoses and fixes in its own worktree (no supervisor thrash).
2. **Repeated blocker (`2+` attempts) or merge/ownership collision:** Escalates from Tier 3 (`Muse`) $\rightarrow$ Tier 2 (`Hydrogen`) $\rightarrow$ Tier 1 (`Neon`) for root-cause triage and path/interface reconciliation.
3. **Consequential architecture, JMM/memory-ordering, or semantics dispute:** Tier 1 (`Neon`) escalates to **Senior Adversarial Review (`Astra`, read-only)**; `CRITICAL`/`MAJOR` findings return to the retained `Muse` author before integration.

---

## 2. Resource-Class Estimation Model (`L` / `M` / `H` / `X`)

Each `muse exec` process itself consumes only **`~130–185 MB` RSS** and **`0–4%` CPU**
while awaiting remote tokens. Host contention occurs only during short compiler
or test bursts. Therefore, scheduling is governed by **burst resource class**
rather than a flat worker count:

| Class | Typical Workloads | CPU Burst | Peak RAM | Est. Wall Time | Safe Concurrency (10c / 32 GB Host) |
|---|---|---|---|---|---|
| **`L` (Light)** | Python scripts/dashboards, flag-sprawl retirement, island folds, single-file checks | `0.5–1 core` (10–20s) | `0.2–0.5 GB` | `8–15 min` | **6–8 parallel locally** |
| **`M` (Medium)** | Multi-module Haskell (`native-hs/*` NCG, `PureTH`, `ghcd`, `.pkg-cas`, `CAS`), RTS micro-tests, flagship probes | `1–2 cores` (20–40s) | `0.5–1.5 GB` | `15–25 min` | **3–4 parallel locally** |
| **`H` (Heavy)** | Full `./gradlew` compiler/RTS jar builds, `207`-module `boot-archive` compile, multi-way perf A/B | `4–6 cores` | `2–4 GB` | `10–30 min` | **1 local** (shared build lock) or offload to idle `darwin-4` / `darwin-1` |
| **`X` (Campaign)** | Full `10,796`-test upstream pixel matrix (`-j8`), Stackage bulk package builds | `8 cores` | `2–4 GB` | `45–90 min` | **Remote fleet** (`darwin-3`, `darwin-4`, `darwin-1`; keep `darwin-5` capped `< 3 GB` due to co-hosted `cardano-node`) |

### Mandatory Dynamic Saturation Policy (No Artificial 4-Slot Caps)
- **Never cap the rolling pool at 4 slots.** Always run as many concurrent disjoint `muse-spark-1.3` lanes as independent `READY_PARALLEL` slices and host resources permit.
- **Default local floor on 10c / 32 GB Mac:** **`8` active concurrent lanes** (scaling up to **`10–12`** Class `L`/`M` lanes whenever free RAM `>= 6 GB`, host load `< 8`, and disjoint slices exist), plus at most **`1`** Class `H` build-locked job locally (offload extra Class `H`/`X` jobs to idle `darwin-1` / `darwin-3` / `darwin-4`).
- **Auto-replenishment rule:** Both Tier 2 (`%37` Execution Dispatcher) and the 2-hour Tier 1 (`%2` Supervisor) audit MUST check `live_muse_count` against available disjoint slices and host headroom, and immediately launch replacement lanes whenever `live_muse_count < 8` (or `< available_disjoint_slices`, up to host capacity).
- Total baseline memory at 8–10 lanes: `~0.6–1.8 GB`; typical burst envelope: `~4–8 GB` (well inside `32 GB` RAM).

---

## 3. Critical-Path Priority Scheduling (`P0` / `P1` / `P2`)

Every non-`DONE` track in `docs/reports/project-tracks.json` carries a `priority`
derived from downstream DAG fan-out, and every `missing_to_100[]` slice carries
`resource_class` (`L`/`M`/`H`/`X`) and `est_min`:

1. **`P0` (Critical-Path Unblockers — fan-out $\ge 2$ downstream tracks):** Always filled first whenever a worktree slot opens (`cas-declscc`, `pure-th`, `zero-io-pkg-cas`, `ghcd-daemon`).
2. **`P1` (Direct Downstream Accelerators — fan-out $= 1$):** Filled next (`testsuite-pixel`, `mstg-multibackend`).
3. **`P2` (Leaf / Parallelizable Tracks):** Ideal filler for Class `L`/`M` slots when `P0`/`P1` paths are already occupied (`jvm-performance`, `qual-consolidation`, `ccs-profiling`, `flagship-apps`).

---

## 4. Worker Launch & Session Hygiene

1. **Detached Session Launch:** Always spawn background `muse exec` workers in their own session (`subprocess.Popen(..., start_new_session=True)`) with an explicit `timeout 1800`–`2400` wrapper — never `nohup ... &` inside a short-lived `timeout 20 bash -c`, which reaps the process group on exit.
2. **Zero `nix develop` Lock Contention:** Pre-export direct `/nix/store` JDK 25 and GHC 9.14 `bin/` paths in worker `PATH` so parallel lanes never stall on Nix flake locks.
3. **Disjoint Worktrees & Paths:** Every concurrent writer owns a dedicated `.worktrees/<name>` branch and disjoint file paths; only the integration owner cherry-picks onto `master`.
4. **Remote Fleet Hygiene:** Use `scripts/remote_ssh.sh` (`BatchMode=yes`), run full testsuite matrices with `--jobs 8` (`--warm-worker` for JVM targets; `scripts/run_upstream_runtests.py --threads 8` for stock GHC oracle), and record `summary_text` on every ingested run.
5. **Auditability:** Never pass `--no-session-log` to `muse exec`; sync scrubbed transcripts out-of-repo to Google Drive via `scripts/archive_agent_transcripts.py --jobs 6 --no-receipt` on the 2-hour cron.
