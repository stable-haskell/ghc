<!-- SPDX-License-Identifier: Apache-2.0 -->
# Three-Tier + Escalation Multi-Agent Orchestration Playbook

> **Reusable Operating Model:** This playbook documents a project-agnostic,
> production-proven architecture for scaling parallel AI engineering to
> **8–12+ concurrent local worker lanes** plus **remote build/test hosts** while
> keeping frontier coordinator token burn low and maintaining high code quality
> and zero merge conflicts. Copy this document (and its diagram) into any
> repository to bootstrap the same setup.

![Three-Tier + Escalation Multi-Agent Orchestration Architecture](assets/multi-agent-orchestration-architecture.svg)

---

## 1. Core Idea: Separate Strategy, Dispatch, Execution, and Escalation

Running a single frontier model to both plan and write every line of code
bottlenecks on serial turns and burns frontier tokens on mechanical work.
Conversely, spawning dozens of uncoordinated workers causes merge collisions,
duplicate edits, and coordinator wakeup thrash.

The **Three-Tier + Escalation** model solves both by assigning each layer a
strict scope, model class, and wakeup cadence:

| Layer | Role | Model Class | Wakeup Cadence | Core Responsibilities |
|---|---|---|---|---|
| **Tier 1** | **Strategic Supervisor** | Frontier / High-Reasoning (`medium` effort) | Event-driven + **2-hour daemon cron** (`1` batched shell check per cycle) | Architecture invariants, critical-path DAG prioritization (`P0`/`P1`/`P2`), quality & UX audits, remote fleet balancing, transcript archival, and dynamic concurrency enforcement |
| **Tier 2** | **Execution Dispatcher** | Fast Frontier Coordinator (`high` effort) | **1 single rolling queue runner** (or detached `Popen` launcher) + **1 bounded 20–60m wakeup timer** | Disjoint git worktree allocation, batch cherry-picks/integration onto `master`, single shared heavy build lock, focused verification, and calibration recording |
| **Tier 3** | **Parallel Worker Fleet** | High-Throughput Coding Workers (`muse-spark-1.3`, **8–12+ local lanes**) + Remote `-jN` Hosts | Continuous parallel execution (`0` coordinator tokens while running) | End-to-end feature slices, mandatory `+` / `-` / regression test triads, isolated commits on feature branches, and heavy remote test/benchmark campaigns |
| **Escalation** | **Senior Adversarial Reviewer** | Independent Cross-Model Auditor (`codex exec -m gpt-6-astra -s read-only`) | **On-demand only** (never in the routine loop) | Consequential architecture forks, concurrency/memory-model/ABI soundness audits, and root-cause triage after `2+` failed attempts |

---

## 2. The Four Non-Negotiable Rules

### Rule 1 — Single-Runner / Detached-Popen Dispatch (Never Per-Slot Background Tasks)
**Why:** Every background shell task tracked by a coordinator agent wakes the
coordinator when it exits, replaying the coordinator's entire context window.
Launching `N` separate `run_slot1.sh` … `run_slotN.sh` background tasks burns
`N×` coordinator tokens per hour for zero extra output.

**Rule:** Always launch all `8–12` parallel workers either:
1. Inside **one single consolidated queue-runner script**, OR
2. As **detached OS sessions** (`subprocess.Popen(..., start_new_session=True)`)
   from one short-lived launcher command, paired with **one single bounded
   wakeup timer** (`20–60 min`) to harvest and refill all completed lanes in
   **one batched turn**.

*(Separate prompt `.md` files per lane are good; separate coordinator-tracked
background shell tasks per lane are strictly forbidden.)*

### Rule 2 — Dynamic Saturation (No Artificial 4-Slot Caps)
Each headless worker process (`muse exec`) typically uses only **`~70–185 MB`
RSS** and **`0–4%` CPU** while waiting on remote inference; host load only
spikes during short local compile/test bursts.

Schedule by **burst resource class** rather than an arbitrary worker cap:

| Class | Workload Profile | CPU Burst | Peak RAM | Typical Wall Time | Local Concurrency (10c / 32 GB Host) |
|---|---|---|---|---|---|
| **`L` (Light)** | Scripts, dashboards, docs/config, dead-code/flag retirement, single-file checks | `0.5–1 core` | `0.2–0.5 GB` | `8–15 min` | **6–10 parallel** |
| **`M` (Medium)** | Multi-module library/compiler/CLI slices, focused unit/triad tests | `1–2 cores` | `0.5–1.5 GB` | `15–30 min` | **4–6 parallel** |
| **`H` (Heavy)** | Full build-system rebuilds, large archive compiles, multi-way perf A/B | `4–6 cores` | `2–4 GB` | `15–45 min` | **1 local** (shared build lock) or offload to remote host |
| **`X` (Campaign)** | Full ecosystem/testsuite sweeps (`-j8`), large package matrices | `8+ cores` | `2–6 GB` | `45–240 min` | **Remote build hosts** (`BatchMode=yes` SSH) |

- **Default local floor:** **`8` concurrent disjoint lanes**, scaling up to
  **`10–12`** Class `L`/`M` lanes whenever free RAM `>= 6 GB`, load `< 8`, and
  independent slices exist.
- **Auto-replenishment:** Both Tier 2 and the 2-hour Tier 1 audit check
  `live_worker_count` against available disjoint slices and host headroom, and
  immediately fill idle slots.

### Rule 3 — Disjoint Worktrees, Single Integration Owner, Retained-Author Fixes
- Every concurrent worker runs in its own isolated `git worktree` (`.worktrees/<slot>`)
  on its own branch (`feat/<lane>-<slug>`) with **disjoint file ownership**
  explicitly stated at the top of its prompt.
- Workers **never** merge themselves into `master`, **never** edit another
  worker's branch, and **never** `git push`.
- Only the integration owner (Tier 2 or Tier 1) cherry-picks verified commits
  onto `master`, producing near-100% zero-conflict merges.
- Check `git -C <wt> status -s` before reusing a worktree; never clobber
  unharvested partial work. If a worker hits its wall timeout after staging
  solid work, launch a short continuation in the same worktree (retained-author
  style) instead of discarding its progress.

### Rule 4 — Mandatory `+` / `-` / Regression Test Triad & Bounded Safety
- Every worker slice ships with a **3-part test triad**:
  1. **Positive (`+`):** valid boundary & real-corpus behavior end-to-end.
  2. **Negative (`-`):** malformed, out-of-range, or adversarial inputs fail
     closed deterministically (zero crashes/hangs).
  3. **Regression:** exact reproducer for the original defect or invariant.
- Every worker invocation is wrapped in an explicit wall `timeout`
  (`timeout -k 30 2400 ...`), pre-exports direct toolchain `PATH` entries (no
  shared `nix develop` / package-manager lock contention), and preserves
  session logs (never pass `--no-session-log`).

---

## 3. Escalation Protocol

1. **Routine failure (1st attempt):** Retained Tier 3 worker diagnoses and fixes
   in its own worktree (`0` supervisor overhead).
2. **Repeated blocker (`2+` attempts) or merge/path collision:** Escalates
   `Tier 3 (Worker)` $\rightarrow$ `Tier 2 (Dispatcher)` $\rightarrow$
   `Tier 1 (Supervisor)` for root-cause triage and interface/ownership split.
3. **Consequential architecture, concurrency/JMM, ABI, or security dispute:**
   Tier 1 invokes **Senior Adversarial Review** (`codex exec -m gpt-6-astra -s read-only ...`).
   `CRITICAL` and `MAJOR` findings return to the retained Tier 3 author before
   integration onto `master`.

---

## 4. Reusable Bootstrap Kit (Start This Setup in Any Repo)

### Step 1: Session Layout (`tmux`)
Create two persistent coordinator panes in a `tmux` session:
- **Pane A (`Tier 1 · Strategic Supervisor`):** Runs `medium`-effort frontier
  model. Owns roadmap DAG, invariants, dashboards, remote hosts, and a
  **2-hour daemon cron** (`35 */2 * * *`).
- **Pane B (`Tier 2 · Execution Dispatcher`):** Runs `high`-effort fast
  coordinator. Owns worktree pool, single-runner batch dispatch, cherry-pick
  integration, and calibration recording.

### Step 2: Prepare Isolated Worktrees
```bash
mkdir -p .worktrees
for i in $(seq 1 8); do
  git worktree add -B "slot-$i" ".worktrees/wt-slot-$i" master
done
```

### Step 3: Reusable Detached Multi-Lane Launcher (Zero Wakeup Thrash)
Run this **once** to fan out `8–10` independent workers without creating `8–10`
separate background tasks in the coordinator, then arm **one** `schedule` timer
(`1200–2400s`) to harvest all finished branches in a single turn:

```python
import os, subprocess

REPO = "/path/to/repo"
PROMPT_DIR = "/path/to/prompts"
LOG_DIR = "/tmp/worker-pool-logs"
os.makedirs(LOG_DIR, exist_ok=True)

# Pre-export direct toolchain bins here to avoid nix/env lock contention
env = os.environ.copy()

lanes = [
    # (lane_name, worktree_dir, branch_name, prompt_filename, timeout_sec)
    ("lane01", "wt-slot-1", "feat/lane01-slice-a", "lane01_slice_a.md", 2400),
    ("lane02", "wt-slot-2", "feat/lane02-slice-b", "lane02_slice_b.md", 2400),
    # ... up to 8-12 disjoint lanes
]

for name, wt, branch, pfile, tsec in lanes:
    wt_path = os.path.join(REPO, ".worktrees", wt)
    # Safety: refuse to clobber dirty worktrees
    dirty = subprocess.check_output(["git", "-C", wt_path, "status", "-s"]).strip()
    if dirty:
        print(f"SKIP {name}: {wt} is dirty")
        continue
    subprocess.run(["git", "-C", wt_path, "checkout", "-B", branch, "master"], check=True)
    lf = open(os.path.join(LOG_DIR, f"{name}.log"), "wb")
    cmd = [
        "timeout", "-k", "30", str(tsec),
        "muse", "exec", "--yolo", "--parallel-tool-calls",
        "--model", "muse-spark-1.3", "--contributor-mode", "on",
        "--reasoning-effort", "high",
        "--prompt-file", os.path.join(PROMPT_DIR, pfile),
    ]
    proc = subprocess.Popen(
        cmd, cwd=wt_path, env=env,
        stdout=lf, stderr=subprocess.STDOUT,
        start_new_session=True,
    )
    print(f"LAUNCHED {name} pid={proc.pid} wt={wt} branch={branch}")
```

### Step 4: Worker Prompt Template (Copy-Pasteable)
```markdown
# Lane <ID>: <Slice Title>

## Scope & Ownership
You own ONLY <explicit file/directory list> in this isolated worktree (`<wt>`, branch `<branch>`).
Do NOT touch <disjoint paths owned by sibling lanes>.

## Objective
<1-3 sentence concrete user-visible or technical outcome.>

## Requirements
1. <Implementation requirement 1>
2. <Implementation requirement 2>
3. Add a full `+` / `-` / regression test triad in `<test_path>`:
   - Positive (`+`): valid boundary & real-corpus cases.
   - Negative (`-`): malformed/adversarial inputs fail closed deterministically.
   - Regression: exact reproducer for the targeted defect/invariant.
4. Run the focused test suite and verify 100% green.
5. Commit cleanly on your branch with the configured human author and zero model attribution.
   Do NOT merge into `master` or push.
```

### Step 5: Tier 1 Kickoff Prompt (2-Hour Cron)
- Run **one** compact batched shell check every 2 hours:
  1. Archive scrubbed agent transcripts out-of-repo (zero blobs in Git).
  2. Refresh project & estimation dashboards and verify `--check`.
  3. Audit `live_worker_count` vs available disjoint slices and host headroom;
     if `< 8` (and disjoint work + RAM/CPU exist), launch replacement lanes or
     replenish Tier 2 immediately.
  4. Audit remote `-jN` build/test hosts and ingest completed artifacts.
  5. Verify project invariants and post a concise status summary.

---

## 5. Self-Calibrating Estimates & Priority DAG

- Assign every track a DAG-derived priority (`P0` fan-out $\ge 2$, `P1` fan-out $= 1$, `P2` leaf) and every slice a `(resource_class, est_min)`.
- On every harvested commit, append `(slice_id, track_id, resource_class, est_min, actual_min, completed_at)` to a calibration ledger (`estimate-calibration.json`).
- Apply **walk-forward per-class median multipliers** (using strictly prior samples `1..t-1`, clamped to `[0.35, 3.0]`, minimum `3` samples per class) so future Gantt schedules automatically converge to real team throughput without lookahead bias.
- See the companion [PROJECT-DASHBOARD-TEMPLATE.md](PROJECT-DASHBOARD-TEMPLATE.md) for the complete, reusable Project Cockpit & Estimation Loss dashboard blueprint and JSON schemas.

---

## 6. Two-Queue Event-Driven Wakeup + Dual Safety-Net Fallback Timers

Pure polling is replaced by coalesced event-driven wakeups
(`scripts/wake_coordinator.py`, zero-dependency Python 3 stdlib) with one
fallback timer per queue as the safety net:

| Queue | Event wake policy | Fallback timer |
|---|---|---|
| A: `builders` (remote Macs `darwin-1`/`3`/`4`/`5`) | Immediate (`min_batch = 1`), 60s cooldown coalesces simultaneous finishes into ONE wake | 30m |
| B: `muse` (local 8–12 pool) | Batched: `pending >= 3` OR oldest pending age `>= 5m`, AND `>= 10m` since last wake | 25m |

- Every detached wrapper calls `emit` on exit via `trap ... EXIT`; the
  coordinator (`%37`) harvests with `drain` and inspects with `status`.
- `tmux` delivery is two separate calls (`send-keys -t <pane> -l <msg>`,
  pause `0.4s`, then `send-keys -t <pane> C-m`, each under `timeout 5`) so
  bracketed paste can never swallow the message. A failed delivery keeps
  the `.done.json` receipt pending for the fallback timer.
- Copy-pasteable exit hook for `runner_slot*.sh` (Queue B):

```bash
trap 'python3 scripts/wake_coordinator.py emit --queue muse \
  --slot "$SLOT" --rc "$?" --job "$JOB" --branch "$BRANCH" || true' EXIT
```

- Copy-pasteable exit hook for remote builder wrappers (Queue A):

```bash
trap 'python3 scripts/wake_coordinator.py emit --queue builders \
  --slot "$HOST" --rc "$?" --job "$JOB" --elapsed-s "$SECONDS" || true' EXIT
```

---

## 7. Anti-Patterns to Avoid

| Anti-Pattern | Failure Mode | Fix |
|---|---|---|
| Per-slot `run_slotN.sh` background tasks in Tier 2 | Wakes frontier coordinator `N×` per hour; multiplies token burn | Use 1 consolidated queue runner or detached `Popen(..., start_new_session=True)` + 1 wakeup timer |
| Artificial 4-slot cap | Leaves 50%+ of host capacity and ready DAG slices idle | Dynamic `8–12` Class `L`/`M` floor scaled by actual RAM/CPU |
| `nohup ... &` inside `timeout 20 bash -c` | Process group reaped when shell exits; workers die silently | Always launch detached via Python `subprocess.Popen(..., start_new_session=True)` |
| Shared `nix develop` per worker | Parallel lanes serialize on Nix flake evaluation locks | Pre-export direct `/nix/store/.../bin` paths in worker `PATH` |
| Overlapping file edits across lanes | Merge conflicts stall integration | Strict disjoint file ownership per prompt + single integration owner |
| Passing `--no-session-log` | Destroys auditability and post-mortem debugging | Always record session logs and archive scrubbed copies out-of-repo |
