<!-- SPDX-License-Identifier: Apache-2.0 -->
# Project Progress Cockpit & Estimation Dashboard Template

> **Reusable Blueprint:** Companion to
> [THREE-TIER-MULTI-AGENT-PLAYBOOK.md](THREE-TIER-MULTI-AGENT-PLAYBOOK.md).
> Copy both documents into any repository to recreate this self-contained,
> zero-dependency engineering cockpit (KPIs, Day-1 commit micro-heatmap,
> Sugiyama dependency DAG, full-history self-calibrating Gantt, live fleet &
> commit feed, Open TODOs, and Walk-Forward Estimation Loss dashboard).

---

## 1. Core Architectural & Quality Contracts

Every dashboard built from this template adheres to six mechanical invariants
enforced by `--check` and a `+` / `-` / regression unit test triad:

1. **Zero External Dependencies:** Single-file static HTML with inline CSS,
   inline SVG, and minimal vanilla JS (no CDNs, no frameworks, no external
   fonts, no emojis).
2. **Deterministic Multi-Format Output:** One generator produces
   `project-dashboard.html`, `PROJECT-DASHBOARD.md`, and
   `project-dashboard.json` (plus `estimation-dashboard.{html,json}`).
   Running `--check` must verify schema integrity, audit rules, XSS escaping,
   JS size budget, and deterministic rendering.
3. **Canonical Truthfulness:** Headline KPIs must read from canonical full
   snapshots only (partial slices or probes must never clobber canonical
   numbers). Dual `Engine %` vs `Prod %` progress bars separate "code exists"
   from "wired, verified, and default-on in production".
4. **Fail-Closed Validation (`--audit-breakdown`):**
   - Duplicate IDs, unknown statuses/priorities/resource classes, out-of-range
     percentages, dangling `depends_on` edges, or cycles fail closed.
   - `DONE` tracks must have `engine_pct == 100`, `prod_pct == 100`, empty
     `missing_to_100[]`, and `priority == "DONE"`.
   - Active tracks `< 100%` must have a non-empty `missing_to_100[]` checklist.
5. **Theme & Accessibility:** Light and dark themes driven by CSS custom
   properties (`:root` / `[data-theme="dark"]`), switched via a right-aligned
   SVG Moon/Sun button sharing a single `localStorage` key across all companion
   dashboards.
6. **Strict Hover & Layout Discipline:** All tooltips use `position: fixed`
   with viewport-clamped `clientX`/`clientY` (never `position: absolute` inside
   a scrolled/relative card). Never reparent SVG nodes on `mousemove`.

---

## 2. Reusable Data Contracts (JSON Schemas)

### 2.1 `project-tracks.json` (Roadmap, DAG & Work Breakdown)
```json
{
  "tracks": [
    {
      "id": "core-runtime",
      "title": "Core Runtime & Storage Engine",
      "short_title": "Core Runtime",
      "status": "DONE",
      "priority": "DONE",
      "engine_pct": 100,
      "prod_pct": 100,
      "depends_on": [],
      "delivered": ["Core engine landed and verified"],
      "missing_to_100": [],
      "evidence": "All integration suites passing",
      "blocker": "None"
    },
    {
      "id": "feature-track-a",
      "title": "Feature Track A",
      "short_title": "Track A",
      "status": "ACTIVE",
      "priority": "P0",
      "engine_pct": 75,
      "prod_pct": 50,
      "depends_on": ["core-runtime"],
      "delivered": ["Slice 1 landed (est 30m / actual 22m, 2026-11-27)"],
      "missing_to_100": [
        {
          "id": "track-a-slice2",
          "title": "Enable Track A by default in production driver",
          "state": "IN_FLIGHT",
          "resource_class": "M",
          "est_min": 30,
          "dep": "none"
        },
        {
          "id": "track-a-slice3",
          "title": "Full corpus qualification gate",
          "state": "DEP_GATED",
          "resource_class": "H",
          "est_min": 45,
          "dep": "track-a-slice2"
        }
      ],
      "evidence": "Unit triads green",
      "blocker": "Awaiting default-on cutover"
    }
  ]
}
```
- **Allowed `status`:** `DONE`, `ACTIVE`, `PROD CUTOVER`, `QUALIFYING`, `ISOLATED`, `UNSTARTED`.
- **Allowed `priority`:** `P0` (fan-out $\ge 2$), `P1` (fan-out $= 1$), `P2` (leaf), `DONE`.
- **Allowed slice `state`:** `READY_PARALLEL`, `IN_FLIGHT`, `DEP_GATED`.
- **Allowed `resource_class`:** `L`, `M`, `H`, `X`.

### 2.2 `estimate-calibration.json` (Self-Calibration Ledger)
```json
{
  "notes": "Actual wall-clock minutes vs planning est_min per completed slice.",
  "records": [
    {
      "slice_id": "track-a-slice1",
      "track_id": "feature-track-a",
      "resource_class": "M",
      "est_min": 30,
      "actual_min": 22,
      "delta_min": -8,
      "ratio": 0.73,
      "completed_at": "2026-11-27T18:56:15Z",
      "status": "completed",
      "notes": ""
    }
  ]
}
```
Record every harvested lane via a tiny CLI (`record_estimate_calibration.py`)
that upserts by `slice_id` and recomputes `delta_min` and `ratio`.

---

## 3. The Six Cockpit Zones

### Zone 1 — Headline KPI Strip
- 5 compact cards: Overall Track Completion, 24h Commit Velocity, Active Local
  + Remote Fleet Utilization, Primary Quality/Testsuite Oracle Score, and
  Calibration Accuracy (`MAE` / median multiplier, linking directly to the
  Estimation Model dashboard).

### Zone 2 — Day-1 Commit Activity Micro-Heatmap + Tufte Pace Sparkline
- **Geometry:** Transposed `days × 24 hours` matrix from Day 1 of the repo,
  using `4×4px` rounded cells (`rx=1`), plus a `Since <YYYY-MM-DD>: <N>` total
  pill.
- **Pace Overlay:** Unshaded fading Tufte sparkline + `2px` end dot placed in
  a dedicated strip cleanly above the heatmap grid (never obscuring cells).
- **Date Axis:** Rotated `-45°` date labels with a penultimate-label collision
  guard (`idx <= ncols - 6`) so the last two dates never overlap.

### Zone 3 — Sugiyama Crossing-Minimized Dependency Graph (`L0..L4`)
- **Columns:** Topological depth mapped to 5 readable tiers:
  - `L0 · FOUNDATIONS`
  - `L1 · CORE ENGINE / COMPILER`
  - `L2 · RUNTIME / VERIFICATION / OPT`
  - `L3 · ECOSYSTEM & FLAGSHIP`
  - `L4 · RELEASE & DISTRIBUTION`
- **Crossing Minimization:** 6 alternating forward/backward barycenter sweeps +
  4 adjacent-transpose passes + distributed edge anchor ports on each node.
- **Dual View Switcher:** Toggle between **Track DAG** and **Slice DAG**
  (`READY_PARALLEL` / `IN_FLIGHT` / `DEP_GATED`), highlighting active worktrees
  with a live `WORKING NOW` badge.

### Zone 4 — Full-History Self-Calibrating Interactive Gantt
- **Everything With Data:**
  - Left of **Now**: ALL completed records from `estimate-calibration.json`
    (including `DONE` tracks), placed at `[completed_at - actual_min, completed_at]`
    for ISO timestamps or deterministically packed on date-only records.
  - Right of **Now**: ALL `IN_FLIGHT`, `READY_PARALLEL`, and `DEP_GATED`
    slices (including `UNSTARTED` / `L4` roadmap tracks).
- **Zero-Inversion Priority Scheduler:**
  - `IN_FLIGHT` slices anchor at `t = 0` (`Now`).
  - Ready queue ordered strictly by `(priority, dep_depth, est_min)`.
  - `L`/`M` slices pack concurrently across local lanes; `H` slices serialize
    on 1 shared build lock; `X` slices schedule on remote fleet lanes.
  - No artificial track-level barrier blocking `READY_PARALLEL` slices.
- **Zero-Overlap Sub-Row Packing & Clean Geometry:**
  - Greedy interval packing assigns sub-rows per track (`20px` bars, `26px`
    sub-rows) so no two bars ever overlap (past or future).
  - 5-segment forward-entry S-bend dependency arrows (handles `pred.end == succ.start`
    cleanly without backward arrowheads).
  - Animated `[////]` stripes + live `2.5px` bottom progress strip on `IN_FLIGHT`
    bars; live 15s updating soft-red **"Now"** line; `:00` full-hour ticks.
  - Full-scale horizontal scroll (`overflow-x: auto`) that auto-scrolls on
    `DOMContentLoaded` so **"Now"** sits ~25% from the left viewport edge.
  - Hovering any bar expands truncated titles and highlights `Depends on` /
    `Unblocks` chains via CSS classes (zero DOM reparenting).

### Zone 5 — Track Cards, Live Fleet & Recent `master` Landings
- **Track Cards:** Filterable (`All` / `Active` / `Done` / `Unstarted`), dual
  `Engine %` vs `Prod %` bars, priority + resource badges, and expandable
  `missing_to_100[]` checklists.
- **Live Fleet Panel:** Active local worktrees (`RUNNING` / `IDLE`) and remote
  hosts (`active` with progress % / `idle` / `offline`).
- **Recent Landings Feed:** Last 36 `master` commits in a CSS Grid with
  `minmax(0, ...)` and `min-width: 0; overflow: hidden` so long subjects clip
  cleanly on one line, with full commit body in a `position:fixed` hover card.

### Zone 6 — Open & Distant TODOs + Estimation Model Dashboard
- **Open & Distant TODOs:** Live-parses unchecked `- [ ]` bullets from
  `TODO.md`, renders XSS-safe inline Markdown (`` `code` ``, `**bold**`,
  `*italic*`, `[text](url)`), and classifies each item truthfully (`IN PROGRESS`,
  `BLOCKED`, `ISOLATED`, `UNSTARTED`).
- **Companion Estimation Model & Loss-Over-Time Dashboard (`estimation-dashboard.html`):**
  - **Walk-Forward Zero-Lookahead Evaluation:** At sample $t$, predicts
    `actual_t` using only prior samples `1..t-1` in the same `resource_class`
    (median ratio clamped to `[0.35, 3.0]` once `n >= 3`, else `1.0`).
  - **Loss Over Time SVG:** Compares **Raw Estimate** (dashed) vs **Walk-Forward
    Calibrated** (solid) with client-side switcher for `Cumulative MAE`,
    `Rolling-8 MAE`, `Symmetric Log-Ratio Loss |ln(actual/pred)|`, and
    `Cumulative RMSE`.
  - **Parity Scatter SVG:** `(pred, actual)` with `y = x` identity line and
    `±25%` calibration band, colored by resource class.
  - **Per-Class Summary & Full Chronological Ledger.**

---

## 4. Hard-Won Frontend Pitfalls (Do Not Repeat)

| Pitfall | Root Cause | Proven Fix |
|---|---|---|
| Tooltip offset far to bottom-right | `position: absolute` inside `position: relative` card while JS passed viewport `clientX`/`clientY` | Always use `position: fixed; z-index: 40` and clamp to `window.innerWidth`/`innerHeight` |
| Sticky hover highlight on Gantt bars | `svg.appendChild(bar)` on `mousemove` detached `<clipPath>` sibling and broke `mouseleave` | Never reparent SVG nodes on hover; cache references at init and reset on `svg.mouseleave` |
| Backward dependency arrowheads | Naive horizontal connector when `pred.end == succ.start` | Use a 5-segment forward-entry S-bend path |
| Overlapping Gantt bars | Placing multiple parallel slices of one track on one fixed `y` row | Greedy interval sub-row packer (`_gantt_pack_layout`) covering both past and future bars |
| Unreadable shrunk Gantt | `viewBox` scaled down to fit container width | Render SVG at explicit `width="{svg_w}" height="{svg_h}"` inside `overflow-x: auto` and auto-scroll to Now |
| Commit feed expanding card width | CSS Grid tracks defaulting to `minmax(auto, ...)` | Use `minmax(0, ...)` and `.split > .card { min-width: 0; overflow: hidden; }` |
| Overlapping final date ticks | Rendering both last regular tick and final day tick when `< 6` columns apart | Skip penultimate tick whenever `idx > ncols - 6` |

---

## 5. Single Refresh Driver & Cross-Dashboard Gate (Lane 59)

Derivative architecture: the 6 cockpit pages are never edited by hand. One
driver, `python3 scripts/refresh_all_dashboards.py` (`--probe-remotes`,
`--check-only`, `--strict-freshness`), renders in dependency order
(`estimation` → `flagship` → `stackage` → `perf` → `testsuite-pixel` →
`remediation-backlog` → `project`), then runs the fail-closed
`scripts/check_all_dashboards.py` gate (valid JSON, zero render bugs, `node
--check` JS, pixel-locked 6-tab nav, 100/100⇔DONE math, one catalog
denominator, canonical variant order with empty PENDING samples) and prints a
6-line summary table. The project renderer auto-promotes `UNSTARTED` TODO
items with live commit/worktree/`IN_FLIGHT` evidence
(`reproducible -jN` → `03d0eb5ec`) and records SHA-256 ground-truth
fingerprints in `project-dashboard.json` (`ground_truth_audit`).
