# Canonical 5-Level Work Taxonomy

`docs/reports/project-tracks.json` is the canonical machine source of
truth. `TODO.md` carries the synced human-readable mirror between
`<!-- BEGIN:TRACKS-SYNC -->` and `<!-- END:TRACKS-SYNC -->`
(see `scripts/sync_todo_tracks.py`). This document fixes the vocabulary
every dashboard, queue, and review uses.

## The five levels

1. **Milestone** — a shippable outcome with acceptance evidence
   (e.g. `alpha.1`, `post-alpha.1`). Milestones group Tracks; they are
   never scheduled directly.
2. **Track** — a coherent workstream with an owner, a `priority`
   (`P0`/`P1`/`P2`), a `status`
   (`ACTIVE`/`PROD CUTOVER`/`QUALIFYING`/`DONE`/`ISOLATED`/`UNSTARTED`),
   and `engine_pct`/`prod_pct` completion. Tracks carry dependency
   edges (`depends_on`) for the DAG view. A Track is DONE only at
   `100/100` with live end-to-end receipts.
3. **Slice** — the single schedulable unit of remaining work, listed in
   a Track's `missing_to_100[]` with `id`, `state`
   (`IN_FLIGHT`/`READY_PARALLEL`/`DEP_GATED`), `resource_class`
   (`L`/`M`/`H`/`X`), `est_min`, `dep`, and `title`.
4. **Lane/Job** — one execution of a Slice on one host/worktree
   (worktree checkout, remote-queue job, CI run). Many Lanes may serve
   one Slice; a Slice closes only when its acceptance checks pass.
5. **Signal** — one observed fact emitted by a Lane/Job: benchmark
   cells, testsuite outcomes, lint gates, calibration samples,
   heartbeats. Signals feed the cockpit panels; they never edit the
   taxonomy (see `INV-TEST-001`).

## Golden Rule of the Gantt chart

**Only Slices are scheduled on the Gantt, and only completed Slices
are calibrated in `docs/reports/estimate-calibration.json`.**

- The Gantt (`render_gantt_section`) draws one bar per Slice from
  `missing_to_100[]` (plus completed bars from git-log evidence) —
  never per Track, Lane, or Signal.
- Duration estimates (`est_min`, `resource_class`) are predictions.
  `estimate-calibration.json` records what completed Slices actually
  cost; the self-calibrating Gantt learns durations from those
  records only. Raw Signal timings never rewrite a Slice estimate in
  place — they become calibration rows after the Slice lands.
- DAG dependencies between Tracks stay in `project-tracks.json` and
  are rendered by the dashboard; `TODO.md` carries no dependency
  parsing (the sync block is a flat table, never a graph).

## Cockpit wiring

```mermaid
flowchart TD
    TRACKS["project-tracks.json<br/>Milestone -&gt; Track -&gt; Slice"]
    TODO["TODO.md<br/>TRACKS-SYNC mirror"]
    SYNC["sync_todo_tracks.py<br/>--sync / --check"]

    TRACKS --> SYNC --> TODO

    TRACKS --> DASH["render_project_dashboard.py"]
    CALIB["estimate-calibration.json<br/>completed-Slice actuals"] --> DASH
    SIG["Signals: perf-history,<br/>pixel JSON, commits,<br/>worktrees, remotes"] --> DASH

    DASH --> KPI["KPI strip<br/>render_kpi_strip"]
    DASH --> QUEUE["Queue panel<br/>render_queue_panel"]
    DASH --> LIVE["Live + worktrees<br/>render_worktrees / render_feed"]
    DASH --> DEP["Dependency DAG<br/>render_dep_graph_section"]
    DASH --> GANTT["Gantt: one bar per Slice<br/>render_gantt_section"]
    DASH --> TRACKT["Tracks table<br/>render_tracks"]
    DASH --> OPEN["Open TODOs<br/>render_open_todos"]

    GANTT --> CALIB
    TODO --> OPEN
```

- `KPI`, `Queue`, `Live`, `DAG`, `Gantt`, `Tracks`, and `Open TODOs`
  are read-only projections: they observe Levels 1–5 but only
  `sync_todo_tracks.py --sync` (Level 2/3 mirror) and landing Lanes
  (Level 4 → new Signals → new calibration rows → Track pct updates)
  change what the next render shows.
- `render_project_dashboard.py --check` stays a pure read-only probe;
  `--check-todo-sync` additionally verifies the `TODO.md` mirror is
  fresh without slowing the default check.
