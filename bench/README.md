<!-- SPDX-License-Identifier: Apache-2.0 -->
# `bench/` — W0.10 measurement baseline

Measurement only. No optimisation, no production RTS hot-path changes, no
thresholds that could be weakened after a slow run.

## What is measured

| Kind | Mechanism | Output |
|---|---|---|
| `startup` | Repeated cold-ish `java -cp … BenchProbe startup` | every `wall_ns` plus deterministic probe stdout |
| `metaspace` | One `BenchProbe metaspace` MXBean dump | non-heap pool used/committed/max bytes |
| `phase` | Optional per-phase timers | `start_ns` / `end_ns` / `wall_ns` per named phase |

Raw samples follow `schema/raw-sample.schema.json` and are appended as JSONL.

## Default-off phase flag

```text
GHCJVM_BENCH_PHASES=1
```

Unset or any other value leaves `bench.phase_timers.PhaseTimer` as a no-op: no
samples, no I/O. The gate (`scripts/bench_gate.py`) proves the default-off path
does not change wrapped behaviour.

Do not set this flag in production drivers (`scripts/ghc_jvm.py`, RTS launcher).

## How to run

From a Nix-provisioned shell (`nix develop`), with sample output **outside** the
worktree:

```bash
OUT="${TMPDIR:-/tmp}/ghc-jvm-bench-$$"
python3 scripts/bench_run.py --out "$OUT" startup
python3 scripts/bench_run.py --out "$OUT" metaspace
GHCJVM_BENCH_PHASES=1 python3 scripts/bench_run.py --out "$OUT" phases
```

`--out` under the repository is refused. Inspect `$OUT/*.jsonl`.

Module gate (no Makefile target; avoids colliding with W0.3 build-layout work):

```bash
python3 scripts/bench_gate.py
```

## Layout

| Path | Role |
|---|---|
| `phase_timers.py` | default-off instrumentation hook |
| `samples.py` | sample construction + structural schema check |
| `harness.py` | startup / metaspace / phase measurements |
| `probe/BenchProbe.java` | tiny JVM probe (not RTS) |
| `schema/raw-sample.schema.json` | raw sample contract |
| `../scripts/bench_run.py` | CLI runner |
| `../scripts/bench_gate.py` | flag-off + schema + smoke gate |
| `../tests/bench/` | unit tests for the gate |

## Non-goals (this baseline)

- No JIT / allocation / scheduler optimisation.
- No editing of `jvm/rts` production semantics.
- No oracle expected-output or threshold edits.
- No `MANIFEST.json` / `SHA256SUMS` refresh in this WP.
