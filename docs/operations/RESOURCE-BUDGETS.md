# Default resource budgets

Goal 0000 measures the actual host and may lower these budgets. Increasing a hard cap requires a committed goal revision before the run, not after a breach.

## Agent concurrency

| Resource | Default | Hard cap |
|---|---:|---:|
| Write-capable subagents | 1 normal | 2 |
| Read-only reviewer/researcher | 1 | 1 concurrent with writers |
| Recursive descendants | 0 | 0 unless explicit goal amendment |
| Active delegated worktrees | 2 | 3 |
| Heavy build/test jobs | 1 | 1 |
| Infrastructure retry per slice | 1 | 1 |

## Per subagent invocation

| Resource | Soft incident | Hard stop |
|---|---:|---:|
| No observable output/progress | 10 minutes | 20 minutes |
| Wall-clock runtime | 2 hours | 4 hours |
| Process descendants | 12 | 24 |
| Log output | 500 MiB | 2 GiB |
| Worktree growth excluding declared build cache | 10 GiB | 25 GiB |
| Model tokens, when measurable | 200k | 400k |

A long legitimate build can emit structured heartbeat/resource records without verbose logs. A silent agent is not assumed healthy.

## Host memory

Use percentages because host sizes vary:

- soft incident at 70% physical memory used by the complete project process tree;
- stop new work at 80%;
- hard terminate/diagnose at 88% or sustained swap thrashing;
- one GHC/Hadrian/JVM stress build at a time by default;
- generated JVM tests receive lower per-process limits than the coordinator/build.

Record peak RSS for heavy goals.

## CPU

- Goal 0000 selects a conservative default job count, normally no more than half logical cores and initially capped at 4.
- Generated/fuzz programs receive bounded CPU time and cannot fork unbounded workers.
- Stress tests use explicit duration/iteration caps and seeds.
- Do not run full testsuite, fuzzing, JMM stress, and native matrix concurrently.

## Disk

Suggested thresholds, lowered when the volume cannot support them:

| Category | Soft | Hard |
|---|---:|---:|
| Single worktree + local build | 20 GiB | 40 GiB |
| All active worktrees | 60 GiB | 100 GiB |
| Goal evidence/logs | 5 GiB | 15 GiB |
| Reproduction bundle | 1 GiB | 3 GiB |

Track the Nix store separately. Do not automatically garbage-collect source/build inputs needed by an active reproducibility record.

## Network

- Network is disabled for normal tests and generated programs.
- Fetch/update jobs have explicit URL/source manifests, byte limits, and hashes.
- No agent may browse opportunistically during an implementation slice unless assigned a read-only research task.
- Record native package downloads and mirrors.

## Artifact retention

Always retain:

- accepted source/goal/ADR changes;
- failing regression reproducers;
- source/toolchain manifests and hashes;
- qualification summaries;
- critical incident evidence;
- final subagent task/report metadata.

Compress or delete after recording:

- duplicate build trees;
- rejected worktrees after diff/report retention;
- raw verbose logs without unique evidence;
- generated corpora reproducible from committed seed/generator.

Never delete evidence merely to make a resource gate pass.

## JVM class-emission envelope (Goal 0024, operator D6)

- Class sharding: at most 1818 blocks per `<init>` shard (`SHARD_BLOCKS`, CS1-2 option b) and at most 250 blocks per `run` shard (`RUN_SHARD_BLOCKS`, OPT-01: worst case (250*10)+64 = 2564 B per `runRange$k`, under `HugeMethodLimit` 8000 B; past `RUN_SINGLE_LEVEL_SHARDS_MAX` (24) shards `run` dispatches two-level via `runMid$g` group helpers (`RUN_MID_FANOUT` 16), so `run` itself stays under the 512 B dispatcher cap); per-block `<init>` worst case 33 B (9x `ldc_w` after ADR 0018); Stage-2 (ADR 0012 §1 shard classes) trigger at pool 60000 entries or 60000 methods. Increasing a limit requires a committed goal revision before the run, not after a breach. History: WO-NOFIB-O2-C2-BAILOUT cut the `run` shard to 24 (304 B, under C2 `FreqInlineSize` 325 B); the P0 W39->W40 perf-regression remediation restored 250 after the audit measured a universal warm+cold regression at 24 (10x more shard boundaries per transition, 10x more methods to load/verify/JIT).
