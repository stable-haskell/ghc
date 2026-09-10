<!-- SPDX-License-Identifier: Apache-2.0 -->
# The seven stranded findings still reproduce at HEAD

> **M4, review round 1.** `reproduce.log` beside this file is **overwritten on
> every run** and now shows all seven `DOES NOT REPRO`, while the line numbers
> quoted below (`:257`, `:150`) are pre-repair. The gate-step-2 evidence this
> file describes is retained separately as
> `reproduce-BEFORE-REPAIRS.log`, taken from `9a707294`, which is the state this
> report actually documents. The live log is the current state, not this one.

Goal 0021's reconciliation gate step 2 requires each finding to be verified as
still reproducing before repair begins, and any that no longer does to be
**recorded with its evidence rather than dropped**. This discharges that step in
advance of activation. It repairs nothing and changes no shipping code.

    R02  REPRODUCES    NIX_CONFIG, NIX_TOKEN, LC_TOKEN all survive sanitize_env
    R03  REPRODUCES    report['status'] written at :257; NOTHING branches on the
                       report's own status anywhere in the file
    R08  REPRODUCES    network_policy occurrences = 0; network_compliant = True
                       hardcoded at :150
    R01  REPRODUCES    leader exited 0, group members still alive,
                       process_group_alive(leader) = False   [LIVE probe]
    R04  REPRODUCES    readline :87 -> exit-break :93 -> cap-check :95
    R05  STATIC ONLY   weak pass :84 precedes the discovery loop :104
    R15  STATIC ONLY   returns classified by declared descriptor

Five reproduce. R01 and R02 by execution; R03, R04 and R08 by AST or source
predicate. **R05 and R15 are static only** — both need a JVM build to execute,
which is a second heavy job, and neither was run. That distinction is kept in
the output itself, not just in this prose.

## Three defects in this probe, found and fixed before it was trusted

Every one is this repository's dominant class — **a proxy standing in for the
property it names** — and they are recorded because the probe is the instrument
the repairs will be judged against.

1. **`ROOT` was `parents[3]`**, which lands on `oracle/`, not the repository
   root. Every probe raised and the run reported six `PROBE ERROR` lines. It
   failed loudly rather than silently passing, which is why this was cheap to
   find; the root is now asserted against `AGENTS.md` rather than counted.
2. **R03's guard predicate, wrong twice in opposite directions.** First "is the
   node inside any `If`/`Try` in the file" — true of nearly every statement, so
   R03 was reported as **DOES NOT REPRODUCE**. Then "is any `If`/`Try` between
   the node and its function" — which called a broad wrapping `try:` a guard,
   and reported **DOES NOT REPRODUCE** again. Both were proxies. The property
   R03 actually names is *does anything branch on the report's own status
   before it is overwritten*, and the answer is **no, nowhere in the file**.
3. **R05 cited the wrong line.** `DeadlockPass.java` has **three**
   `world.waits()` loops — 88, 104 and 113 — and taking the first match named
   88 where the catalogue means 104. All three are now enumerated in the output
   and the intended one named.

A probe that had only ever printed REPRODUCES would have hidden all three.

## Bounding

The R01 probe forks a leader that outlives itself by a sleeper. The sleeper
carries its own 5-second lifetime **and** the process group is SIGKILLed in a
`finally`, so the probe cannot leave a stray even if it raises. Verified: no
matching process survives the run.

## Reproducing

    python3 oracle/0021/evidence/2026-09-10-reproduction/reproduce.py

Synthetic values only. No real credential is read or printed.
