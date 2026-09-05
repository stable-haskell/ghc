> **SUPERSEDED — DO NOT CITE THIS DOCUMENT.**
>
> This report was written mid-Goal-0001 and asserts claims the tree has since
> RETRACTED. It is kept for provenance, not as a statement of fact. Several of
> its figures appear on the `not_citable` list in
> `oracle/0001/evidence/2026-09-05T220000Z-0001-continuation-manifest/continuation-manifest.json`,
> which is the authority.
>
> For the joint's actual verdict and bounds, read that manifest and the
> completion record beside it. Where this document and a spike's own
> `results/` or `out/` artifact disagree, THE ARTIFACT IS CORRECT: the reports
> were not regenerated when the spikes were.
>
> Known contradictions in this file are listed under "Superseded claims" below.

<!-- SPDX-License-Identifier: Apache-2.0 -->
# Writer A — reachability spike report (Goal 0001 / E1)

**Joint:** `reachability`
**Verdict:** `UNRESOLVED`
**Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-spike-reachability`
**Branch:** `agent/grok/0001-spike-reachability`
**HEAD (unchanged):** `7f489d84ab5ec606b6534a7b7ad9d70c500e3c4d`
**Commit:** none. Push: none.

Labels below follow INV-TEST-002.

---

## Why the joint is UNRESOLVED

**Fact.** E1 PASS requires every HRP case to match an *independent* reference
model, and admin roots to be proven excluded by a case that fails if they
are counted.

**Fact.** This writer built the tracer and HRP-001..010 only. The lease
forbids `spikes/reachability/reference/`. That subtree was not created, not
read, and not reconstructed.

**Inference.** Agreement of the tracer with itself is not E1 evidence. The
governor still has to compare this spike to the other writer's model.

**Decision.** One contract verdict for the joint: `UNRESOLVED`. Dependents
stay blocked. This is not `PASS`, not `PASS-WITH-BOUND`, and not a
semantic failure of the ten matrix rows run here.

---

## Paths created (lease: `spikes/reachability/` excluding `reference/`)

| Path | Role |
|---|---|
| `spikes/reachability/src/ghcjvm/reachability/EdgeKind.java` | STRONG / ADMIN_ONLY / UNCLASSIFIED |
| `spikes/reachability/src/ghcjvm/reachability/HeapObject.java` | ordinary Java object + classified edges |
| `spikes/reachability/src/ghcjvm/reachability/Heap.java` | registry (admin Java root), semantic roots, weaks |
| `spikes/reachability/src/ghcjvm/reachability/WeakRecord.java` | admin-held key/value/finalizer; not `java.lang.ref.WeakReference` |
| `spikes/reachability/src/ghcjvm/reachability/SemanticPass.java` | mark from true roots; ephemeron fixed point; clear inactive keys |
| `spikes/reachability/src/ghcjvm/reachability/PassResult.java` | marked set + scan count |
| `spikes/reachability/src/ghcjvm/reachability/UnclassifiedFieldException.java` | HRP-010 fail-closed |
| `spikes/reachability/src/ghcjvm/reachability/HrpCases.java` | HRP-001..010 graphs |
| `spikes/reachability/src/ghcjvm/reachability/HrpMain.java` | driver; frozen `programs.json` compare; R7 flag |
| `spikes/reachability/Makefile` | `compile` / `test` / `negative` |
| `spikes/reachability/README.md` | how to run |
| `spikes/reachability/out/` | generated classes + `hrp-outcomes.txt` (untracked) |

No writes outside `spikes/reachability/`.
`oracle/expected/0001/programs.json` was read, never written
(`git diff -- oracle/expected/0001/programs.json` empty).

---

## Commands and exits

JDK (fact): Temurin 25.0.3+9 LTS, `java -Xverify:all`.

```
make -C spikes/reachability negative    # NEG_EXIT=0
make -C spikes/reachability test        # TEST_EXIT=0
```

Logs (scratch, not in tree):

- `admin-root-negative.log` sha256 `8c2477b75c492362def681e9c09a7f28268e3e27e5d6cc79ce6c7d99b8737dc4`
- `hrp-tests.log` sha256 `2098a440b404f95126d2ff924f423b1972ed6af0ec870bbeb7ff93c4ec9672ce`

Artifact: `spikes/reachability/out/hrp-outcomes.txt`
sha256 `c9ad5654be831248556add7166638713af308fa5c6d0784c4f4fd7896cefb826`

---

## Per-case matrix outcomes

| ID | Matrix required observation | Spike pass | Observation | Frozen oracle |
|---|---|---|---|---|
| HRP-001 | value activated/retained | true | `("HRP-001",1,True,True)` | agree (`WeakKeyLive`) |
| HRP-002 | key/value semantically inactive | true | `("HRP-002",True)` | agree (`WeakKeyDeadCycle`) |
| HRP-003 | fixed point activates v1 then v2 | true | `("HRP-003",True,True)` | agree (`WeakChain`) |
| HRP-004 | inactive two-ephemeron cycle; all inactive | true | `allInactive=true` | n/a (`oracle_program: null`) |
| HRP-005 | key dies after live pass; clear exactly once | true | `clearCount=1 finalizerScheduleCount=1` | n/a |
| HRP-006 | finalizer/resurrection phase ordering representable | true | `phase1Dead=true phase2Resurrect=true` | n/a |
| HRP-007 | host GC before pass does not drop admin-retained records | true | `recordsAvailable=true stillInactive=true` | n/a |
| HRP-008 | semantics independent of host GC timing | true | `N=32 stable=true rule-of-three-bound~=0.09375` | n/a |
| HRP-009 | long chain terminates in bound; all activated | true | `chain=64 allActivated=true rounds=65` | n/a |
| HRP-010 | unclassified field fails closed | true | `failedClosed=true` | n/a |

`failed=0 of 10`. `oracle_disagree=0`.

HRP-001..003 stdout strings were parsed from
`oracle/expected/0001/programs.json` (not from a hardcoded copy as the
source of truth). No FINDING: spike and frozen file match.

---

## Admin-root exclusion (R7) — fail, then pass

**Defect reintroduced.** `SemanticPass.run(heap, true)` treats
`Heap.adminRetained()` (registry + weak-record fields) as true semantic
roots.

```
ADMIN-ROOT-NEGATIVE id=HRP-004 countAdmin=true pass=false
observation=allInactive=false
detail=countAdmin=true anyMarked=true anyRetrievable=true rounds=1
R7 observed FAIL of 'all inactive' when admin roots are counted (defect visible)
NEG_EXIT=0
```

**Restored.** `countAdmin=false` (the default `test` run):
HRP-004 `pass=true` `allInactive=true` `anyMarked=false` `anyRetrievable=false`.

The assertion has been seen to fail. It is not a never-failing check.

---

## R2 — no zero-rate claims

**HRP-008.** N = 32 GC/pass pairs, seed `20260820` (contract). All 32
agreed. Rule-of-three bound on a disagreement rate: **~3/32 ≈ 0.09375
(95%)**. That bound is weak by itself.

**Mechanism (named, structural):** classified objects are ordinary Java
fields on the heap registry and on `WeakRecord`. Host GC cannot drop them
while those fields remain. `System.gc()` is corroboration only, not the
proof.

**HRP-007.** Same mechanism. `System.gc()` is not evidence that a
collection happened.

Do not read “stable=true” as “never happens”.

---

## HRP-003 one-pass probe

**Fact.** Weaks in `chain()` are inserted last-to-first. A single
weak-list scan therefore cannot activate the tail.

Observed: `onePassMissesV2=true` (`onePassV1=true`, `onePassV2=false`);
full pass `rounds=3` activates both. This is the frozen falsifier
“one-pass algorithm misses v2”, executed rather than hoped.

**HRP-009** uses the same reverse insertion: 64 activations + 1 idle
scan = 65 rounds, under the frozen cap of 1024.

---

## What this spike is not

- Not `java.lang.ref.WeakReference` / `SoftReference` / `PhantomReference`
  (INADMISSIBLE as ephemeron proof). No `java.lang.ref` imports.
- Not the independent reference model.
- Not DEAD-001..008 (out of this task’s HRP-001..010 scope).
- Not a production RTS.

---

## Surprises / remaining uncertainty

1. **Fact.** Activation freeze text still says `oracle/expected/0001/` was
   absent. HEAD `7f489d8` captured and froze `programs.json`. This spike
   compared against that frozen file and agreed. No oracle edit.
2. **Hypothesis.** HRP-006 is a two-pass stand-in for GHC-like ordering
   (schedule the finalizer after a dead-key pass; a later pass with the
   finalizer as a semantic root can resurrect). `oracle_program` is null,
   so this is not a native-GHC freeze.
3. **Fact.** E1 comparison with the other writer’s model is not done here.
4. **Inference.** Lucky weak-list order would let a one-pass tracer pass
   HRP-003. Reverse insertion was required to make the falsifier bite.

No matrix row leaked. No value that must survive was cleared. No
disagreement with `programs.json`. Those facts still do not discharge E1.

---

## Porcelain

`git status --porcelain=v1 -uno` (tracked changes only):

```
(empty)
```

`git status --porcelain=v1`:

```
?? spikes/
```

HEAD was not advanced. `oracle/expected/0001/programs.json` is unmodified.
`spikes/reachability/reference/` does not exist in this worktree.


## Superseded claims in this file

- HRP-007 and HRP-008 are recorded here as passing with a rule-of-three bound.
  The artifact `out/hrp-outcomes.txt` records them `pass=VACUOUS` with
  `rule-of-three-bound=N/A-VACUOUS`; they contribute NO positive confirmation.
- The tally here reads `failed=0 of 10`. The artifact reads
  `failed=0 graded=9 vacuous=2 of 11`.
- `phase2Resurrect` is cited from a superseded artifact.
- The corpus cross-check is described as covering more keys than it does. It
  compares THREE effective keys; four of the seven are derived on both sides.
