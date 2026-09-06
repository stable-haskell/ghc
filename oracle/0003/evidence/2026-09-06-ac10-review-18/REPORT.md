<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC10 round 18 — fresh independent review

**Verdict as delivered: BLOCKED BY 4 HIGH** — plus a criteria finding (§5)
the reviewer considers more important than the four HIGHs.

Recorded by the governor; the reviewer's harness blocked its own write. HEAD
under test `338da982`; every survival re-measured at `07734c0c` and surviving
there. Two mirrors, sentinel re-copied AFTER every reset, anchors asserted
unique, green baselines both sides, two-lane gating (a reduced 7-check lane,
then the full 17), exit codes without pipelines.

## Findings

| # | sev | finding | mutation | result |
|---|---|---|---|---|
| H1 | HIGH | the allowlist's own exemption is the hole: a `test_`-named module is skipped by `ADAPTER_MODULES` and by all four predicate scans, imported by `discover` (0 tests, no count moves) and by `cli.py` as ordinary product code | `bin_testprefix` | SURVIVED 17/17 |
| H1a | HIGH | same, as a namespace package — invisible to the allowlist, to `discover` (3.11+ dropped namespace-package discovery), and to `_adapter_dirs()` | `bin_nspkg` | SURVIVED 17/17 |
| H2 | HIGH | `rglob("*.py")` is an extension enumeration of size one; codec in `jstg/wire.codec`, loaded by `SourceFileLoader` | `bin_nonpy` | SURVIVED 17/17 |
| H3 | HIGH | code outside every scanned root, reached by a tracked directory symlink — `Path.rglob` in 3.12 does not descend into it, the import system does — or simply by `sys.path` | `bin_symlinkdir`, `bin_tests_dir` | both SURVIVED 17/17 |
| H4 | HIGH | round 17's HIGH 1a (`_Buf = bytearray`) still open, as a new file in `scripts/` — the allowlist's declared non-scope, the predicate's scope | `bin_scripts_alias` | SURVIVED 17/17 |
| M1 | MED | the seven `oracle/0002/corpus/*.hs` sources `GOAL-0003-FREEZE.md` calls read-only are pinned only by side effects | `corpus_hs_append` | SURVIVED |
| M2 | MED | the R1.2/R2.6 admission tests carry HARDCODED lists of seven and four commands; a new subcommand is never exercised | measured | — |
| L1 | LOW | `sentinel/observed/pre.txt` compared by witness, not pinned by bytes | `sentinel_pre` | SURVIVED |
| L2 | LOW | a tracked sourceless `wire.pyc` codec dies only to `test_no_python_bytecode`, a git-hygiene check written for another purpose | `bin_pyc_tracked` | KILLED (by accident) |
| — | null | R1.1, R2.4, R2.6, R4.1, R4.3 reject branches, unmutated in round 17 | 5 mutations | all KILLED |

Every `bin_*` was executed as working code before gating: `jstg binary`
emitted 1717 bytes carrying NUL and 17 other control bytes, and `jstg unbinary`
round-tripped **byte-identical** to the frozen bundle (`cmp` rc=0).

## The rule map

All 24 rules map. **Twenty-two have a runtime reject branch and at least one
test observed failing under mutation.** R5.1a is an explicit, tested absence.
R1.6 is the one rule with no runtime enforcement at all, and its map is a set
of syntactic scans — which is §5.

R4.2's exclusion half: **none observed at `338da982`** (round 17's open item,
verified 0 matching tests); **closed at `c6139ce7`** by the three tests added
there.

## §5 — is this loop convergent?

**No, not as posed, and the reason is structural.**

**What HAS converged.** Round 10 was the last round whose HIGH was a validator
behaviour. Rounds 11–14's were about freezing the spec's text; 15–18's are all
R1.6's syntactic enforcement. Round 17 mutated seven validator reject
branches, this round five more — twelve of twelve killed by the test named for
the rule. *"The behavioural core — 22 rules with a reject branch, 1 with a
tested absence — is stable and has been for seven rounds. AC10 is satisfiable
for those 23 rules and, on this evidence, satisfied."*

**What cannot.** R1.6 is a statement about MEANING; the gate checks TEXT.
Whether a program computes a second representation is not decidable from its
syntax, so every syntactic guard is an enumerated approximation and *"an
adversary who reads the guard writes the next member."*

    guard size, rounds 11-17:
    90 -> 167 -> 252 -> 304 -> 335 -> 374 -> 425 -> 434 -> 456 -> 546 -> 663

Each step was beaten by the next round. This round beat the 663-line version
six ways in one sitting, *"none of them clever: the guard's own exclusion
(`test_`), its own extension (`*.py`), its own roots (`tests/`), the walker's
own semantics (symlinks), and a spelling round 17 already reported."*

**The threat model is the inconsistency.** The adversary may edit `cli.py` and
add files but, by convention only, not the guard. Nothing enforces that; the
guard file is not frozen, and freezing it moves the question to the freeze.
*"An adversary with commit access defeats any in-repo gate by editing the
gate."* So the only attacker an in-repo gate can defend against is the
non-adversarial one — drift, accident, a well-meaning contributor. **Against
that attacker the current guards are strong.**

**Falsifiable prediction, offered so round 19 is not a rerun.** If round 19
extends the enumeration, three evasions are named in advance: a tracked zip on
`sys.path`; a codec from `getattr(int, "to_" + "bytes")`; and a `.so`
extension module, which no check in the tree examines.

## What the reviewer proposed instead

1. **State the threat model in the criterion** — an evasion requiring the
   reviewer to read the gate and write around it is a stated BOUND, not a gap,
   provided the shipped surface is covered at runtime. Operator decision.
2. **Add one runtime property at the shipped surface and stop extending
   predicates.** Every CLI-wired evasion of rounds 16–18 shares two observables
   independent of spelling: a subcommand v1 does not define, and output that is
   not text. Proof of concept measured: baseline OK, **all six survivals → 3
   failures each**, baseline OK after. Also closes M2.
3. **Remove the allowlist's `test_` exemption** rather than extend it.

## Bounds

* Ten designed-to-die mutations, 0 misses → miss rate bounded at ~3/10 = 30%.
  *"Not useful, not offered as one. The eight survivals are the findings; the
  kills bound nothing."*
* **One spurious KILLED in 10 full-gate mutation runs**, reversed on re-run —
  a supervisor race, not the mutation. So the spurious-kill rate is bounded
  only at ~3/19 ≈ 16% **and is not zero**, which is why every KILLED is
  attributed to a named test and none rests on rc alone.
* The `07734c0c` re-measurement is REDUCED gate only; "by inspection the seven
  checks are the only ones whose inputs the mutations touch" is stated as a
  claim, not a measurement.
* Not mutated: R3.5's `LEAKY` arms, R4.4, R5.1's content checks,
  `canonical.parse`/`write`.
* Confirmed at predicate level only, NOT counted: a `.so` extension module;
  `zipimport` from a tracked archive; `getattr(int, "to_" + "bytes")`.
* The ten orphaned busy-loops recorded in `6d275c9f` saturated the machine
  until 01:35, so the earlier half of these runs was contended. Outcomes
  unaffected; wall-clock (~10 min per full gate) was not.
