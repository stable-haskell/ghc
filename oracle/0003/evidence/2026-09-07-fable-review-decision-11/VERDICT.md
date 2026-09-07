<!-- SPDX-License-Identifier: Apache-2.0 -->
# Fable 5.1 review of decision §11 — BLOCK on option A

Dispatched per the goal file's reviewer routing: *"Fable 5.1: goal completion,
**gate-relaxing decisions**, contradictory evidence, anything where being wrong
is expensive… Do not silently skip review; an unreviewed gate relaxation is how
this project lost a window."* Option A relaxes how R1.6 HIGHs are graded, so it
is that. I had been holding §11 for the operator without this review, which was
a step skipped.

Read-only contract, no mutating command, no recursive agents.

## Verdict

**BLOCK option A as worded. APPROVE option B as the interim record, with two
corrections. Not round 19 as a rerun.**

## The finding I verified first, because it is against my own work

> The supporting measurement has no artifact.

**Confirmed.** `git show --stat 57415a87` — the commit whose message says two
of three predicted evasions were KILLED by the surface guard — touched exactly:

```
MANIFEST.json                                    |  4 +-
SHA256SUMS                                       |  2 +-
handoff/goal-0003/PENDING-OPERATOR-DECISIONS.md  | 51 +++++++++++++++-
```

No evidence directory, no mutation script, no log. I recorded a
SURVIVED/KILLED measurement as prose and cited it to the operator as the reason
option A was safe. The goal file rules exactly this out: *"Source presence and
agent assertion are not evidence: name test IDs and artifact hashes."*

**The claim is withdrawn**, not re-stated. Reproducing it would require the
codecs and logs it never had.

Also confirmed: rounds **13, 14 and 15 have zero tracked files** (16/17/18 have
2/1/1). Round 15 is the first of the 15–18 chain that A's wording is built on.

## Why A is a goalpost move even though a threat model is legitimate

The reviewer separates these cleanly, and the distinction is right:

- **Legitimate:** AC10 says "no unresolved critical/high" and never defines
  severity or "gap". 22 rules are certified by mutating an existing reject
  branch — a *drift* model. R1.6 alone is graded against an adversary. Stating
  one threat model **for all of AC10, in artifact terms** clarifies an
  undefined term, and the project has done this before (R1.4; ADR 0009).
- **Not legitimate, and this is A:** a rule-specific carve-out, drafted by the
  guards' author, after four HIGHs, whose stated purpose is that "rounds 15–18's
  R1.6 HIGHs become bounds." That is choosing the bar after the result, which
  `GOAL-0003-FREEZE.md:5` exists to prevent: *"so a result cannot retroactively
  choose the bar it is measured against."*

And A's classification test is about **reviewer process, not the artifact**:
AC10 requires mapping code to every rule, so every reviewer reads the scans, so
every future evasion trivially "required reading the gate." That is a blanket
exemption, not a bound.

A also **fails on its own terms**: its proviso says "provided the runtime check
still catches it", and per H5 the runtime check reads stdout only, with default
options. A base64-armoured or stderr payload passes, so the first round-19
finding of that shape is a HIGH and the row is still unclosable.

## What is new and constructive: three instruments never tried

Verified absent from the tree (`addaudithook`, `settrace`, `setprofile` appear
nowhere in the adapter or foundation tests):

1. **Exact-bytes goldens** of stdout *and stderr* for all seven subcommands on
   the frozen bundle — the fuzz seed is pinnable (default `20260906`). Kills
   ASCII armour and stderr payloads at **zero enumeration cost**.
2. **Dynamic import/exec audit** under `sys.addaudithook`: assert loaded
   non-stdlib modules ⊆ `ADAPTER_MODULES`, no write-mode opens. Kills the zip on
   `sys.path`, the `.so` extension, `SourceFileLoader`, the symlinked directory
   and the `test_`-named module — **the whole file/location dimension that
   consumed rounds 11–15 and 18** — because every one must be *loaded* to run.
   Reading this instrument does not extend its bound.
3. **Option-string pin** per subcommand, closing the flag-reached residual.

None decides R1.6. Together they move the remaining bound to "inputs outside
the frozen corpus and fuzz seed" — stated and small. That is a materially
different picture from "enumerate more spellings", and it answers the question
I had concluded was unanswerable.

The reviewer also **cleared two of review 983's candidates by computation**:
`metavar=` makes the regex return `None` and the guard raise — fail-closed, not
an evasion; `help=SUPPRESS` leaves the subcommand in the brace list. The stderr
and flag candidates are real.

## Recommended path: A′

Land instruments (1)–(3); then, as an **explicit, separately committed
invalidating revision by the operator**, state one threat model for **all of
AC10** in artifact terms; then one fresh round whose task is to exploit the
*stated* bound. A round against the same instrument is a rerun; a round against
a new kind of instrument is a falsification.

## Controls the reviewer says would have caught my error

- Apply the freeze's own vacuous-pass rule to the **mitigation claim**: before
  citing the runtime guard as covering "a second encoding leaving the process",
  write one negative fixture per class the sentence names (armoured,
  flag-reached, stderr) and observe the guard fail. It was tested only against
  the class it was built from — review 983's "enumerated set standing in for a
  property", one layer up.
- A SURVIVED/KILLED measurement lands with its script and log in a tracked
  directory. `57415a87` would have been refused.
- Authorship separation: a criteria revision and its supporting measurement
  should not both come from the guard's author.

## On AC9

Confirmed as a second affected row, and the sheet did not price it. Round 15
graded its R1.6 finding HIGH *because of AC9's wording*. Under either option
AC9's row must carry the bound explicitly; review 983's H2 note stays.
