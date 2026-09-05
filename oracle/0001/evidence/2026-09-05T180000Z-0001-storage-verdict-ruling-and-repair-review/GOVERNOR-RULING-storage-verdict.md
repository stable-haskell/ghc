# GOVERNOR RULING: storage is UNRESOLVED NOW, and PASS-WITH-BOUND on closure.
# Not "UNRESOLVED, terminal by design".

## The conflict, and why the supervisor did not decide it

`storage` was recorded UNRESOLVED with the gloss "terminal by design: E8 has no
pass criterion by construction". The PROTECTED artifacts do not say that:

  * `oracle/0001/contract.json` lists `storage` among six joints taking one of
    five verdicts, with NO exemption;
  * `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md:80` gives STOR-001 a
    CHECKABLE required observation -- "raw host-object vs handle/slab
    measurements recorded; no semantic waiver from speed" -- and a falsifier,
    "performance used as a semantic pass";
  * `:87` defines PASS as "required cases represented and reviewed";
  * `goals/0001-architecture-falsification-spikes.md:103` (protected) states the
    acceptance criterion directly: "Raw performance measurements and host
    configuration are recorded without turning prototype speed into a semantic
    waiver."

The supervisor found this and escalated rather than ruling, because the reading
that follows also completes the supervisor's active goal and unblocks Goals
0002-0004. The escalation disclosed that interest in its first paragraph.

## What the adjudication found that the supervisor had missed

`agent-scratch/goal-0001/FREEZE-CRITERIA.md:259-283` -- the pre-registration
itself -- says: "The pre-existing contract WINS on every point of overlap ...
Section 1's PASS/FAIL and section 3's 'null' are withdrawn as a vocabulary."

So the pre-registration SUBORDINATED ITS OWN VOCABULARY to the contract, before
any result existed, and explicitly withdrew "PASS/FAIL DOES NOT APPLY" as
vocabulary. There is no conflict to adjudicate: both documents point the same
way. What survives of E8 is its SUBSTANCE -- no performance threshold, the
numbers select nothing -- not its verdict vocabulary.

"No criterion by construction" is therefore FALSE at the protected level. There
IS a criterion; it is procedural rather than performance-based, and it was met.

## The ruling

**Now: UNRESOLVED** -- but for the contract's REAL reason, not the invented one.
PASS requires "represented AND REVIEWED", and the joint's first adversarial
review returned nine findings including a harness that cannot fail (`make check`
exits 0 with five of six structural walks deleted; `--fault=missing-measurement`
injects nothing; four Makefile sites mask a non-zero JVM exit). Evidence that
has been reviewed and found defective is not yet evidence. Record it as
`UNRESOLVED -- review findings open`, NOT as "terminal by design".

**On closure of those findings: PASS-WITH-BOUND**, with the bound stated as
NO SEMANTIC PROPERTY OF STORAGE WAS TESTED. This joint validates recording
discipline only; the numbers rank, select and authorize nothing.

## Why not bare PASS

It would mislead. "storage: PASS" quoted downstream reads as "storage
validated", against `goals/0001-...:45` ("No performance claim") and `:64` ("no
production recommendation by benchmark alone"). PASS-WITH-BOUND is the honest
value and is already this project's practiced idiom -- four other joints use it
for evidence-scope bounds.

## Why not keep UNRESOLVED as the final value

Two independent reasons.

  1. `EXPERIMENT-CONTRACT:60` makes "dependents stay blocked" part of the
     DEFINITION of UNRESOLVED, and dependents attach to the GOAL, not to
     joints. The manifest cannot authorize while any joint carries that value.
     The "terminal_by_design" note in the draft manifest does not change a
     frozen definition -- it is a SIXTH VALUE INVENTED AFTER RESULTS, which is
     exactly what the freeze forbids.
  2. The load-bearing sentence for keeping it (`spikes/storage/VERDICT.md:18-20`,
     "reaching either value here would be the STOR-001 falsifier itself")
     INVERTS the falsifier. The falsifier is speed used to pass a SEMANTIC
     joint. Passing STOR-001 because measurements were recorded and no waiver
     was taken is not that.

## Vocabulary: do NOT revise the frozen document

There is a real gap -- five values with no "not applicable" -- but
PASS-WITH-BOUND closes it without inventing a value, and the strain on
"target-defined limitation" is no greater than in the four joints already using
it for statistical bounds. An invalidating revision would require stating what
was learned that invalidates the criterion, and nothing was: the criterion at
`goals/0001-...:103` is sound and was met.

## Correction to the supervisor's framing

The supervisor presented storage as the last gate on Goal 0001 completion. It
is not. The draft continuation manifest lists four other reasons it cannot
authorize. That framing overstated storage's role in a direction convenient to
the supervisor, and is recorded here as such.

## Follow-through required in the same slice as the harness repairs

  * correct `spikes/storage/VERDICT.md:18-20` (inverted falsifier);
  * drop "Per the frozen contract, E8 informs..." from
    `results/storage-measurements.txt:80` and `README.md:6` -- wrong authority;
    cite FREEZE-CRITERIA section 1 E8 and `goals/0001-...:64`;
  * remove `terminal_by_design` from the continuation manifest.
