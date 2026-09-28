<!-- SPDX-License-Identifier: Apache-2.0 -->
# SPEC-GEN-A1 INTEGRATE record

## Verdict

`coord/verdicts/SPEC-GEN-A1-e1634141.md`:
INTEGRATE-WITH-FOLLOW-UPS, tip-exact `e1634141` only.
Merged onto master `77e94049` (HARNESS-UNCAUGHT, this batch)
as merge commit `540ee06b` — the four reviewed commits land
bit-for-bit, no re-cut. The reviewed worktree was not moved.

## What landed

| SHA | Subject |
|---|---|
| `038c27eb` | SPEC-GEN A1: add the per-family Spec-block generator. |
| `e1141a2f` | SPEC-GEN A1: add the 12 family claim files. |
| `5dce89c0` | SPEC-GEN A1: add the emission-vs-live gate. |
| `e1634141` | SPEC-GEN A1: mark the generator executable. |

14 new files, 0 deletions (`scripts/spec_gen.py`,
`primops/families/*.json` ×12,
`tests/primops/test_spec_gen_a1.py`). No D2–D9 pin or
protected path touched. Author exact all commits. No
MANIFEST/SHA256SUMS on the branch (governor refreshes at
integration, this batch).

## Gates (quoted, master `540ee06b`)

```
make primops-check
Ran 41 tests in 7.761s
OK
check_primops: 382 implemented names map exactly (table+saturation-rule arity/results match Primops.java)
check_primops: byte-identical regeneration OK (8 artefacts)
check_primops: PASS
```

Pre-review + operator-review evidence carried over from the
READY + governor addendum
(`coord/reviews/SPEC-GEN-A1-e1634141-READY.md`,
`...-GOVERNOR-ADDENDUM.md`): digest `d73853ba…4e56`,
byte-identical names, 12 schema mutants red, merge-tree
clean vs master and vs H2a `fe25d8e5`.

## Follow-ups (carry into later slices; none blocks A1)

- A1-1: `owner`/`corpus` fields were dropped (recorded in
  `coord/tasks/SPEC-GEN-CODE.md`); re-key the SG16-4
  mutant's "unknown" key to a never-valid name.
- A1-2: JSON-vs-Java equality gate for `codegen_owned`/`parks`
  (SG2-7) lands in S2/S3 before anything consumes the flags.
- A1-3: the H2b task names the 3-claim + `Addr#`→`ADDR`
  addition and routes the count/digest re-pin as a
  governor-reviewed oracle change (recorded in the H2b task;
  must resolve before/as part of H2b integration).
- A1-4: retarget/flip the live SG16-6 test to the SG3-6
  package choice at S2; S4 wires `--java-dir`.
- A1-5: mutant assertions match rule tags only (precision
  note, no action).
- A1-6: CLI `check` validates schema only; S4 compares
  against the baseline when wiring it into the build.
