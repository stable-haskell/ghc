<!-- SPDX-License-Identifier: Apache-2.0 -->
# ERRATA — c6a7f2c was committed on a RED gate, and a flaky test found

`ac6: false`. Records a supervisor process failure and the defect it exposed.

## What happened

`c6a7f2c` ("ffi regrade: PASS-WITH-BOUND") was committed while `make ready`
returned **exit 2**.

The cause is a missing guard. Every prior commit today used the form:

```sh
make ready > log 2>&1; R=$?
if [ $R -eq 0 ]; then git commit ...; else echo "RED"; fi
```

That invocation dropped the `if`, so the commit ran unconditionally. The exit
code was printed and ignored.

**This is exactly the `4976ef6` failure mode**, which this project already has an
ERRATA for, which is named in
`agent-scratch/jvm-ghc-full-implementation.goal` under "instruments that lied",
and which the supervisor cited repeatedly during the day before committing it.

## The red was real but unrelated — established AFTER the fact

- Failure: `tests/provenance/test_d9c_p0_slice2_stable_supervisor.py:4555`,
  `test_identity_verification_failure_enriches_exact_proc`, in
  `d9c-attribution-probe-check`.
- `c6a7f2c` touches **zero** d9c files.
- The test passes **5/5 in isolation**.
- `make ready` re-run on the identical tree: **exit 0, all scaffold gates
  passed**.

So the commit's content is sound and `c6a7f2c` stands. But that was determined
AFTER committing rather than before. Had it been a real regression, a bad commit
would already be in history, and the only reason it is not is luck rather than
process.

## FINDING — the test is flaky, and that is its own defect

`test_identity_verification_failure_enriches_exact_proc` fails intermittently
under the full suite and passes in isolation. Observed rate: 1 red in 2 full-suite
runs, 0 in 5 isolated runs. Under R2 that is far too small a sample to bound
anything usefully; it establishes only that the test is NOT deterministic.

The test inspects live process identity (`exact_proc` enrichment on an identity
verification failure), so it plausibly depends on live process state or on
ordering under load. Cause NOT established — this record does not assert one.

**Why this matters beyond one commit:** an intermittently red gate teaches
whoever meets it to explain it away. Today that person was the supervisor, who
had spent the day insisting that gate exit codes be read before committing. A
flaky test in a gate is not a nuisance; it is a slow-acting solvent on the whole
discipline.

Recommended, not done here: quarantine or repair
`test_identity_verification_failure_enriches_exact_proc`, and until then treat a
`d9c-attribution-probe-check` red as requiring an explicit isolation re-run
before any conclusion.

## Corrective action

1. The guard is not optional. Any commit sequence must be
   `make ready …; R=$?; if [ $R -eq 0 ] …` with no exceptions, including when the
   commit message is already written and the work feels finished. The failure
   happened at the end of a long sequence, which is exactly when it would.
2. A red gate is investigated BEFORE the commit, never after. "It was unrelated"
   is a conclusion that requires evidence, and evidence gathered after the commit
   cannot un-commit it.
3. This errata is committed rather than mentioned, because the previous instance
   of this failure is only visible today because someone wrote it down.
