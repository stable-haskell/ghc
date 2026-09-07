<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 — acceptance criteria status

Everything below is derived from the tree at `7e7e54e0`, not from commit
prose. Each row names the artifact that settles it. Where a row says
PASS-WITH-BOUND, the bound is stated; N non-observations bound a rate at
~3/N and never establish zero.

Two rows are open at the time of writing and are marked so. A row is not
satisfied by source presence or by an agent's report.

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | consumes only validated JSTG; rejects unvalidated/feature-mismatched | PASS | `admit/admit.py`; `test_admit.py`, `test_admission_is_the_only_path.py`, `test_identity_binding.py` |
| 2 | byte-identical across repeated clean builds | PASS-WITH-BOUND | `test_determinism.py`, N=20, ~3/20; control evidence below |
| 3 | every emitted class passes library verification and `-Xverify:all` | PASS | `runtime/Loader.java`; `test_verify.py` incl. planted-unverified refusal |
| 4 | adversarial oversized input split/sharded without overflow | PASS-WITH-BOUND | `split/plan.py`, `test_split.py`, `test_split_determinism.py`; estimator audited over ~40 enumerated forms (~3/40), two real pool under-estimates found and fixed |
| 5 | cross-module symbols deterministic; precise diagnostics | PASS | `test_manifest.py` (missing/duplicate/profile, 9 negatives), `test_names.py` |
| 6 | no mutable Haskell CAF/evaluation state in `<clinit>` | PASS | `Loader.clinitKind` walks the real Code attribute, admits only RETURN/NOP; control in `test_lower.py` |
| 7 | JVM IR testable independently of bytecode-library objects | PASS | `test_lower.py` imports only `lowering.*` and `naming.*` |
| 8 | classloader soak reveals no unbounded loader/registry leak | PASS-WITH-BOUND | `test_soak.py`, N=20, ~3/20, with an in-suite planted-leak positive control |
| 9 | generated-code execution sandboxable; inherits no credentials | PASS | `test_sandbox.py`; measured by the governor at parent 174 / child 10 with three canaries dropped, and since repair 7 the control genuinely fails when the allowlist is deleted |
| 10 | no unresolved critical/high finding | **PENDING RE-REVIEW** | two reviews found five HIGH; all five fixed (`1c6c1990`, `236b1fc3`). An adversarial review *of the fixes* is in flight |

## AC2 — the bound, stated exactly

0 variations in N=20 clean builds bounds the variation rate at ~3/20. The
dimensions varied are cwd, `TMPDIR`, and `PYTHONHASHSEED`. **Not varied and
therefore not bounded:** wall-clock date, hostname, user name, filesystem
ordering, JDK build, locale beyond `LC_*`.

The instrument was put under a mutation control on 2026-09-07 rather than
trusted. Single-site controls survive because method order is fixed twice
independently; the two-site control gives 10 variations in 20 builds. See
`evidence/2026-09-07-ac2-determinism-control/`.

## AC9 — what the allowlist does not do

The child environment is an allowlist of 10 names, so a credential must be
named in the allowlist to pass. This bounds **environment** inheritance. It
is not a network control: the `sandbox-exec` profile is the only thing
restricting sockets, and it is macOS-only. Off macOS the wrapper errors
rather than skipping, which is the correct failure direction, but it means
AC9's evidence is macOS-only. JDK 25 has no SecurityManager, so there is no
in-process confinement to fall back on.

## The scope AC1 and AC3 actually cover

Twelve of the fifteen exports of the valid v1 corpus bundle are **refused**,
not compiled, because their forms are outside R4.1's seven admitted ones.
That is ADR 0009's corpus-bounded scope working as specified, not a defect.
It does mean the green suite covers three exports end to end, and no reader
of a test count should infer bundle-wide coverage. `test_corpus_lower.py`
walks all fifteen and asserts the split: 3 lower, 12 refuse by a named rule,
0 crash.

## AC4 — what the audit found and what it leaves open

`estimate_pool` under-counted two encodings the emitter genuinely produces:
`ldc2_w` CASE tags (two pool entries each) and `ldc CONSTANT_Integer` slot
indices past the `sipush` range. At 23 tags the estimate was 72 against an
actual 73; a 300-arg jump over high slots was short by 567. Either lets the
planner pack a shard that overflows at emit time, which is exactly what AC4
forbids. Both are fixed from the encodings and both controls were observed
failing. See `evidence/2026-09-07-ac4-estimator-bound/`.

The verdict is PASS-WITH-BOUND, not PASS: ~40 enumerated forms bound the
defect rate at ~3/40. The minimum code margin is 11 bytes, at `RETURN 0` —
thin enough that a later change could erase it without any test noticing.

## AC10 — not met at this commit

Two independent reviews on different axes returned five HIGHs between them.
Running one reviewer would have found at most three; neither axis subsumes
the other, and neither found the other's findings.

**JVM axis, both fixed at `1c6c1990`:** a case-fold class collision that
silently swaps compiled code between two legal Haskell module names, and an
unbounded `methods_count`. Both fixed by refusing, not by adding capability.

**Security axis, repair 7 in flight:** the F7 credential control cannot fail;
`Case.bound` is discarded on the branching path and returns a wrong value;
`_terminates` breaks the shard chain silently.

The security review also returned 7 MEDIUMs. Three of them — a forgeable
`Admitted` token, an export check that ignores `status`, and a `Loader` that
guards classes rather than the loader — are governor-owned questions about
the admission and loading boundaries rather than local bugs, and are recorded
in the review evidence for disposition.

## AC9 now has the protection its pass was resting on

The mechanism was always correct — 174 parent variables reduce to 10 and
three planted credentials reach nothing — but until repair 7 the suite's own
control planted its canary in a copy of `os.environ` while the filter reads
`os.environ`, so deleting the allowlist left the tests green. The control now
fails when the allowlist is removed, verified in the main checkout. AC9's
pass no longer rests on a one-off measurement.

## Why AC10 is not simply closed

All five HIGHs are fixed and the gate is green at 170 tests. That is not
sufficient. Three of the five fixes were themselves changes to safety
machinery, and one — `Case.bound` on the branching path — changed lowering
semantics, which is the riskiest kind of change this goal permits. A fix is
a code change like any other and earns the same suspicion as the code it
repaired. An adversarial review of the five fixes is in flight; AC10 closes
on its verdict, not on the gate being green.
