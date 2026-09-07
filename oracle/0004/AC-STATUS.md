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
| 9 | generated-code execution sandboxable; inherits no credentials | PASS | `test_sandbox.py` allowlist; measured 2026-09-07: parent 174 vars, child 10, three planted canaries reached nothing |
| 10 | no unresolved critical/high finding | **NOT MET** | JVM-axis review: 2 HIGH (case-fold class collision, unbounded `methods_count`), repair in flight; security-axis review still running |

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

The JVM-axis review returned 2 HIGH. Both are confirmed, both are real, and
neither is an evasion of a declared bound:

* a case-fold class collision silently swaps compiled code between two
  legal Haskell module names (`Xml` / `XML`), reproduced by the governor;
* `methods_count` is a `u2` that no budget check bounds.

Repair 6 is in flight; both fixes are refusals, not capability. A second
review on the security axis is still running, so this row cannot close even
when repair 6 lands — AC10 asks for *no unresolved* HIGH, and one reviewer's
silence is not the other's verdict.

Goal 0004 does not complete at this commit.
