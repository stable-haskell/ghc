# Goal 0002 freeze — fixed BEFORE implementation

Frozen at `1c6d4f9c` (Goal 0001 completion), before any adapter code exists.
Nothing below may be changed after implementation results are visible except by
an explicit invalidating revision that states what was learned.

This document exists because Goal 0001 produced TWO CONFLICTING FREEZES by not
writing one first, and because its supervisor made nine false claims whose
common mechanism was inferring a measurement from an observation. The
counter-measure is to fix the criteria before the results can influence them.

## 1. What this goal may NOT re-derive

Goal 0001's bounds are INHERITED, not discharged. Its continuation manifest
(`oracle/0001/evidence/2026-09-05T220000Z-0001-continuation-manifest/`) carries a
`not_citable` list of nine entries, four of which retract supervisor claims.
Binding consequences for the adapter:

  * ADR 0003 is CONFIRMED WITH BOUNDS and its HOST-COLLECTOR INTERACTION IS
    UNTESTED (HRP-007/008 vacuous). No adapter decision may rest on host-GC
    behaviour and cite Goal 0001.
  * S-6's classification rule is scoped to `-N1`, MIO, copying GC, `-O0`, and
    only `-threaded` was recorded rather than asserted.
  * The spikes are Java as a MODELLING choice; the backend emits bytecode
    (`docs/architecture/SPIKE-LANGUAGE-IS-NOT-BACKEND-LANGUAGE.md`).

## 2. Pinned inputs

  * GHC source: the Goal 0000 pin, `ghc_rev 2c2ebfa8`, via
    `sources/manifest.json`. The adapter overlays `patches/ghc/` per
    `docs/roadmap/INTERFACE-MAP.md`.
  * Oracle compiler for any comparison: the Goal 0020 binary,
    `bin/ghc` sha256 `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`.
  * Compiler flags for corpus export: `-O0`. Any other optimisation level is a
    DIFFERENT experiment and must be recorded as one.

## 3. Determinism criterion — the acceptance criterion states it, this fixes HOW

AC: "byte-identical canonical bundles across at least three clean repeated
builds and distinct checkout paths."

FROZEN INTERPRETATION, fixed now so it cannot be relaxed later:

  * N = 3 clean builds MINIMUM, and at least TWO DISTINCT absolute checkout
    paths among them. Three builds at one path do NOT satisfy this.
  * "Byte-identical" applies to the CANONICAL BUNDLE. A bundle that embeds an
    absolute path, a timestamp, a process id, or a hostname is NOT canonical and
    the defect is in the exporter, not in the comparison. Goal 0001 shipped
    three artifacts that embedded a checkout path and had to repair two of them.
  * 3 matching builds BOUND a variation rate at ~3/3 = 100%, which is to say
    THEY BOUND ALMOST NOTHING. N=3 is the acceptance floor, not evidence of
    determinism. Any claim stronger than "no variation observed in N builds"
    requires a stated N and its ~3/N bound. A single matching pair is not
    evidence and has twice closed a root cause wrongly in this repository.
  * A build that matches because the exporter did not run, emitted nothing, or
    was skipped is a VACUOUS pass. The comparison must assert the bundle is
    non-empty and contains the expected module set before comparing hashes.

## 4. Golden corpus — membership fixed before results

The corpus is fixed at freeze time and recorded in
`oracle/0002/corpus/MANIFEST.md` when this goal activates. Adding a module after
seeing an export failure is FORBIDDEN; removing one requires an invalidating
revision naming what was learned.

Required coverage classes, each with at least one module:

  1. a pure first-order function over unboxed and boxed primitives;
  2. a data type with multiple constructors and strict/lazy fields;
  3. a closure capturing free variables (a PAP-shaped case);
  4. a recursive/knot-tied binding;
  5. a `case` on an unboxed sum or tuple, post-unarise;
  6. a module importing another corpus module, for cross-module symbol refs;
  7. a module exercising at least one STG form the adapter REJECTS, for the
     negative path.

Class 7 is not optional: an exporter with no demonstrated rejection has an
UNTESTED fail-closed path, which is the defect class that made three Goal 0001
spikes unable to fail.

## 5. Decision criteria

Verdict vocabulary is the Goal 0001 contract's five values, and they mean the
same things: PASS, PASS-WITH-BOUND, FAIL-IMPLEMENTATION (one justified repeat),
FAIL-ARCHITECTURE, UNRESOLVED (evidence insufficient; dependents stay blocked).

  * A criterion is NOT satisfied by source presence or an agent assertion. Record
    test IDs and artifact hashes.
  * A NULL IS A RESULT. Report UNRESOLVED rather than rounding.
  * Every negative control must be OBSERVED FIRING FOR THE RIGHT REASON. A
    control that fires because a file was never written, because an assertion is
    gated on its own injected flag, or because it merely stopped holding, is not
    a test. All three occurred in Goal 0001.
  * Every gate must be shown able to FAIL. Before citing any "exit 0" for a new
    check, break it deliberately and observe non-zero. Three Goal 0001 spikes had
    no `System.exit` reaching their verdict.

## 6. Artifact binding policy, corrected from Goal 0001

An artifact is bound by hash ONLY if it is reproducible. At freeze time each
declared artifact is classified:

  * FULLY REPRODUCIBLE -- bound by hash;
  * CONDITIONED -- bound only together with the named condition (e.g. toolchain
    provenance);
  * NOT BINDABLE -- explicitly declined, with the reason.

Recording a hash for an artifact that cannot reproduce is a false statement
inside the completion record. Goal 0001 declined one artifact on this basis, and
Goal 0002's own pre-execution gate then CONFIRMED the decision: that artifact's
hash had changed, and binding it would have blocked this goal on a value that
was never reproducible by construction.

## 7. Operational rules carried forward

  * `${PIPESTATUS[0]}` is a BASHISM; this shell is zsh and it expands EMPTY.
    Capture exit codes as `cmd > log 2>&1; R=$?`.
  * zsh does NOT word-split unquoted parameters. Pass module names literally.
  * Stage files BEFORE `make hashes`, and do not modify tracked files while a
    gate is validating.
  * DO NOT RUN A GATE WHILE A DELEGATE IS RUNNING ONE. The budget is one heavy
    job; violating it produced five d9c flakes and four killed gates.
  * Commit only inside `if [ $R -eq 0 ]`, reading the gate's own recorded exit
    line, never a task-notification exit code.
