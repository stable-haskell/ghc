<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's review of the round-17 residuals work — HELD, not landed

Reviewed against source in `.worktrees/0003-r17-residuals` (parent
`338da982`; master is now `7c25c5f9`). **Not landed:** `make review-status` is
rc=2, 51 commits since `review-877`, "REVIEW REQUIRED: stop feature work".
This is a review record, not a completion record.

## The repair is structural, which was the requirement

The brief forbade adding `property`, `setattr` and `SimpleNamespace` to a list,
on the ground that extending an enumeration has failed seven consecutive
rounds. The delegate did not do that:

* `_class_exposed_fields` asks what a class EXPOSES — method names (a property
  is a method), assigned attributes, annotations, `__slots__`, and string
  constants that ARE field names, which is what a `setattr` loop must write.
* `_calls` catches any call whose KEYWORDS are the document fields, whatever
  the callee is named. That is the structural answer to `SimpleNamespace`
  rather than a seventh constructor name.

## Verified by replay, in the worktree

Each evasion appended to `view.py`, an already-declared module, so
`ADAPTER_MODULES` cannot help. This suite is pure AST and reads no `.cache/`,
so the worktree result is not weakened here — the gate will still be re-run in
MAIN before landing.

    baseline            rc=0
      mod_property      rc=1  KILLED
      mod_setattr       rc=0  *** SURVIVED ***
      mod_ns            rc=1  KILLED
      mod_tupleparse    rc=1  KILLED
    restored            rc=0

## The survival, characterised rather than reported

    setattr, field-name strings INSIDE the class      rc=1  KILLED
    setattr, strings hoisted to MODULE level          rc=0  SURVIVED
    module-level strings + params named as fields     rc=0  SURVIVED

`_class_exposed_fields` is scoped to the `ClassDef`. Hoisting the field-name
tuple one scope up puts it outside, and the class stops exposing anything the
scan recognises.

**This is the same move that defeated the BYTES predicate in round 17.** That
finding read: *"Hoisting the field table to MODULE level put it outside every
function body, so a per-callable walk saw `for k in SCHEMA` and no field names
at all."* It was closed at `338da982` by counting the module's own string
constants toward the callables in it. The class scan, written afterwards, has
the identical hole — and the cure is twenty lines away in the same file.

The class repaired at one instance, ninth consecutive occurrence, and this
time between two repairs made days apart for the same stated reason. The
delegate half-disclosed it: its bounds table notes that a `setattr` over a
VARIABLE holding the names is not caught. That disclosure is why this is a
bounded finding and not a false claim — but the repair is not complete, and it
must not land reading as though it were.

## What must happen before this lands

1. Extend the module-level string-constant treatment to `_class_exposed_fields`,
   exactly as `test_no_function_ENCODES_the_document_to_bytes` already does.
2. Re-run all four evasions plus the three `setattr` variants above, in the
   MAIN checkout, with a green baseline before AND after.
3. Re-run the delegate's own controls — a no-op that survives, a positive that
   is killed.

## Other bounds the delegate stated, recorded so they are not lost

* The mapping-constructor set (`make_dataclass`, `namedtuple`, `NamedTuple`,
  `TypedDict`, `NamedTupleMeta`, `type`) *"is still an enumeration. It is kept
  only for that form."*
* A second entry point bound without ever producing a Store Name —
  `setattr(sys.modules[...], "parse", ...)`, or `exec` — is not caught.
* The encoder predicate's bound is unchanged: a codec split across two
  callables evades it.
* `ADAPTER_MODULES` still catches new FILES only. That is its job.
* **Test modules remain excluded** (`test_*`), so a second model living in a
  test file is invisible to every scan here.
* On its own M3 control, the delegate's self-critique: it *"does not re-apply
  `_produces_bytes` to live files… a stub `_scanned_sources()` returning nine
  dummies containing those two names would satisfy the control without
  visiting product code; the production test's `len > 8` is the empty-set
  floor, not a contents pin."*
