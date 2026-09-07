<!-- SPDX-License-Identifier: Apache-2.0 -->
# A′ attack round — my claim was false

A fresh adversarial reviewer was tasked with defeating the three A′ instruments.
It did. **216/216 adapter tests green with a working binary encoding of the
document in the shipped tool**, via five independent triggers.

This is A′ step three run early, and it did exactly what it was for.

## The claim, retracted

I wrote:

> Together: no undeclared module loads, no unpinned argument exists, and every
> pinned argument's bytes are fixed on the frozen bundle. The remaining bound
> is inputs other than the frozen corpus bundle.

**Every clause of that is too strong.** The honest statement is the reviewer's:

> On the ten `(subcommand, argv)` tuples in `CLI-GOLDEN.json`, run with no
> trigger variable in the environment, the bytes on stdout and stderr and the
> exit status are fixed, and the set of repo files present in `sys.modules`
> *when the process finishes* is a subset of `PERMITTED_LOADS`. Nothing is
> established about any other argv (including other **values** of pinned
> options), any code path reached before `parse_args`, any effect that is not
> stdout/stderr/exit status, the contents of a permitted module, or a
> `sys.modules` entry the tool removed before exiting.

## F1 — CRITICAL, reproduced by me, now FIXED

`canonicalize` writes a binary sidecar beside its input. Default options,
frozen bundle — **inside my own stated bound**.

Reproduced independently, with the codec split across two callables in
`canonical.py` (the split `test_single_model`'s own docstring concedes it
cannot catch):

```
all five guards          Ran 34 tests   OK
payload written by them  1743 bytes, marker b'JW1\x00', document recoverable
```

The suite manufactured the evidence against itself: the golden's own
`canonicalize` invocation produced the payload.

**Fixed.** `test_no_subcommand_WRITES_A_FILE` copies the bundle into a
temporary directory, runs every subcommand against it, and digests the
directory before and after.

```
attack   ->  FAILED, appeared: ['bundle.txt.jw1']
clean    ->  OK
```

**My first repair was itself wrong**, and worth recording: it compared
`git status` before and after, which is blind to a payload that already
exists — the first run creates it, every later run sees no change. That is the
same "manufactures its own evidence" flaw the finding is about, one level up. I
caught it because the repair did not fail the attack it was written for.

## F2–F7 — confirmed by the reviewer, NOT yet fixed

| | severity | finding |
|---|---|---|
| F2 | CRITICAL | `main()` can dispatch on `sys.argv` **before** `argparse` is constructed. `jstg hash --wire` works while the parser honestly holds 7 subcommands and no `--wire`. Instrument 3 asks the parser; the parser is not the decider. |
| F3 | CRITICAL | The audit reads `sys.modules` *after* the audited code has run. One line — `sys.modules.pop(name)` — blinds it, and its own control still passes because `canonical.py` is still loaded. |
| F4 | HIGH | The golden covers option **tokens**, not **values**. `--seed 424242` is a trigger on the frozen bundle with `--seed` marked "byte-covered". |
| F5 | HIGH | `PERMITTED_LOADS` names files, so a codec **inside** `canonical.py` gives zero audit signal by construction. |
| F6 | MEDIUM | Environment-variable trigger; caught only if the variable happens to be set. |
| F7 | MEDIUM | A `test_`-named file is still the one place under `patches/ghc/` where product code gets no AST scrutiny. |

## What genuinely held, from the reviewer's own controls

- a payload on stdout/stderr for a pinned tuple → golden **catches** it
- a real new argparse option → surface instrument **catches** it
- a real 8th subparser → three guards catch it
- an undeclared module loaded, no tampering → audit **names the file**

Those are real gains over the syntactic-scan era. What fails is the
**observation point** (in-process, after the audited code had control) and the
**granularity** (file-level, so it cannot see inside a permitted module).

## Consequence for §11

The A′ instruments are better than what they replaced and are **not** a closed
set. This is evidence for the operator's decision, not against it: it is the
first R1.6 round in this project whose result was not predicted in advance, and
it produced a repair rather than another enumeration.

---

# F2 and F3 repaired

## F3 — observe imports as they happen

The audit read `sys.modules` **after** `runpy` returned, in the process the
audited code controls, so `sys.modules.pop(name)` blinded it in one line while
its own control still passed (`canonical.py` was still loaded).

It now installs `sys.addaudithook` and records each `import` event **as it
occurs**; nothing the tool does afterwards can un-record it. Module names are
resolved to files through the loader's `spec.origin` rather than a `__file__`
the module can rewrite.

```
attack: codec in a second module, popped from sys.modules after use
  ->  FAILED, "canonicalize": ["patches/ghc/jstg/test_jw1_wire.py"]
clean tree
  ->  Ran 4 tests  OK
```

Instrument note: the first version resolved `origin="built-in"` relative to the
cwd, which put every stdlib built-in "inside the repo" and failed all seven
subcommands. Non-absolute and non-path origins are now skipped.

## F2 — assert argparse is the sole dispatcher

Reading the parser's surface only means something if the parser is what
decides. A reviewer had `main()` read `sys.argv` and dispatch **before**
`ArgumentParser` was constructed, so the parser answered honestly and the test
passed while `jstg hash --wire` worked.

Two assertions now, static and runtime:

* `main()`'s AST must contain no `return` and no `sys.argv` read before the
  `parse_args` call;
* `jstg <token> …` for tokens off the surface (`wire`, `unwire`, `dump`,
  `encode`) must fail with **argparse's own** `invalid choice` at rc 2.

```
attack: dispatch on sys.argv before argparse
  parser still reports the honest seven, and `jstg wire …` returns rc=0
  ->  FAILED (failures=2): both the static and the runtime assertion
clean tree
  ->  Ran 5 tests  OK
```

## Still unfixed

**F5** — `PERMITTED_LOADS` names files, so a codec **inside** an already-permitted
module gives zero audit signal by construction. This is not a bug in the
instrument; it is its granularity. Only an AST scan looks inside, and that is
the enumeration game A′ exists to leave. Recorded as the honest limit.

**F7** — a `test_`-named file under `patches/ghc/` is excluded from
`_scanned_sources()`, so product code placed there gets no AST scrutiny.
Repairing it edits `test_single_model.py`, an established test, so it is filed
under decision **19** as **19d**.

**F4, F6** — option *values* and environment triggers, both recorded, both
outside what these three instruments claim after the retraction above.

## F6 — attempted, NOT closed, and the attempt is worth recording

I added `test_output_does_not_depend_on_the_ENVIRONMENT`: run each subcommand
twice, once with the inherited environment and once with a minimal one, and
require identical bytes. The intent was to detect env-sensitivity generally
rather than enumerate variable names.

Measured against the attack — an `if os.environ.get("JSTG_WIRE") == "1"` branch
in `cmd_hash`:

```
trigger UNSET (how the guards normally run)   ->  Ran 6 tests  OK      NOT caught
trigger SET                                   ->  FAILED (failures=2)  caught
```

**It does not close F6.** With the variable unset, both runs lack it and agree,
so the codec is invisible. The assertion is still worth keeping — a trigger
present in the ambient environment is now caught *deterministically*, where
before it depended on which golden happened to run — but the claim is narrower
than "F6 fixed", and F6 stays open.

The reason is structural and worth naming, because it is the same shape as F5:
detecting an environment-triggered path requires either **enumerating variable
names** — the game A′ exists to leave — or **reading the code**, which is the
AST scan. A behavioural instrument cannot see a branch nothing takes.

So of the attack round's seven findings: **F1, F2, F3 fixed and verified
against their attacks; F4, F5, F6, F7 open**, with F5 and F6 open for the same
structural reason and F7 filed as decision 19d.
