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
