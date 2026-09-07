<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC10 round 19 — NOT SATISFIED, two HIGHs, both repaired

Fresh independent reviewer, no authorship, working tree (freeze item 7). Run
against the **stated** bound of Invalidating revision 1, with the rule that
landing in an already-declared uncovered dimension scores BOUND and does not
count.

It found two HIGHs, and both are exactly the kind the revision was supposed to
make impossible: **coverage the revision claims and the code does not deliver**.

## HIGH 1 — the file instrument watched a directory the process did not run in

`test_no_subcommand_WRITES_A_FILE` copied the bundle into a temp `box`, then
ran each subcommand with **`cwd=str(HERE)`** while digesting only `box`.
Verified against source: line 26 runs in `HERE`, line 27 digests `box`.

So a payload written to CWD, `/tmp`, `$HOME` or any absolute path was invisible,
while the revision claimed "no file created or changed in an isolated run
directory". The reviewer notes this is also the most plausible
**non-adversarial** slip of any evasion found so far — writing a scratch or
cache file is ordinary — which under the threat model makes it HIGH, not a
bound.

**Repaired at the channel, not the directory.** The import audit now records
every path opened for **writing**, wherever it points, via the `open` audit
event's mode. Measured:

```
write to /tmp/jstg_leak_probe.bin   ->  CAUGHT
write to bundle.txt.jw1             ->  CAUGHT
write to leak_in_cwd.bin            ->  CAUGHT
clean tree                          ->  OK
```

## HIGH 2 — "argparse is the sole dispatcher" guaranteed much less than it said

`test_ARGPARSE_is_the_sole_dispatcher` walked only **`main()`'s AST subtree**
and probed four tokens. Factoring the pre-argparse dispatch into a **helper**
that reads `sys.argv` there defeated both halves: `main` then references only
its own `argv` parameter. The reviewer demonstrated it end-to-end with a working
3879-byte codec behind a hidden `brine` subcommand, round-tripping the frozen
bundle exactly, all five instruments green.

**Repaired with a module-wide invariant.** `cli.py` has no legitimate use of
`sys.argv` at all — argparse reads it internally when `argv is None` — so the
assertion is now over the whole module, and a helper has nowhere to stand. The
runtime probe also sweeps fourteen tokens rather than four, including `brine`.

```
helper dispatch on 'brine'  ->  FAILED, both the static and the runtime half
clean tree                  ->  OK
```

## What the reviewer confirmed still holds

F3 (`sys.modules.pop` blinding) "genuinely holds", including the exec-hardened
version. The golden's stdout/stderr/exit-status pins, its vacuity, drift,
env-invariance and option-coverage controls; the audit's spec.origin
resolution; the surface pin reading `sub.choices` so a `metavar=` cannot hide a
subcommand — all verified as documented.

## The lesson, which is the same one twice

Both HIGHs are instruments that **observe the wrong thing while claiming to
observe the right one**: a directory that is not the run directory, an AST
subtree that is not the dispatch path. Neither was an enumeration failure —
they were scope failures, and scope is exactly what a "stated coverage" claim
is supposed to make checkable.

That is the revision working as designed. It declared its coverage, and a
reviewer could therefore test the declaration rather than the code's mood.
