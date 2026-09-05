# Goal 0003 AC10 — second independent review

Read-only at `f274f497`. Verdict: **AC10 cannot be marked satisfied** — one
HIGH, two MEDIUM, one LOW. All confirmed and fixed.

## HIGH 1 — `del f` crashed with an absolute-path traceback, exit 1

The `del f` I added in `f274f497` runs after `for f in _records(b, "stg")`. If
no stg record ever binds `f`, it raises `UnboundLocalError`. Reproduced on a
document the spec itself blesses under R1.5 — magic, one header, one bare line:

    File "/Users/angerman/.../validate.py", line 133, in validate
        del f
    UnboundLocalError: cannot access local variable 'f'
    EXIT=1

**This reintroduced round 1's HIGH 2**: an absolute repository path in a
diagnostic, which is AC6's exact prohibition, plus a fail-open exit 1 instead
of 2. The reviewer's fuzzer confirmed it live — 47/50 crashes from a
record-free bundle.

Fixed by deleting the line. Verified: exit 2, zero traceback or path lines, and
the same fuzz seed now reports 0 crashes in 200 cases.

I added that line for tidiness, to avoid a loop variable leaking. It cost a
crash on a documented input shape. The lesson is not subtle: a change with no
test behind it is a change nobody checked, including a one-line one.

## MEDIUM 1 — the ref-sortedness check had no fixture, and I said it did

`f274f497`'s message claims "shuffled exports and refs ... Each is checked now,
with a fixture." The exports fixture landed. **The refs one never did**, and the
reviewer's mutation matrix found the branch dead: disabling it produced zero
failures. Line coverage showed the line executing — only mutation showed
nothing asserted on it.

That is the fifth false claim in a commit message across this session's two
goals. Fixture added.

## MEDIUM 2 — R5.1 checked that three keys exist, not what they hold

`form=banana reason=because source=nope` validated. So did three empty values.
R5.1 normatively names the reason `info-table-pointer-and-raw-closure-payload`
and R3.4 gives `source=<file>:<line>`; neither was enforced.

This is **not** covered by R5.1a. That bound is honest — the document carries a
`stg` digest and no forms, so no reader can re-derive that a module *ought* to
be refused. But a refusal's CONTENTS are information the document already
carries. Round 1's "well-formedness half is fixed" was half true. Now checked,
with two fixtures.

## LOW — the `fuzz` subcommand is not driven through `main`

`test_cli` calls `cli.fuzz()` directly, so round 1's HIGH 2 fix has no
regression test on that path. Verified by hand: exit 2, basename only.
Recorded, not yet closed.

## Cleared by measurement

R4.4's citations resolve exactly (`C4Rec-stg.txt:36/40/41`). Non-UTF-8,
directory and missing-file inputs all exit 2 with basenames at both call sites.
The citation check really resolves — injecting a nonexistent path fails
`test_spec_coverage`, and so does a spurious R4.1 row. Fuzz reach: 5000/5000
parse and reach `validate`, 4577 produce errors, 0 crashes. AC3 holds against a
second independently written bundle (`modules=Zeta,Yankee,Xray`,
non-alphabetical, with a REFUSE carrying all three fields): valid, exit 0.

One nit accepted: R4.4 says join binders appear "none elsewhere", which is
loose — `C4Rec-stg-initial.txt` also carries `JoinId`.
