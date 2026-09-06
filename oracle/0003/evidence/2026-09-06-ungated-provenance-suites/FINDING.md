# 47 tracked test modules fail, and no gate runs them

Found while closing AC10 round 9's M5, which observed that
`test_gate_covers_all_suites` claims "every unit-test suite in the repository"
while asserting only over `patches/ghc/`.

## Measured

    tracked tests/provenance/test_*.py      215
    named anywhere in the Makefile           97
    NOT named                               118
    of those 118, FAILING when run           47

Each of the 118 was run individually (`python3 -m unittest
tests.provenance.<module>`), not as a batch — a batch invocation silently
collapsed to one argument under zsh, which does not word-split unquoted
variables, and reported a single loader error instead of 118 results.

## They are real failures, not absent artifacts

Sampled `tests.provenance.test_optp_stage2_base_semantic`:

    FAIL: test_library_probe_false_without_x_no_implicit_prelude
          AssertionError: OptPOutStableError not raised
    FAIL: test_hashes
          AssertionError: '4dc4e509…' != 'de900dd4…'

An expected error that is not raised, and a pinned hash that no longer matches.

## Scope, and why this is not fixed here

The failing modules are `optp_stage2_*`, `d9c_*` and similar — Goal 0020's
in-progress `-optP` stage-2 work, whose implementation lives on other branches
(`agent/cursor/0020-p-det-optp-*` worktrees exist). Their pins were written
against a tree that master does not carry.

So there are two defects here and neither belongs to Goal 0003:

1. **47 tracked tests fail on master.** Whether that is expected for
   work-in-progress pins, or a real regression, is Goal 0020's question.
2. **No gate runs them**, so nobody would notice either way. `make check` names
   97 of 215 provenance modules explicitly, one target per module, which is why
   the other 118 were never noticed.

Adding them to `check` would turn the gate red for another goal's unfinished
work, so the M5 repair narrows the over-broad claim instead and records this.
The narrowed claim is still a real property: a new suite under `patches/ghc/`
cannot escape the gate.

Recorded for the operator. The question worth answering is whether those 47
should pass on master at all — if they should, this is a live regression nobody
was watching; if they should not, they belong behind a target that says so.
