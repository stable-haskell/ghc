<!-- SPDX-License-Identifier: Apache-2.0 -->
# R04 closed — the cap was checked after a call that blocks

`scripts/build_native_ghc.sh` supervises the bootstrap with an embedded Python
loop. It called `proc.stdout.readline()` **first**, which blocks, and examined
the deadline only afterwards. A child producing no output was therefore never
measured against the cap at all, so `make native-ghc` did not enforce the wall
bound it advertises. The exit branch could also `break` before the cap was
examined.

## Executably reproduced, and worse than "exceeded"

Running the shipped loop against a silent child under a 2-second cap:

    before repair:  child ran 30s, wrapper exited 0     (Ran 2 tests in 30.1s, FAILED)
    after repair:   killed at the cap, exited non-zero  (Ran 3 tests in  4.2s, OK)

It did not merely overrun. **It reported success.**

## The repair

The deadline is checked **first**, every iteration, and the read waits on a
`selectors` selector with a bounded timeout, so the loop wakes whether or not
the child says anything.

Raw `os.read` replaces `readline()`, because a trailing fragment with no newline
would block `readline()` past the deadline for the same reason the silent case
did. Fragments are buffered and split on newlines, and a pending fragment is
flushed at EOF and on the timeout path, so nothing is dropped.

## Coverage — three cases from the catalogued follow-up

* `test_a_silent_child_is_killed_at_the_cap` — negative control, red before,
  green after.
* `test_a_partial_line_without_a_newline_is_not_lost` — the follow-up names this
  case; asserts the fragment reaches the log.
* `test_a_talkative_child_still_streams_and_succeeds` — **positive control**,
  green in both directions, so the repair cannot be "always kill" or "never
  read output".

The test extracts and runs the **real** embedded block from the shipped script
rather than a copy, so it cannot drift from what ships. It builds no GHC and
needs no Nix.

## A fifth defect in the verification probe

The probe scanned **raw source text**, so after the repair it matched
`readline()` inside the repair's own explanatory comment and reported a line
number taken from prose. A probe that reads commentary is measuring the wrong
document. Comments are stripped before scanning now, and the predicate states
R04's property directly — *is the deadline examined before the loop can block* —
verified in both directions:

    original code  ->  REPRODUCES      blocking readline=87, cap-check=95, selector-based=False
    repaired code  ->  DOES NOT REPRO  blocking readline=None, selector-based=True
