<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's check of the fourth population

Verified from the raw rows:

    draws                          30, all rc=0
    wall                           0.739 - 7.207s, median 1.597s
    preflight_subprocess_timeout   False on all 30
    make_alive                     True on all 30, one pid (76223), one generation
    nix_heavy                      True on all 30
    target during every draw       d9c-attribution-probe-check
    draws with a concurrent
      `nix eval` child             27 of 30, from draw 4 onward

So `make ready` really was running, really was in a nix-heavy target, and a
concurrent `nix eval` of the stimulus drv overlapped 27 of the 30 draws. The
contention is real and the null is a real null.

**A check of my own was wrong first.** I queried `make_ready_alive` and got
False on all 30, which looked like the population being invalid — the field is
`make_alive`. A `.get()` on a name that does not exist returns None and reads
as False, so a wrong key produces a confident, uniform, entirely fictional
column. That is the same wrong-target class this project keeps finding, and it
is the second time this session I have hit it in a delegate's data rather than
in code.

## The scoping the report volunteers, which is the important part

The 30 draws finished during `d9c-attribution-probe-check` — the target that
CONTAINS this test — and before `make ready` reached
`phase0-ac6-check-unsoundness-check` or `native-ghc-recipe`, which hold the
three serial 30-120s impure evals. So this population is "during make ready,
specifically during the d9c target with a live stimulus eval", NOT "during the
phase0 evals". The report says so itself rather than letting "during make
ready" stand unqualified, which is what makes the null worth having.

## Standing

    isolated                          0/30
    looping make adapter-tests        0/30
    looping nix eval + path-info      0/30
    during make ready (d9c target)    0/30
    combined                          0/120  -> bounds ~2.5%, not zero

The failure was observed once and has not reproduced in 120 draws. Both halves
of that are the finding. UNRESOLVED stands, and what remains untried is named:
overlap with phase0 and native-ghc-recipe, thirty full make ready runs scoring
the in-gate copy, and the host conditions of the original event.
