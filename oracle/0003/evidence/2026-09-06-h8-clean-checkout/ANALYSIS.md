# H8 — `make check` is red on a clean checkout. Operator decision required.

> **CORRECTION, AC10 round 9.** This document framed the sentinel build
> products as THE clean-checkout blocker. There was a second, and I had not
> looked for it: `tests/foundation/test_oracle.py`'s
> `test_host_cache_override_is_rejected` asserted that a gitignored 170 MB
> build product exists before testing that the runner rejects it. Measured,
> that precondition was false — the runner rejects the PATH whether or not the
> file is there — so the assertion protected nothing and gated the test on
> machine state. Fixed; that suite now passes on a clean clone. The Option-C
> recommendation below would have left `make check` red anyway, which is what
> asserting a single cause without enumerating costs.

AC10 round 6, H8. Reproduced by the governor against `git archive HEAD`:

    sentinel  FAIL-CLOSED: disabled compile produced no [.../build/Sentinel.o]
              Ran 10 tests   FAILED (failures=1)   exit 1

`patches/ghc/sentinel/build/` is gitignored (`.gitignore:2:/build/`), so the
suite depends on machine-local GHC products. **Every "gate is green" statement
in this session, `READY_EXIT=0` included, holds on this machine and not on a
fresh clone or a CI runner.** That qualification was not stated when those
greens were reported; it is stated now.

This is NOT fixed, and the reason is not reluctance. Every option that closes it
changes something the project deliberately built, so it is a governor decision.
All three were TESTED, not reasoned about.

## Option A — have the gate build the products. TESTED, DOES NOT WORK.

`Sentinel.hs` IS tracked, and the pinned `$(ORACLE_GHC)` store path exists and
compiles it from scratch (`BUILD_EXIT=0`). So the products are reconstructible.
But `check_disabled` requires a product to lie between its source and the
recorded exit in time — deliberately, from the third AC10 review's finding R4,
because "a product stamped 1970 beside a fresh exit file passed". On a clean
checkout git stamps every file at checkout time, so a product built afterwards
POSTDATES the recorded exit:

    build/Sentinel.o        mtime=1788658341.109
    observed/disabled.exit  mtime=1788658242.000
    Sentinel.hs             mtime=1788658242.000

    FAIL-CLOSED: build products inconsistent with the recorded run:
      ['Sentinel.o(postdates recorded exit)']

The check is right and the option is unavailable. Rebuilding the full `disabled`
target instead would also REWRITE `observed/disabled.txt` and `disabled.exit`,
which are tracked evidence — the exact thing `scripts/run_spike_gates.py` exists
to prevent ("tracked results/out stay frozen").

## Option B — track the products. BARRED by an existing gate.

`Makefile:57 no-tracked-build-artifacts-check` fails if the index carries any
build-artifact class, naming "stray .o/.hi" explicitly. Committing
`Sentinel.o`/`Sentinel.hi` would turn one gate green by turning another red.

## Option C — change what the check verifies. NEEDS APPROVAL.

Either extend the mtime rule to admit a product rebuilt after checkout, or
verify a tracked product MANIFEST (name, size, sha256) instead of live
binaries. Both are defensible for frozen evidence — the tracked `disabled.txt`
is trusted the same way — but both weaken or redefine a check that three
previous review rounds tightened, and the standing rule puts test changes
behind explicit operator approval.

## Recommendation, for the operator to accept or reject

Option C via a tracked product manifest. It keeps the fail-closed property the
check was built for (an empty dump with no compile evidence is not a compile),
makes the evidence self-contained and reproducible from the repository, and
does not require a Nix realisation inside `make check`. The cost, stated
plainly: it verifies that the products existed and matched a recorded digest at
capture time, not that they exist now — which is what "frozen evidence" already
means for every other artifact in `observed/`.

Until this is settled, `make check` and `make ready` should be understood as
green *on a machine carrying the sentinel build products*, and not as a
statement about a clean clone.
