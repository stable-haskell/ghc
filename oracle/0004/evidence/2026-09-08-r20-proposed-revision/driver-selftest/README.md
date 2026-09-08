<!-- SPDX-License-Identifier: Apache-2.0 -->
# Driver self-tests (offline, no repo tests, no heavy job)

Run from a directory holding a copy of `run_bounded.py` named `drv.py`:

    cp ../run_bounded.py drv.py
    python3 test_classify.py && python3 test_supervision_gate.py \
      && python3 test_census.py

These exercise pure decision logic only. They spawn no children, touch no
repository test, and need no approval.

* `test_classify_real.py` (6 cases) — **generates fixtures by running real
  `unittest` in-process** instead of hand-writing them. This exists because
  the hand-written suite below missed a HIGH: every `ok` fixture used the
  single-line form, which unittest emits only for a test with NO docstring.
  `GREEN_TEST` has one, so a clean pass classified as `ok-names-another-test`
  and sequences B and C could never return 0. Hand-written fixtures encode the
  author's belief about a format; generated ones encode the format. Prefer
  adding cases here.
* `test_classify.py` (17 cases) — the expected red must be the SHA-inequality
  assertion with two DIFFERING 64-hex digests and `(write=ok bytes=1)`. A
  missing `Launch.class` fails the same test at its `assertTrue` precondition
  and is rejected as `failed-wrong-assertion`. Skips are not passes;
  `FAILED (failures=1, errors=1)` is `other`; a truncated log is
  `no-single-test`.
* `test_supervision_gate.py` (4 cases) — the log is BYTE-IDENTICAL and
  perfect in all four; only `state=completed` is interpreted. A
  `completed-leftover` or `timeout-leftover` run is `unclean:*` regardless of
  how correct its log looks.
* `test_census.py` (8 cases) — no input maps a `ps` failure to EMPTY. rc 0
  with no pids, a malformed token, an unexpected rc, and a timeout are all
  UNKNOWN.

NOT covered here: `reap_group`, `HardDeadline` and the real-subprocess path
of `run_bounded`. Those need actual processes and signals, so their
correctness rests on review, not on these tests.
