# 040000Z — Repository review gate (48 since review-346)

## OptP verification (FACT)

- `tests/provenance/test_optp_out_stable.py` byte-identical to HEAD and `870c296` (blob `521afd7d…`; cmp exit 0).
- Exact command: `python3 -m unittest tests.docs.test_progress_report tests.provenance.test_optp_out_stable -v`
- Clean worktree @ `084ffc0` and current tree: **identical** failure sets, exit **1**, Ran **67**, FAILED (failures=2).
- Failures present on clean HEAD — not introduced by uncommitted D9b files.
  - `test_goal_blocked_pin`: tracked `AUTHORIZED` at `380000Z-configure-wire`
  - `test_live_wrap_execs_helper_no_fwrite`: live helper `799e680d…` ≠ pin `de900dd4…`

Evidence: `optp-verification/`.

## Review gate verdict

See `review.json`. Gate **passed** (soft planning at 48/50). Launch / fix / retry / wire20 **false**.

**041000Z addendum:** RG48-P1-01 **remediated** (named `ignorePathsSrcHashCaptureExc :: SomeException -> IO ()`; open P1 = 0). See `addendum-041000Z-rg48-p1-closed.json` and `proposed-commit-tag-sequence.json` (commit 49 + `review-396`; not executed).
