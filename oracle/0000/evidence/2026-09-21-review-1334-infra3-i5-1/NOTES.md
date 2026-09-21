# I5-1 — the gating guard was scanning its own source

FACT. Parent `0cf0fb28` plus the new assertion, before this commit's
exclusion, fails `test_mention_only_in_the_guard_file_is_not_gated`:

`AssertionError: True is not false : the guard certified a class that appears only in its own source`

`Ran 1 test in 0.046s`, `FAILED (failures=1)`. Transcript: `parent-fail.txt`.
The nix dirty-tree warning is not part of that transcript.

FACT. After `gated_text` skips this file, the module's 4 tests pass.
Transcript: `fixed-pass.txt`. `OnlyInGuardCheck` occurs in this test and
nowhere else the scan reads.
