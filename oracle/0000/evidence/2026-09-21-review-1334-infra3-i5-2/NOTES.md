# I5-2 — a vanished gcroots entry must not brick clean

FACT. Parent `597a4141`, before the `FileNotFoundError` handler, errors in
`test_vanished_auto_entry_is_skipped`:

`SystemExit: REFUSE: cannot stat gcroots auto entry …/auto/gone: [Errno 2] No such file or directory`

`Ran 1 test in 0.003s`, `FAILED (errors=1)`. Transcript: `parent-fail.txt`.

FACT. After catching `FileNotFoundError` and continuing, the module's 11
tests pass, including that one and `test_unreadable_auto_entry_fails_closed`
(any other `OSError` still refuses). Transcript: `fixed-pass.txt`.
