# I2-14 — behavioral predecessor of the non-symlink case

The earlier predecessor failure was trivial: five tests failed only because
`scripts/cache_gcroots.py` did not exist. The symlink-inside and
symlinked-subdir cases are already on this branch.

FACT. Parent implementation `acebed8e:scripts/cache_gcroots.py` (the module
exists; a non-symlink still goes through `os.readlink`) against the current
`test_nonsymlink_auto_entry_is_skipped_and_clean_continues`:

`AssertionError: 2 != 0 : REFUSE: cannot readlink .../auto/stray: [Errno 22] Invalid argument`

`Ran 1 test in 0.063s`, `FAILED (failures=1)`. Transcript: `parent-fail.txt`.
The current test fails because clean refuses, which is the behaviour, not a
missing import.

The expected outcome of `test_nonsymlink_auto_entry_is_skipped_and_clean_continues`
was inverted on purpose (I4-9). The predecessor refuses (exit 2, victim left
in place). The test on this branch expects exit 0, a skip warning, and the
disposable directory deleted. A green result is that specified skip, not the
old fail-closed outcome.
