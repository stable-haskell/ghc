# I5-6 — I4-1 transcripts re-captured

The originals under `…-i4-1/` are unchanged. They start with nix's
dirty-tree warning and `parent-fail.txt` names no commit.

These two files were taken while `HEAD` was `597a4141` and the worktree
was clean. Neither contains that warning.

- `parent-fail.txt` loads `88767fbe:scripts/run_spike_gates.py` inside the
  dev shell. Parent `CC` is `clang`. The child environment's `CC` is absent.
- `fixed-pass.txt` is the current test
  `test_spike_child_cc_matches_parent_and_frozen_toolchain`, which the
  `51df19f6` allowlist makes pass.
