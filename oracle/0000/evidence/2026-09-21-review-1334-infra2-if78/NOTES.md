# IF-7 / IF-8 — spike gate sanitisation observed in a child; parent-fail re-captured

- Parent commit for `scripts/run_spike_gates.py`: `912bb5c900049146fb0a48d739c79d637a36f67e`
  (tip of this branch immediately before the IN-2 cherry-pick `9c397b4a`).
- Parent-fail: verbatim `python3 tests/foundation/test_run_spike_gates.py …` against
  that file content (AttributeError: no `spike_env`).
- Fixed: `spike_env` builds a sanitized dict; test poisons `GITHUB_TOKEN` /
  `SSH_AUTH_SOCK` and asserts a real child process does not see them.
