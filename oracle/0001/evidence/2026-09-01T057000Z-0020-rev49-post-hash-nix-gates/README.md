# 057000Z post-hash Nix gates

After staging the Goal 0020 corrective slice (049–056500, evaluator,
two new tests, tracked edits) and regenerating `MANIFEST.json` /
`SHA256SUMS`, bytes changed. Exact bounded commands:

- `timeout 1200 nix develop -c make check` → `CHECK_EXIT=0`
- `timeout 1200 nix develop -c make ready` → `READY_EXIT=0`

Numeric exits via `$?` after each unpiped `timeout` command. D9c
output was not hidden. Raw 047 and the frozen 054 ready log
(`a0704724…`) were not edited. e0b8f9 remains PREMATURE evidence.
Not AC6. No `nix build`, same-drv `--check`, second realization, or push.
