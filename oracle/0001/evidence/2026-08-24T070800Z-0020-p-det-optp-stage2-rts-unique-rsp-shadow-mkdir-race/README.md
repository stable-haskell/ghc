<!-- SPDX-License-Identifier: Apache-2.0 -->
# 070800Z unique_rsp_path / cleanup_created shadow race

Bounded non-heavy diagnosis and fix after 063400Z host:rts `FileExistsError`.

| Field | Value |
|-------|--------|
| Base (frozen) | `2c780da1…` (`base_optp_out_stable.py`) |
| Live / proposed | `e7282a3d…` |
| Sandbox inode | not preserved — production object type **unknown** |
| Verified | empty-shadow `rmdir` in `cleanup_created` races `unique_rsp_path` |
| Fix | no shadow rmdir + mkdir/mkstemp retry; non-dir fail closed |

See `diagnosis.md`, `measurements.json`. No heavy build.
