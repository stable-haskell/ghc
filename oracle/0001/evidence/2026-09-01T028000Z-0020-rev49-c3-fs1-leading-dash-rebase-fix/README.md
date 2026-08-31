<!-- SPDX-License-Identifier: Apache-2.0 -->
# FS1 leading-dash rebase fix (028000Z)

Bounded `_rebase_rel_path` preserve of `value.startswith("-")` (keep
explicit `("-","=-")`) so attached `-optP-include` is not rewritten to
`-optP../-include`. Authorized by 027000Z harvest review. No Nix launch;
025000Z not reused; AC6 false; no push.
