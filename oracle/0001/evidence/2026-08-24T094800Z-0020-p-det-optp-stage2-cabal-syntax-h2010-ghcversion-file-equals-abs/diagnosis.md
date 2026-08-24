<!-- SPDX-License-Identifier: Apache-2.0 -->
# 094800Z ghcversion-file =/abs — diagnosis

Offline fix for 090500Z attached `-ghcversion-file=/abs` remainder join.

| Role | SHA-256 |
|------|---------|
| Base (090500Z wire helper) | `11071dc8…` |
| Proposed / live | `77d5aae8…` |

## Root cause

`absolutize_non_optp_path_args` split attached `-ghcversion-file=/nix/…/ghcversion.h`
into flag + remainder `=/nix/…`. Remainder was joined to exec_cwd →
`…/Cabal-syntax/=/nix/…/ghcversion.h`.

## Fix (revision 29)

In `abs_val`, if value starts with `=/`, strip leading `=` before using absolute path.
