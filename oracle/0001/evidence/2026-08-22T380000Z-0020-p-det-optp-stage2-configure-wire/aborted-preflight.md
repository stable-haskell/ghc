<!-- SPDX-License-Identifier: Apache-2.0 -->
# Aborted preflight (not a realization)

Operator terminated supervisor PID 28206 and nix PID 28209 at ~33s wall
after discovering forbidden `Co-authored-by: Cursor <cursoragent@cursor.com>`
on unpushed tip `ac7d28c`. Exit 143 (SIGTERM). No out-link created.

## FACT

| Field | Value |
|-------|-------|
| Aborted commit (bad tip) | `ac7d28cb9bca3b991857b670d961cb472c11bd9a` |
| Corrected tip | `6f81484b4514c4b06a8353eecfdaa52433ea0352` (same tree, trailer removed) |
| drv (aborted attempt) | `zw70mjmvb66g87qq11jyp8xkilvz0ywb-ghc-jvm-native-oracle-9.14` |
| Supervisor PID | 28206 (terminated) |
| nix build PID | 28209 (terminated) |
| Wall before kill | ~33s |
| Stage reached | stage1 cabal config write (pre-compile) |
| Out-link | absent (`.cache/native-ghc-p-det-optp-stage2-configure` not produced) |
| Descendants at check | none |

## Classification

**Aborted preflight** — policy violation on commit metadata; not counted as
first realization success or failure. Incomplete out `izarymsg` unchanged.
DX1 untracked evidence preserved.

## Logs (partial, pre-termination)

- `nix-build.log` — truncated stage1 start
- `wrapper.log` — start line only (no done line)

Restart supervised first realization only from corrected tip `6f81484`.
