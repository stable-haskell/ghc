<!-- SPDX-License-Identifier: Apache-2.0 -->
# Aborted preflight (not a capture realization)

Operator terminated supervisor PID 77260 and nix PID 77261 at ~9m wall
after discovering forbidden `Co-authored-by: Cursor <cursoragent@cursor.com>`
on unpushed tip `77b7511`. Exit 143 (SIGTERM). No out-link created.

## FACT

| Field | Value |
|-------|-------|
| Aborted commit (bad tip) | `77b7511e507b51b28444b1b8d9e91199ac7d3339` |
| Corrected tip | `10baaaaae432986dfb7bf8e69669c06a68d3cb79` (same tree, trailer removed) |
| drv (aborted attempt) | `d609zj7n3glzwjs8lr9436j93mcnmhk8-ghc-jvm-native-oracle-9.14` |
| Supervisor PID | 77260 (terminated) |
| nix build PID | 77261 (terminated) |
| Wall before kill | ~533s (~9m operator report) |
| Stage reached | stage1 `ghc-9.14` build (pre-stage2) |
| Out-link | absent (`.cache/native-ghc-capture-base` not produced) |
| Descendants at check | none |

## Classification

**Aborted preflight** — policy violation on commit metadata; not counted as
base capture realization. Prior incomplete outs (`0c76rq9`, `m75zq7di`, `hr4ymp0`,
`izarymsg`) unchanged. DX1 untracked evidence preserved.

## Logs (partial, pre-termination)

- `nix-build.aborted-preflight.log` — stage1 through ghc-9.14 build start
- `wrapper.log` — heartbeats only (no done line)

Restart supervised capture only from corrected tip `10baaaa`.
