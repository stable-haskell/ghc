<!-- SPDX-License-Identifier: Apache-2.0 -->
# 120500Z standing-auth wire 12 — valid supervision; 103500Z unevaluated

| Field | Value |
|-------|--------|
| Parent | `50be060` + docs/`9683319` after annotated `review-296` |
| Helper | `a8dcd96f…` (103500Z) |
| Drv | `y1rarskz29hr0yqrxw97ry4m7sy97a6l-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `3zm5xh74snmz7k1l092cnwm2kdb8k8gr-ghc-jvm-native-oracle-9.14` |
| Wall | 832.7s |
| Exit | 1 |

## Supervision (FACT) — valid

| Check | Observed |
|-------|----------|
| Launch | `foreground_cursor_task` (no `nohup` / shell `&`) |
| Supervisor | 47669 alive through footer |
| Nix child | 47671; PPID = 47669 |
| Heartbeats | 60s … 780s |
| `done exit=` footer | present (`exit=1`) |
| `launch-verification.json` | script-written; complete-mode audit `ok` |

## Outcome (FACT)

| Gate | Result |
|------|--------|
| Cabal-syntax | **Completed** (twice in log) |
| host:libffi-clib | **Failed** — `ar: …/prep_cif.o: No such file or directory` after deprecated `ffi_java_*` warnings treated as errors |
| hpc-bin / `app/Main.hs` | **Not reached** |
| 103500Z production evaluation | **unevaluated** |

Same premature `libffi-clib` class as the wire-11 orphan diagnostic; this attempt
is a **valid supervised** observation of that failure, not an infrastructure breach.
