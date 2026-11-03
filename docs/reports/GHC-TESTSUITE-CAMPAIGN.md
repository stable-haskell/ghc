# GHC Testsuite Campaign (Phase 27)

Generated: 2026-11-03 by `scripts/run_upstream_testsuite_campaign.py`.

Upstream source: `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests`.

Schema: 1; declaration denominator 563 (562 live declarations across 6 suites; the remaining 1 is the commented-out codeGen `#test('T7319'...)` line).

Every suite ran through the warm-JVM batch driver (`UpstreamTestsuiteBatchDriver`): boot documents parsed and boot closures compiled once, then per-test frontend + single-module compile + `ghcjvm.rts.Main --profile native` execution with per-test timeouts (25s frontend, 25s runtime, 3 workers).

Command-line `extra_run_opts(...)` entries are recorded in each declaration entry's `extra_run_opts` field and are not passed to `ghcjvm.rts.Main` in Phase 27's direct `Main` harness: the harness runs the compiled `program.jar` entry with no extra RTS/test-runner arguments, so `PASS`/`FAIL` records with a non-empty `extra_run_opts` field carry that caveat in their `detail`.

## Environment

Compatibility profile per `INV-COMP-003`:

- GHC source profile: `GHC 9.14.1`
- JSTG ABI: `jstg-2.2-draft`
- RTS ABI: `ghc-jvm-rts-0.4-draft`
- JVM version: `25.0.3 (Eclipse Adoptium OpenJDK 64-Bit Server VM)`
- machine model: `darwin64-aarch64`
- platform profile: `native`

## Totals

| verdict | count |
| --- | --- |
| PASS | 323 |
| FAIL:ADMISSION | 82 |
| FAIL:FRONTEND | 3 |
| FAIL:OUTPUT_MISMATCH | 22 |
| FAIL:RUNTIME | 36 |
| SKIPPED:FOREIGN_C_OR_CMM_BUILD | 69 |
| SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE | 24 |
| SKIPPED:NON_BOOT_PACKAGE | 3 |

## Per-suite results

| suite | declarations | live | pass | fail | skipped |
| --- | --- | --- | --- | --- | --- |
| codeGen/should_run | 175 | 174 | 118 | 36 | 20 |
| primops/should_run | 53 | 53 | 46 | 7 | 0 |
| numeric/should_run | 69 | 69 | 48 | 18 | 3 |
| concurrent/should_run | 102 | 102 | 47 | 37 | 18 |
| ffi/should_run | 74 | 74 | 2 | 21 | 51 |
| simplCore/should_run | 90 | 90 | 62 | 24 | 4 |

## Verdict legend

- `PASS`: expected exit code and stdout (plus stderr when a `.stderr` oracle exists) match after trailing-newline / `\r\n` normalization.
- `FAIL:FRONTEND`: `ghc-jvm-frontend` exited nonzero for a reason other than a missing non-boot package/module.
- `FAIL:ADMISSION`: reachable refused binding/primop (RTS exit 3) or a test-document parse/admission refusal.
- `FAIL:CODEGEN`: `Main.compileModule` raised `Codegen.Failure` (or a batch jar write failed).
- `FAIL:OUTPUT_MISMATCH`: exit code matched but stdout (or `.stderr`) differs from the oracle.
- `FAIL:RUNTIME`: unexpected exit code (1, 4, 5) or timeout (a single 25s attempt per invocation; no retry).
- `SKIPPED:*`: pre-execution `all.T` rules (foreign C/Cmm build, harness condition/multi-file, non-boot `-package`) or a frontend failure naming a missing non-boot module.

## Reproduce

```
python3 scripts/run_upstream_testsuite_campaign.py --run-campaign --write
python3 scripts/run_upstream_testsuite_campaign.py --check
```
