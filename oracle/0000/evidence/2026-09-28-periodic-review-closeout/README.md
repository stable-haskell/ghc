<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic review close-out — 2026-09-28

**Status:** record written. Feature integrations are frozen. The `review-*`
tag is not created here.
**Authority:** `coord/verdicts/OPERATOR-DECISION-REVIEW-CLOSE-NOW-2026-09-28.md`.
**Snapshot:** master `1f798b3d`. Last tag `review-1421`
(`714763ee`, 2026-09-22).
**Supersedes** the 2026-09-26 ledger at
`oracle/0000/evidence/2026-09-26-periodic-review-closeout/`, which predates
the numeric-clock stop and the H1 / RTS integrates.

The external audit is untrusted input. Dispositions below are the
operator-side verification reports
`coord/reviews/AUDIT-2026-09-23-VERIFY-*.md`.

## Scope

Commits since `review-1421`: 320 tree-wide at this snapshot
(`make review-status`). Module clocks: `jvm/rts` 58, `tests` 52,
`conformance` 39, `scripts` 37, `jvm/compiler` 32. The 2026-09-23 waiver
covers the event trigger only. Numeric stops are not waivable. Wave 2
stays behind the next tag.

## Live clocks (quoted)

```
REVIEW REQUIRED: tree-wide 320 >= 200 (ADR 0014)
REVIEW REQUIRED: module jvm/rts 58 >= 50 (ADR 0014)
REVIEW REQUIRED: module tests 52 >= 50 (ADR 0014)
REVIEW REQUIRED: stop feature work
last review tag: review-1421
review-stop waiver ACTIVE (...OPERATOR-DECISION-REVIEW-IN-PARALLEL-2026-09-23.md)
make: *** [review-status] Error 1
```

The decision text recorded 310 / `jvm/rts` 56 on this same tip. The live
command above is the reading used here. `tests` is also past 50.

## ByteArrayCorpusProbe

The class has `main` and was compiled by `make jvm`, and no check-reachable
recipe named it. It does not duplicate `SelfCheck`. It is the unit-test
mirror of the bytearray LEWidths / Compare / Char fingerprints.

It now runs from `rts-iface-check`, which `check` reaches. Quoted:

```
leWidths=105799952348839391 expected=105799952348839391 OK
compare=12 expected=12 OK
char=131596551 expected=131596551 OK
BYTEARRAY-CORPUS-PROBE: GREEN
PROBE_EXIT:0
```

`test_every_jvm_test_entry_is_named_by_a_makefile_target`: `Ran 1 test` / `OK`.

## Audit dispositions

Severity in the table is the verifier's, not the audit's, when they differ.

| ID | Verifier | Disposition | Owner |
|---|---|---|---|
| C4 | RTS-CORE | REFUTED as a crash. Loud exit 4. | — |
| C4b | RTS-CORE | REFUTED as a defect. Java exceptions are not Haskell exceptions. | — |
| C9 | RTS-CORE | CONFIRMED retained references. REFUTED as a catastrophic leak. | open, no code WP |
| C9b | RTS-CORE | CONFIRMED. Pinned bytearray native view goes stale (MM-5). HIGH. Unfixed. | W1.15 storage note is for the operator; no atomics code until accepted |
| C9c | RTS-CORE | CONFIRMED overflow in the bounds check. REFUTED as a memory-safety bug (MM-12, LOW). | — |
| C2 | RTS-CONC | Audit mechanism REFUTED. A different torn read is CONFIRMED, verifier MEDIUM, latent when written. | open; STM is now on the shipped path via W1.4, so the latency claim needs a fresh read |
| C3 | RTS-CONC | CONFIRMED inbox FIFO inversion. Lost-wakeup impact only PLAUSIBLE. | `R-6-fifo-recut` (parent `8ecec25c` is DNI; not started) |
| C3b | RTS-CONC | Audit wording mostly REFUTED. A `throwTo` race is CONFIRMED, HIGH once `killThread#` is wired. | no live WP |
| STM ABBA | RTS-CONC | CONFIRMED new finding. HIGH once STM is reachable. | no live WP (W1.18 is `catchSTM#` only, and that tip is DNI) |
| C5 | COMPILER | CONFIRMED clean refusal, not a miscompile. HIGH as a coverage gap. | no live WP |
| NEW-1 | COMPILER | CONFIRMED. Mutually recursive fun-values always refused. HIGH coverage. | no live WP |
| C6 | COMPILER | CONFIRMED on hand-written JSTG. Unreachable from pinned GHC. LOW. | — |
| C10 | COMPILER | REFUTED. | — |
| C-V6.1 | COMPILER | CONFIRMED, mitigated on the `ghc_jvm.py` path. LOW-MEDIUM. | — |
| NEW-2 | COMPILER | CONFIRMED. Reader skips V6.5. LOW. | — |
| C1 | LINKER | CONFIRMED. Verifier MEDIUM (tampered JAR / malformed JSTG). | no live WP |
| C7 | LINKER | CONFIRMED, impact overstated. LOW. | — |
| C8 | LINKER | CONFIRMED at the linker. Compiler-level risk REFUTED. LOW. | — |
| FE-06 | LINKER | REFUTED. | — |
| FE-07 | LINKER | REFUTED for depth. Regex cost CONFIRMED, info. | — |
| FE-08 | LINKER | CONFIRMED. LOW. | — |
| G1 | GOVERNANCE | CONFIRMED. The review was overdue. This close-out is the response. | this record |
| G2 | GOVERNANCE | TRUE WHEN WRITTEN, stale after the hash-refresh batches. Process breach, repaired at integrate tips including `1f798b3d`. | governor, at each integrate |
| G3 | GOVERNANCE | PARTLY CONFIRMED. Floor cut before authorization, later ratified. Recorded as Goal 0005 revision 5. Do not restore 26. | closed by the operator decision |
| G4 | GOVERNANCE | CONFIRMED designed behaviour. Fallback markers stay until W0.3j. | W0.3j |

No audit finding remains at the verifier's CRITICAL. Open HIGH rows are
C9b, C3, C3b, the STM ABBA deadlock, C5, and NEW-1.

## Verdicts since review-1421

143 verdict files under `coord/verdicts/` have a filesystem mtime on or
after 2026-09-22. The list is `VERDICTS-SINCE-REVIEW-1421.txt` in this
directory. That is an inventory of the files, not a second verdict.

## Process breaches

1. Integrations without a verdict. W1.14-r2 and GOV-CM
   (`coord/verdicts/POSTHOC-W1.14-GOVCM-d026d413.md`). H0 and the check
   fixes at `1cc0356b` (`coord/verdicts/POSTHOC-H0-and-checkfixes-1cc0356b.md`),
   the third occurrence.
2. A READY tip moved under review. `aa9209c8` became `49ed9cf4` before the
   verdict. The reviewer retargeted. The later fix tip `3c799edc` was
   verdicted INTEGRATE and is on master as `5ab65393`. The rule stands:
   freeze a tip once READY.
3. Frozen author dates. 181 commits in `review-1421..1f798b3d` still carry
   author date `2026-09-21T20:09:19+09:00` (PG-10). History was not
   rewritten. Commits made on 2026-09-27 by the governor carry real author
   dates. Cherry-picks keep the original author date and a later committer
   date.
4. MANIFEST drift. Eleven integrations skipped the hash refresh (G2). Later
   integrate tips refresh `MANIFEST.json` / `SHA256SUMS`. `1f798b3d` is
   such a refresh.

## Resource state (quoted)

```
physical memory: 32.0 GiB
filesystem total: 3.6 TiB
filesystem used:  2.3 TiB
filesystem free:  1.3 TiB
default agent cap: 2 writers + 1 read-only reviewer
default heavy jobs: 1
soft/hard memory incidents: 70% / 88% of physical memory
make resources EXIT:0
```

## Foundation tests after the probe gate

Quoted on `9a1014ef`, inside `nix develop --offline`:

```
FAIL: test_live_review_status_exits_zero_under_waiver
AssertionError: 1 != 0 : REVIEW REQUIRED: tree-wide 322 >= 200 (ADR 0014)
REVIEW REQUIRED: module jvm/rts 58 >= 50 (ADR 0014)
REVIEW REQUIRED: module tests 52 >= 50 (ADR 0014)
REVIEW REQUIRED: stop feature work
Ran 289 tests in 407.637s
FAILED (failures=1)
```

The tree-wide count moved from 320 to 322 because this close-out and its
hash refresh are two commits after `1f798b3d`. The only failure is the
clock. `ByteArrayCorpusProbe` is no longer in the failure list. The spike
`CC` test in this run printed `ok`.

`make check` still stops at `foundation-tests` because of that one
failure, so it does not exercise the later leaves. `check-report` is the
no-fail-fast pass.

## check-report on c54e52f7

Quoted, `nix develop --offline`, wall about 4873 s, exit 2:

```
check-report: 32/36 passed, 4 failed
  foundation-tests                             FAIL (rc=2)
  e2e                                          FAIL (rc=2)
  primops-check                                FAIL (rc=2)
  nix-gate-path-check                          FAIL (rc=2)
```

Every other leaf in `CHECKS` passed, including `rts-iface-check`
(the probe) and `goal0005-tests`.

`foundation-tests` is the clock, quoted above.
`nix-gate-path-check` is the four fallback markers, quoted in the run.
They were not deleted.

`e2e` had four failures. Three driver-diagnostic tests copied
`ghc_jvm.py` into a temp root without `build_root_guard.py`, so import
exited 1 before the planted exit (3, 6, or 4). The copies now include
that module, and the temp root is a git repo so the guard can decide
isolation. `test_every_self_check_passes` still expected 161 lines.
`SelfCheck` on the integrated jars prints 194 lines, all `ok `, exit 0,
and still contains every phrase that test names. The constant is now 194.
That is the count after W1.20's 161 plus the later RTS checks, not a
dropped assertion.

`primops-check` failed `382 != 367`. `IMPLEMENTED_COUNT` and
`implemented-names.txt` were already 382 (W1.4 Spec-union, `ad54d300`).
The test's first assertion against the generator passed. The leftover
literal 367 is now 382, matching the generator and the file.

A second `check-report` after those repairs is the confirmation. The
clock and the Nix markers stay red.

## Gates still open

Four `W0.3-NIX-OFFLINE-FALLBACK-*.txt` markers sit under `.build`
(rts, compiler, rts-test, compiler-test). `nix-gate-path-check` stays
red while they exist. That is G4 / W0.3j. The markers were not deleted.
`make ready` also runs `review-status`, which stays red until the tag.

The clock test stays red until the operator's tag. This close-out does
not weaken it.
