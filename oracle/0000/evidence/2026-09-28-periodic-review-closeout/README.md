<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic review close-out — 2026-09-28

**Status:** record corrected under `FIX-THEN-TAG`
(`coord/verdicts/PERIODIC-REVIEW-CLOSEOUT-15e57cc6.md`). The tag is
`review-1751`, on the hash-refresh commit that follows this record.
`1751` is `git rev-list --count` of that commit.
**Authority:** that verdict, and
`coord/verdicts/OPERATOR-DECISION-REVIEW-CLOSE-NOW-2026-09-28.md`.
**Reviewed tip:** `c54e52f7`. Code repairs already on master after that
tip: `237a5ff5` (e2e driver copies, SelfCheck line count 194, primop
name count 382) and hash refresh `c04b8352`. This file is the record
correction. It does not create the tag.
**Last tag:** `review-1421` (`714763ee`, 2026-09-22).
**Module-clock baseline:** `7a012aa4` (`WAVE0-CLOSE-7a012aa4.md`).
Tree-wide counts are `review-1421..HEAD`. Module counts are
`7a012aa4..HEAD`. They are not the same interval.

The 2026-09-26 directory
`oracle/0000/evidence/2026-09-26-periodic-review-closeout/` is
untracked. It is not part of this record and is not cited as evidence.

The external audit is untrusted input. Dispositions below follow the
operator-side verification reports and the verdicts that closed them.

## Live clocks

Quoted from `make review-status` on master after `c04b8352` (exit 2):

```
REVIEW REQUIRED: tree-wide 326 >= 200 (ADR 0014)
REVIEW REQUIRED: module jvm/rts 58 >= 50 (ADR 0014)
REVIEW REQUIRED: module tests 53 >= 50 (ADR 0014)
REVIEW REQUIRED: stop feature work
last review tag: review-1421
commits since review (tree-wide): 326
module clock baseline: 7a012aa4
module jvm/rts: 58 commits
module jvm/compiler: 32 commits
module frontend: 0 commits
module jstg2: 1 commits
module primops: 11 commits
module conformance: 39 commits
module scripts: 37 commits
module tests: 53 commits
```

The 2026-09-23 waiver covers the event trigger only. Numeric stops are
not waivable. `tests` moved from 52 to 53, and `primops` from 10 to 11,
because the gate-count repairs touched those trees.

## ByteArrayCorpusProbe

The class `main` is named by `rts-iface-check`, which `check` reaches.
Direct run on the integrated jars:

```
BYTEARRAY-CORPUS-PROBE: GREEN
PROBE_EXIT:0
```

`rts-iface-check` passed in the `check-report` quoted below.

## Audit dispositions

Severity is the verifier's. "Fixed" means the commit is an ancestor of
master. Only C3 stays open.

| ID | Was | Disposition | Commit on master | Verdict |
|---|---|---|---|---|
| C4 | RTS-CORE | REFUTED as a crash. Loud exit 4. | — | — |
| C4b | RTS-CORE | REFUTED as a defect. | — | — |
| C9 | RTS-CORE | FIXED. Retained references. | `e8d97a97` | `R-8-R-11-FIX2-af37a5d6.md` |
| C9b / MM-5 | RTS-CORE | FIXED. Pinned view follows Haskell writes. | `78b8f470`, `8f354177` | same |
| C9c / MM-12 | RTS-CORE | FIXED. Overflow-safe bounds. | `e8d97a97` | same |
| C2 | RTS-CONC | FIXED. Torn read (R-5). Verifier MEDIUM. | `56b859d1` | `R-4-R-5-56b859d1.md` |
| C3 | RTS-CONC | OPEN. Inbox FIFO. Verifier MEDIUM, not HIGH. | — | owner R-6 re-cut; tip `8ecec25c` is DNI. Blockers MG-1, MG-3, MG-4 |
| C3b | RTS-CONC | FIXED. throwTo non-owner path. | W1.6 batch `fcc81bd3`, `84576080`, `a3efadb7`, `d5e6e437` | `W1.6-TF1-3c5f9ba9.md` |
| STM ABBA | RTS-CONC | FIXED. Unique `lockOrderId` (R-4). | `56b859d1` | `R-4-R-5-56b859d1.md` |
| C5 | COMPILER | FIXED. Mixed rec let (R-1). | `fd0437be` | `R-1-R-2-fix-56f62880.md` |
| NEW-1 | COMPILER | FIXED. Mutual fun-values (R-2). | `1ba1e9f0` | same |
| C6 | COMPILER | FIXED. Hand-written JSTG (R-10). | `b8f44149` | `R-9-R-10-fix-787b6033.md` |
| C10 | COMPILER | REFUTED. | — | — |
| C-V6.1 | COMPILER | FIXED (R-10). | `b8f44149` | same |
| NEW-2 | COMPILER | FIXED. Reader V6.5 (R-10). | `b8f44149` | same |
| C1 | LINKER | FIXED (R-9). | `dd6e1985` | `R-9-R-10-fix-787b6033.md` |
| C7 | LINKER | FIXED (R-9). | `dd6e1985` | same |
| C8 | LINKER | FIXED (R-9). | `dd6e1985` | same |
| FE-06 | LINKER | REFUTED. | — | — |
| FE-07 | LINKER | REFUTED for depth. Regex cost is informational. | — | — |
| FE-08 | LINKER | FIXED (R-9). | `dd6e1985` | same |
| G1 | GOVERNANCE | This close-out is the response. The tag is still the operator's. | this record | — |
| G2 | GOVERNANCE | Process breach, repaired at later hash commits. See breaches. | — | — |
| G3 | GOVERNANCE | Floor cut ratified as Goal 0005 revision 5. Do not restore 26. | — | operator decision |
| G4 | GOVERNANCE | Fallback markers are designed until W0.3j. They are present again. Owner W0.3j. | — | — |

No audit row remains at the verifier's CRITICAL. The only open audit row
is C3, verifier MEDIUM.

## R-1..R-11

| ID | Disposition | On master | Verdict | Residual |
|---|---|---|---|---|
| R-1 | FIXED | `fd0437be` | `R-1-R-2-fix-56f62880.md` INTEGRATE | — |
| R-2 | FIXED | `1ba1e9f0` | same | — |
| R-3 | FIXED | W1.6 batch above | `W1.6-TF1-3c5f9ba9.md` INTEGRATE | — |
| R-4 | FIXED | `56b859d1` | `R-4-R-5-56b859d1.md` INTEGRATE | — |
| R-5 | FIXED | `56b859d1` | same | — |
| R-6 | OPEN | tip `8ecec25c` is not on master | `R-7-R-6-recut-8ecec25c.md` split, R-6 DNI | MG-1, MG-3, MG-4. Owner: R-6 re-cut |
| R-7 | FIXED | `6d20e088` | same verdict, R-7 INTEGRATE | MF-7 owned by W1.7-blackhole (tip `4bcee1bb` is DNI) |
| R-8 | FIXED | `ecd4656c`, `dae8c65a` | `R-8-R-11-FIX2-af37a5d6.md` INTEGRATE | R8-04 OOM row stays `"tested": false` (TB-6). Not a silent close |
| R-9 | FIXED | `dd6e1985` | `R-9-R-10-fix-787b6033.md` INTEGRATE | — |
| R-10 | FIXED | `b8f44149` | same | — |
| R-11 | FIXED | `e8d97a97`, `78b8f470`, `8f354177` | `R-8-R-11-FIX2-af37a5d6.md` INTEGRATE | — |

## Open CRITICAL/HIGH and family blockers

Every open row names an owner. Feature integration stays frozen until
the operator's tag.

| ID | Severity | State | Owner |
|---|---|---|---|
| EX-1 | CRITICAL | OPEN, deferred. K table circular. Tip `b2efa9f3` REJECT, third time. | W1.1-explore, after HELLO. Resume shape: one S2, table first. `OPERATOR-DECISION-EXPLORE-DEFER-HELLO-2026-09-26.md` |
| HG-1 | HIGH | OPEN. Asserted FN bound. | W1.1 completion, same decision |
| HG-3 | HIGH | OPEN. M10 mechanism. | W1.1 completion, same decision |
| HR-4 | HIGH | OPEN. M5 reader-order. | W1.1 completion, same decision |
| C3 / R-6 | MEDIUM | OPEN. MG-1, MG-3, MG-4. | R-6 re-cut. Frozen DNI tip `8ecec25c` |
| SF-2 | HIGH | OPEN on master. Fixed only on the DNI branch. | W1.6-lowering re-cut. Frozen DNI tip `e3268497`. Blocks fork# / killThread# admission |
| TL-1, TL-2, TL-3 | HIGH | OPEN on master. | W1.6-lowering re-cut (`e3268497`). TL-1's blackhole half is W1.7 |
| TL-4, TL-5, TL-6, TL-7 | MEDIUM | OPEN on master. | W1.6-lowering re-cut (`e3268497`) |
| TM-1 | HIGH | OPEN. `delay#` does not delay. | W1.5 re-cut. Frozen DNI tip `a47f7e14` |
| TM-2 | MEDIUM | OPEN. Same family. | W1.5 re-cut. Frozen DNI tip `a47f7e14` |
| BH-1 (= MF-7), BH-2, BH-3, BH-4, BH-6 | HIGH | OPEN. BH-6: nested ApStack resume passes `null` to the continuation. | W1.7 re-cut. Frozen DNI tip `4bcee1bb` |
| SP-1..SP-3 | HIGH | OPEN. Unbounded spark pool. | W1.8 re-cut. Frozen DNI tip `a7b91ea4` |
| AT15-1, AT15-2, AT15-3 | HIGH | OPEN. Lost updates. AT15-3: the AR-6 gate was weakened to a subset. Storage note still pending. | W1.15. Frozen DNI tip `a2d88442`. No atomics code until the operator accepts the note |
| SX-1, SX-2 | HIGH | OPEN. `catchSTM#` refused. SX-2: the stm-primops corpus assigned to this family was dismissed. | W1.18 re-cut. Frozen DNI tip `f1551b13` |
| DL-1, DL-2, DL-3 | HIGH | OPEN. DL-1: `waitRead#` / `waitWrite#` tests pass for a no-op. DL-2: match native. DL-3: AR-6 weakened back to a subset. | W1.19 re-cut. Frozen DNI tip `b8eaadaf` |
| EZ-1, EZ-2 | HIGH | OPEN. EZ-1: the explore decision protocol does not fix the signature set. EZ-2: "observed outcome class" is undefined. | W1.1-explore, after HELLO. Same deferral as EX-1. Tip `b2efa9f3` |
| HZ-1 | HIGH | OPEN. The H0 tip edited `docs/spec/JSTG-V2.md` without moving the freeze pin. | Governor spec revision, not the DNI tip. Frozen DNI tip `4736681c` stays DNI |
| CP-2 | interim | OPEN. Placeholders, not base closures. Pattern match faults. | Cross-unit linking. `HELLO-rts-exceptions-fix-3c799edc.md`. Not closed by `5ab65393` |
| RX-2, RX-3, RX-4, RX-6 | follow-up | OPEN. | HELLO RTS follow-ups, after the tag |
| H2 | path | NOT STARTED. Frozen with the other feature WPs. | H2-addr-ops, after the tag |
| W3.4a | plan | REVISE. Tip `68970b5b` kept. | HELLO plan, `OPERATOR-DECISION-HELLO-PATH-2026-09-27.md` |

HELLO path decisions, same file: strict link policy; staged H0..H3a;
device-layer ADR still a draft for operator acceptance. H0 tip
`4736681c` is DNI. H1 is on master as `dab09df8` (reviewed tip
`4abcbd59`). HW-2..HW-6 remain with H1's verdict.

Closed, so they are not open work:

| ID | State | Commit |
|---|---|---|
| TT-2 / DN-3 | CLOSED | `W1.6-AB-fix-0c77bb13.md`, on master via the W1.6 batch |
| MV17-1 | CLOSED | `d2bc4e82`, `29dfb900` |
| ST4-1..4 / ST4-8 | CLOSED | `613d0187`, `dc19b315`, `51bb01c6` |
| TL-8 | CLOSED | `66bec260`, record `b7f7b6ee` |

## Verdict inventory

`VERDICTS-SINCE-REVIEW-1421.txt` lists every file in `coord/verdicts`.
Columns: outcome, tip, whether that tip is an ancestor of master, the
file name, and `integrated-as`. For an INTEGRATE verdict, `integrated-as`
is the master commit: the tip itself when it is an ancestor, otherwise
the cherry-pick or required recut, matched by patch-id or by the same
subject. The file is an inventory, not a second verdict.

## Process breaches

1. Integrations without a verdict. W1.14-r2 and GOV-CM
   (`POSTHOC-W1.14-GOVCM-d026d413.md`). H0 and the check fixes at
   `1cc0356b` (`POSTHOC-H0-and-checkfixes-1cc0356b.md`).
2. `POSTHOC-a14384a0.md`: the waiver, ADR 0014 clocks, manifest check,
   nix marker, and Goal 0005 revision 5 landed without a verdict.
   Recorded. `a14384a0` is on master.
3. `POSTHOC-GUARDS-2e202584.md`: `62d27306` (AR-6), `8d580e0f` (ADR 0015
   accepted), `77e71584` (BUILD_ROOT guard) landed without a verdict.
   That batch also broke `make check` (PX-1, later fixed).
4. Moved READY tips. `b6dbb472` retargeted to `cc1798dc`
   (`W1.6-freeze-rev-cc1798dc` review). `aa9209c8` became `49ed9cf4`
   before the verdict. The later fix tip `3c799edc` was a new tip and
   is on master as `5ab65393`. Freeze a tip once READY.
5. A WP build leaked into the main `.build`
   (`W1.18-f1551b13.md`). `build_root_guard` is the later control.
6. Frozen author dates. 181 commits in `review-1421..1f798b3d` still
   carry author date `2026-09-21T20:09:19+09:00` (PG-10). History was
   not rewritten. Commits dated 2026-09-26 or later are not frozen.
7. MANIFEST drift, two episodes. Eleven integrations skipped the hash
   refresh up to `894aa6e5` (G2). After that repair, `9c206f19` had 14
   SHA failures (PG-1); only `a14384a0` touched MANIFEST between them.
   The GOAL-0024 freeze pin was stale across the Spec-union integrates
   (PX-5). Later integrate tips refresh the hashes. `1cdb1fa7` itself
   failed `validate`; `9a1014ef` repaired it.
8. `PROTOCOL-NOTE-2026-09-22-master-90cae61d.md`: master contained a
   DO-NOT-INTEGRATE tip. No history rewrite.

## Resource state

`make resources` after the cleanup (exit 0):

```
physical memory: 32.0 GiB
filesystem total: 3.6 TiB
filesystem used:  2.4 TiB
filesystem free:  1.3 TiB
default agent cap: 2 writers + 1 read-only reviewer
default heavy jobs: 1
soft/hard memory incidents: 70% / 88% of physical memory
```

Measured on this machine, before cleanup (the review) and after:

| Item | Before | After |
|---|---|---|
| `.cache` (inside the main checkout) | 179G | 178G |
| `.build` | 418M | 418M |
| `.worktrees` | 30G | 11.94 GiB |
| `.claude/worktrees` | 1.3G | 1.27 GiB |
| sibling `jvm-ghc-wt-*` | 170.5 GiB | 83.50 GiB |
| registered worktrees | 228 | 117 |

`docs/operations/RESOURCE-BUDGETS.md` caps **all active worktrees** at
60 GiB soft and 100 GiB hard. That total is the siblings plus the
in-tree `.worktrees` plus `.claude/worktrees`. It is not the sibling
set alone, and it does not include the main checkout's `.cache`.

After the two leftover deletes below, that sum is
83.50 + 11.94 + 1.27 = 96.71 GiB. That is over the soft cap and under
the hard cap. Before those two deletes the same sum was about 110 GiB,
which was over the hard cap. One registered path (a locked temporary
worktree) did not report a size and is not in the 96.71.

The count reconciles as follows. The removal log has 166 attempts:
101 `REMOVED`, 54 `SKIP_TRACKED`, 10 `FAIL`, and 1 locked tree that
stayed registered. 228 − 166 = 62 were not on the removal list.
228 − 101 removed − 10 whose registrations did not survive the failed
remove and the following `git worktree prune` = 117.
The same 117 is 54 dirty keeps + 1 locked keep + 62 never attempted.

What was removed: worktrees whose HEAD is an ancestor of master, or
whose patches match master, plus integrated cherry-picks that are not
byte-ancestors (`h1-expr-write`, `rts-exceptions`, `tl8-catch-payload`,
`w1.6-ab-fix`, `w1.6-tf1`, `r8-r11-fix`, `w1.20-rts-link`). Branches
were not deleted. `agent/grok/h1-expr-write` is still `4abcbd59`.
`agent/grok/h0-string-addr` is still `4736681c`.

Eight unregistered directories from the `FAIL` rows were deleted earlier
after `chmod u+w` (mode `0555` nix copies). Two more unregistered
directories were still on disk, `jvm-ghc-wt-r8-r11-target-array` and
`jvm-ghc-wt-r9-r10-linker-reader`, about 6.6 GiB each. Both are
integrated slices of this repository, with no `.git` and no worktree
registration. They were deleted the same way. The 83.50 GiB sibling
figure is after that delete.

The per-directory removal log, with no absolute paths, is
`REMOVAL-LOG.txt` in this directory.

Kept: the main checkout; frozen DNI tips `4736681c`, `8ecec25c`,
`a2d88442`, `f1551b13`, `b8eaadaf`, `a47f7e14`, `e3268497`, `4bcee1bb`,
`a7b91ea4`, `b2efa9f3`; the W3.4a tip `68970b5b`. The 54 dirty
worktrees stay because they have uncommitted tracked edits.

Orphan that belonged to this project's native oracle: pid 58345,
`ghc-jvm-native-oracle-9.14/bin/ghc --make -O1 -threaded ... Main.hs`,
PPID 1, elapsed 4d14h. Sent SIGTERM. It is dead.

Left alone, not this project's compiler: pid 15311,
`ghc-9.8.4 ... -B/.../ghc-9.8.4/lib`, parent zsh pid 15295, that zsh's
parent is 1, elapsed 34d. The pinned oracle for this repository is
ghc-jvm-native-oracle-9.14, not ghc 9.8.4. It was not killed.

Also left alone: five `tail` processes with parent 1, following old
scratch logs (four `tail -F` at about 10 days, one `tail -1` at about
28 days). They were not killed.

## Gates

`check-report` on `c54e52f7`, before the e2e and primop count repairs,
`nix develop --offline`, wall about 4873 s, exit 2:

```
check-report: 32/36 passed, 4 failed
  foundation-tests                             FAIL (rc=2)
  e2e                                          FAIL (rc=2)
  primops-check                                FAIL (rc=2)
  nix-gate-path-check                          FAIL (rc=2)
```

`foundation-tests` is the clock (`test_live_review_status_exits_zero_under_waiver`).
`e2e` and `primops-check` are repaired at `237a5ff5`: the planted driver
root now includes `build_root_guard.py` and is a git repo; SelfCheck's
constant is 194 `ok` lines; the primop literal is 382, matching
`IMPLEMENTED_COUNT`. Those five tests were re-run and passed
(`Ran 5 tests in 8.290s` / `OK`).
`nix-gate-path-check` is the four `W0.3-NIX-OFFLINE-FALLBACK-*.txt`
markers. They were not deleted. Owner W0.3j (G4).

Confirmation `check-report` on `c04b8352`, `nix develop --offline`,
wall about 7500 s, exit 2:

```
check-report: 34/36 passed, 2 failed
  foundation-tests                             FAIL (rc=2)
  e2e                                          PASS
  primops-check                                PASS
  nix-gate-path-check                          FAIL (rc=2)
  rts-iface-check                              PASS
  adapter-tests                                PASS
  native-ghc-recipe                            PASS
```

Every other leaf passed, including `goal0005-tests` and
`rts-iface-check`. The two reds are the review clock and the four
W0.3 fallback markers (owner W0.3j). The markers were not deleted.

On a clean clone the reviewer saw `adapter-tests` and
`native-ghc-recipe` fail because they read untracked files
(`patches/ghc/sentinel/build/Sentinel.o`, and the native hub objects).
On this tree both passed. That failure class belongs to
`make worktree-bootstrap`, not to this record.

`make ready` on `15e57cc6`, `nix develop --offline`, wall about 6113 s,
exit 2. Spikes passed. `check-report` then failed, so `make` did not
run `conformance-mutation-check`, `manifest-fresh-check`,
`review-status`, or `resources`. Quoted from that run:

```
spikes: all gates passed (6 ran: classfile, deadlock, ffi, reachability, stack, storage)
  validate                                     PASS
  source-verify                                PASS
  adapter-tests                                PASS
  backend-tests                                PASS
  foundation-tests                             FAIL (rc=2)
  corpus-phase-check                           PASS
  progress-report-check                        PASS
  supervisor-launch-check                      PASS
  nix-realization-evaluate-check               PASS
  d9c-attribution-probe-check                  PASS
  phase0-ac6-check-unsoundness-check           PASS
  host-link-serial-jobs-check                  PASS
  no-live-authorized-check                     PASS
  goal-status-consistency-check                PASS
  manifest-inputs-check                        PASS
  no-tracked-build-artifacts-check             PASS
  supervise-realization-check                  PASS
  native-ghc-recipe                            PASS
  jstg2-tests                                  PASS
  goal0000-tests                               PASS
  goal0005-tests                               PASS
  goal0006-tests                               PASS
  goal0007-tests                               PASS
  goal0008-tests                               PASS
  goal0009-tests                               PASS
  goal0010-tests                               PASS
  goal0011-tests                               PASS
  e2e                                          PASS
  bench-check                                  PASS
  primops-check                                PASS
  conformance-check                            PASS
  jstg-reader-check                            PASS
  rts-iface-check                              PASS
  compiler-test                                PASS
  nix-gate-path-check                          FAIL (rc=2)
  rts-wait-litmus                              PASS

check-report: 34/36 passed, 2 failed
make: *** [Makefile:173: check-report] Error 1
```

The two reds are the review clock (`foundation-tests`) and
`nix-gate-path-check`. The operator accepted the Nix red for this tag
(`PERIODIC-REVIEW-CLOSEOUT-15e57cc6.md`, RD-5): it is the Wave 0
offline JVM-module fallback, owner W0.3j, and the four
`W0.3-NIX-OFFLINE-FALLBACK-*.txt` markers stay. The clock test is not
weakened. The earlier `check-report` block in this file is an excerpt
of the run on `c04b8352`; the block above is the full leaf list from
`make ready`.
