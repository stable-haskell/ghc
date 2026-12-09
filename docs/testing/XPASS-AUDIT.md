# XPASS audit — w264-03 (temurin-jar/normal)

## Provenance and limits (read first)

The live `pixel-out/temurin-jar/junit.xml` cited for the 473 XPASS
count is **not present in this slot worktree** (checked: no
`pixel-out/` tree, no `junit.xml` under the worktree). This audit
therefore does **not** claim live pass receipts it did not observe.
Instead it audits a concrete, deterministic 20-test sample of the
XPASS-*eligible* population derived from the committed
`docs/testing/testsuite-catalog.json` (10,820 tests) using the
matrix's own predicate: `testsuite_pixel_matrix._expect_broken(test,
"normal")` (structured `xb` ticket entries, else legacy
`expect_broken`/`expect_broken_for` gates). Under
`classify_ingested`, a raw `PASS` on such a test is
`UNEXPECTED_PASS` (XPASS) and a raw `FAIL` stays
`EXPECTED_BROKEN` — verified by executing that function on every
eligible row below. XPASS in JUnit (`pixel_top_cluster_triage.
parse_junit`) is the same state spelled `unexpected pass`.

Selection (catalog order, deterministic): 1 annotations + 8 th +
3 overloadedrecflds controls + 8 should_fail = 20. Catalog counts
for context: annotations has exactly 1 expect-broken test;
overloadedrecflds has 0 (hence controls, see verdict).

## Sample

| test id | runner | catalog marker (xb / gates / eligibility) |
| --- | --- | --- |
| annotations/should_compile/T13818:T13818 | multimod_compile | xb=[13818]; gates=[req_interp, expect_broken]; e=None |
| th:T13366C | compile_and_run | xb=[[13366, None]]; gates=[req_c, expect_broken_for]; e=gated_goal_0014_th_ghci |
| th:T13366Cxx | compile_and_run | xb=[[13366, None]]; gates=[req_c, expect_broken_for]; e=gated_goal_0014_th_ghci |
| th:T13587 | compile_and_run | xb=[13587]; gates=[expect_broken]; e=gated_goal_0014_th_ghci |
| th:T14298 | compile_and_run | xb=[[15161, None]]; gates=[req_c, expect_broken_for]; e=gated_goal_0014_th_ghci |
| th:T15437 | multimod_compile | xb=[15437]; gates=[expect_broken]; e=gated_goal_0014_th_ghci |
| th:T16180 | compile_and_run | xb=[[16541, [ext-interp]], [16541, None]]; gates=[expect_broken_for, os_specific]; e=gated_goal_0014_th_ghci |
| th:T9693 | ghci_script | xb=[9693]; gates=[expect_broken]; e=gated_goal_0014_th_ghci |
| th:TH_spliceE5_prof | makefile_test | xb=[11495]; gates=[expect_broken, req_profiling]; e=gated_goal_0014_th_ghci |
| overloadedrecflds/ghci:GHCiDRF | ghci_script | xb=None; gates=None; e=gated_goal_0014_th_ghci (control) |
| overloadedrecflds/ghci:T13438 | ghci_script | xb=None; gates=None; e=gated_goal_0014_th_ghci (control) |
| overloadedrecflds/ghci:T19314 | ghci_script | xb=None; gates=None; e=gated_goal_0014_th_ghci (control) |
| typecheck/should_fail:T10698 | compile_fail | xb=[10698]; gates=[expect_broken]; e=None |
| typecheck/should_fail:T12063 | multimod_compile_fail | xb=[12063]; gates=[expect_broken]; e=None |
| typecheck/should_fail:T13611 | compile_fail | xb=[13611]; gates=[expect_broken]; e=None |
| typecheck/should_fail:T13821A | makefile_test | xb=[13821]; gates=[expect_broken]; e=gated_goal_0016_cabal_pkg |
| typecheck/should_fail:T13821B | backpack_typecheck_fail | xb=[13821]; gates=[expect_broken]; e=gated_goal_0016_cabal_pkg |
| typecheck/should_fail:T16502 | compile | xb=[12854]; gates=[expect_broken]; e=None |
| indexed-types/should_fail:T3440 | compile_fail | xb=[19974]; gates=[expect_broken]; e=None |
| indexed-types/should_fail:T7102 | ghci_script | xb=[7102]; gates=[expect_broken]; e=gated_goal_0014_th_ghci |

## Pass reasons and verdicts

* Eligible rows (17/20): the exact pass reason that makes them
  XPASS is mechanical and retained in the catalog — a raw PASS
  lands on a test still marked expect-broken (ticket in `xb`,
  legacy gate, or both), so the matrix reports
  `UNEXPECTED_PASS` instead of silently calling it PASS. The
  marker is not removed by this audit (INV-TEST-003): upstream
  tickets (column `xb`) still own the expectation, and most th
  rows additionally carry `gated_goal_0014_th_ghci`, i.e. TH/GHCI
  behaviour the JVM lane may now partially satisfy — a genuine
  surprise to triage upstream, not a harness false-pass. Spot
  execution of `classify_ingested` confirmed PASS→UNEXPECTED_PASS
  and FAIL→EXPECTED_BROKEN for these rows, i.e. failures stay loud.
* should_fail rows (8/20): same mechanism. A compile_fail that
  unexpectedly compiles is not laundered: the expect-broken
  ticket stays, and `_expect_fail_gated` downgrades only gated
  failures, never passes. No diagnostic was stripped to obtain
  these passes (banner fix strips only anchored progress lines;
  see the w264 triad negatives).
* overloadedrecflds controls (3/20): **flagged, not verified.**
  These carry no `xb`/expect marker, and executing
  `classify_ingested` shows PASS→PASS / FAIL→FAIL, so the matrix
  cannot produce XPASS for them. If the live junit lists XPASS
  in this suite, it originates in upstream testlib's own
  `unexpected pass` verdict (e.g. a way-conditional expect_fail
  the flat catalog does not record), not in matrix gate handling.
  Re-audit against the real junit when it lands in-tree.

## Conclusion

Zero silent INV-TEST-003 false-passes in this sample: 17/17
eligible rows retain their upstream expect-broken marker and
classify failures as EXPECTED_BROKEN (never hidden), and the 3
controls are explicitly unverified rather than counted as clean
passes. The 473 live XPASS count itself is **unverified here**
(no junit in this worktree); the follow-up is to re-run this
selection against `pixel-out/temurin-jar/junit.xml` once present.
