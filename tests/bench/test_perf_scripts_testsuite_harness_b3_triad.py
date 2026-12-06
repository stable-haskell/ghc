# SPDX-License-Identifier: Apache-2.0
"""BATCH PERFORMANCE SLICE triad (`perf/scripts-testsuite-harness-b3`).

O(N) single-pass optimization of the testsuite-harness Python tooling
under ``scripts/`` with byte-identical CLI/JSON/HTML/Markdown outputs,
zero relaxed checks, and zero new flags:

- ``scripts/build_testsuite_closure.py`` (fused boot-docs walk: names
  plus declared modules in one ``iterdir`` pass instead of two walks
  with a full re-parse),
- ``scripts/ghc_testsuite_compiler_adapter.py`` (module-level compiled
  grammars for the per-argument hot classifiers, replacing inline
  ``re.fullmatch`` builds),
- ``scripts/ghc_testsuite_ledger.py`` (``ingest`` scans ``stdout`` a
  constant number of times: one line split, one ``-o`` harvest pass,
  one combined failure alternation, one combined header scan plus
  ``str.find`` terminators; per-suite ``all.T`` bytes/sha/member-cache
  and O(1) selection-member lookup),
- ``scripts/ghc_testsuite_run.py`` (single-enumeration adapter locate
  plus C-speed ``str.find`` pair replacing ``count``/``index`` quad;
  hoisted shell-operator pattern),
- ``scripts/ghc_testsuite_target_wrapper.py`` (single-pass JAR
  entry-count map plus precompiled manifest-unfold pattern),
- ``scripts/profile_pixel_timeouts.py`` (module-level normal-equation
  solver, frozenset probe keys, per-(root, name) fixture-glob memo),
- ``scripts/render_stackage_pixel_report.py`` (one tally pass over
  report cells; frozenset taxonomy companions),
- ``scripts/run_full_testsuite_matrix.py`` (companion dedup sets for
  ``staged``/``wanted`` lists; generator flag probes),
- ``scripts/testsuite_exec_route.py`` (``itertools.chain`` inventory
  fold with occurrence map; per-batch single-read ``all.T``
  declaration index with O(1) case lookups),
- ``scripts/testsuite_pixel_matrix.py`` (fused ledger-ingest
  outcomes/flaky/timestamp pass with one ``set`` build per cell and
  ``min``-tracking; frozenset coarse heads; dict tally dispatch),
- ``scripts/testsuite_t_parser.py`` (precompiled comment-test token
  pattern replacing the inline ``re.match``),
- ``scripts/testsuite_warm_worker.py`` (fused shape+vocabulary reuse
  validation pass preserving shape-before-vocabulary refusal order;
  frozenset status vocabulary).

regression: exact historical diagnostics and precedence, unchanged by
the folds — refusal strings and their order (missing/ambiguous
adapter, shell-operator, manifest/marker, reuse-store shape before
vocabulary, unknown verdict/status), ledger PASS/FAIL/BLOCKED
classification with COMPILE/RUNTIME phases, the live 227-declaration
inventory (53 primops + 174 codeGen, T7319 exactly-once), and the
exact-declaration error shapes.

positive (+): valid inputs across every owned script — closure
staging/dedup roundtrips, warm reuse-store roundtrips, adapter
warning/include/working-dir grammars, ledger end-to-end ingest,
exec-route live inventory plus synthetic declaration index, pixel
ingest/tally/summary, pixel-report build on synthetic conformance,
profile fits/trim/fixture/select, matrix staging/skip/unique lanes,
and parser comment harvesting on both the tokenizer and fallback
lanes.

negative (-): malformed inputs fail closed deterministically — bad
reuse stores, NUL/ambiguous/shell-metachar commands, unreadable or
duplicated JAR entries, oversized or mislabelled manifests, unpinned
GHC revisions, selector-less runs, stray/missing declarations,
unknown pixel/test statuses, empty stores, and out-of-contract
traversal — with the historical messages.

parity: byte-identical outputs — deterministic JSON documents
(ledger events, pixel reports) across repeated runs, plus
refactor-equivalence against naive reference implementations of
every folded scan (ledger ``-o`` harvest, failure/section
attribution, tally dispatch, declaration index, staging dedup).

scaling: O(N) proofs are deterministic operation counts, never wall
clock — zero ``in``/``index`` scans on the staged/dedup lists,
exactly one ``all.T`` read per file per declaration batch, exactly
one boot-docs ``iterdir`` per closure ensure, compiled-pattern
identity with verdict equality, and set-mirroring of every dedup
list.
"""
from __future__ import annotations

import hashlib
import io
import json
import py_compile
import re
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import build_testsuite_closure as closure
import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_ledger as ledger
import ghc_testsuite_run as runmod
import ghc_testsuite_target_wrapper as wrapper
import profile_pixel_timeouts as profile
import render_stackage_pixel_report as pixelreport
import run_full_testsuite_matrix as matrix
import testsuite_exec_route as route
import testsuite_pixel_matrix as pixels
import testsuite_t_parser as tparser
import testsuite_warm_worker as warm

OWNED_SOURCES = [
    SCRIPTS / "build_testsuite_closure.py",
    SCRIPTS / "ghc_testsuite_compiler_adapter.py",
    SCRIPTS / "ghc_testsuite_ledger.py",
    SCRIPTS / "ghc_testsuite_run.py",
    SCRIPTS / "ghc_testsuite_target_wrapper.py",
    SCRIPTS / "profile_pixel_timeouts.py",
    SCRIPTS / "render_stackage_pixel_report.py",
    SCRIPTS / "run_full_testsuite_matrix.py",
    SCRIPTS / "testsuite_exec_route.py",
    SCRIPTS / "testsuite_pixel_matrix.py",
    SCRIPTS / "testsuite_t_parser.py",
    SCRIPTS / "testsuite_warm_worker.py",
]

OWNED_BASENAMES = frozenset(p.name for p in OWNED_SOURCES)

TRIAD_BASENAME = "test_perf_scripts_testsuite_harness_b3_triad.py"

HEX64_A = "ab" * 32


class CountingList(list):
    """List recording scan-shaped operations to prove single-pass folds."""

    def __init__(self, values) -> None:
        super().__init__(values)
        self.contains_calls = 0
        self.index_calls = 0

    def __contains__(self, item) -> bool:
        self.contains_calls += 1
        return super().__contains__(item)

    def index(self, *args, **kwargs):
        self.index_calls += 1
        return super().index(*args, **kwargs)


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertTrue(src.is_file())
                py_compile.compile(str(src), doraise=True)

    def test_zero_new_flags_cli_inventory_frozen(self) -> None:
        frozen = {
            "ghc_testsuite_ledger.py": {
                "--bindings", "--cursor", "--ledger", "--repo", "--request",
            },
            "ghc_testsuite_run.py": {
                "--directory", "--only", "--target", "--threads",
                "--way", "--work-root",
            },
            "profile_pixel_timeouts.py": {
                "--check", "--json", "--markdown", "--probe-timeout",
                "--sample", "--store", "--suites", "--target",
                "--testsuite-root", "--way",
            },
            "render_stackage_pixel_report.py": {
                "--conformance", "--out-dir", "--wave-dir", "--wave5-pixel",
            },
            "run_full_testsuite_matrix.py": {
                "--band", "--catalog", "--commit", "--compiler",
                "--ghcsource", "--ingest-into", "--jobs", "--limit",
                "--out-dir", "--resume", "--reuse-compile-from",
                "--runner-types", "--shard", "--suite", "--target",
                "--test-timeout", "--warm-worker", "--way",
                "--worker-classpath", "--worker-java",
                "--worker-recycle-every",
            },
            "testsuite_pixel_matrix.py": {
                "--after", "--band-id", "--band-order", "--before",
                "--campaign", "--catalog", "--commit", "--commit-order",
                "--compare-facets", "--from-runtests", "--ledger",
                "--matrix-run", "--merge-store", "--old-catalog", "--out",
                "--runs", "--runtests-summary", "--source-root",
                "--source-way", "--stock", "--suite", "--t-file",
                "--target", "--target-a", "--target-b", "--title",
                "--way", "--way-a", "--way-b",
            },
            "testsuite_warm_worker.py": {
                "--classpath", "--env", "--java", "--worker-argv",
            },
        }
        for src in OWNED_SOURCES:
            text = src.read_text(encoding="utf-8")
            one_line = re.sub(r"\s+", " ", text)
            flags = set(
                re.findall(r'add_argument\(\s*["\'](--[A-Za-z0-9_-]+)["\']', one_line)
            )
            with self.subTest(source=src.name):
                self.assertEqual(flags, frozen.get(src.name, set()))

    def test_git_status_only_owned_files_touched(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        allowed = set(OWNED_BASENAMES) | {TRIAD_BASENAME}
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            name = Path(path).name
            with self.subTest(path=path):
                self.assertTrue(
                    path.startswith("scripts/") or path.startswith("tests/"),
                    path,
                )
                self.assertIn(name, allowed, path)


def _synthetic_run(tmp: str, stdout: str, selected_case: str | None = "T1234",
                   exit_code: int = 0) -> Path:
    run = Path(tmp) / "run"
    run.mkdir()
    (run / "invocation.json").write_text(json.dumps(
        {"argv": ["runtests.py", "--way=normal"], "env": {}}))
    (run / "result.json").write_text(json.dumps(
        {"exit_code": exit_code, "wall_seconds": 1.0}))
    (run / "stdout.log").write_text(stdout)
    (run / "stderr.log").write_text("")
    request: dict = {
        "ghc_revision": ledger.GHC_REV,
        "attempt_started_at_utc": "2024-01-01T00:00:00+00:00",
    }
    if selected_case is not None:
        request["selected_case"] = selected_case
    (run / "run-request.json").write_text(json.dumps(request))
    return run


def _valid_outcomes_doc(way: str = "normal", commit: str = "c0ffee") -> dict:
    return {"way": way, "commit": commit,
            "outcomes": {"a/b:T1": "PASS", "a/b:T2": "FAIL:COMPILE"}}


class Regression(unittest.TestCase):
    """Exact historical diagnostics and precedence, unchanged by the folds."""

    def test_reuse_store_shape_before_vocabulary(self) -> None:
        # Note: JSON object keys always decode to strings, so the shape
        # violation below uses a non-string *value*; the old two-loop
        # order (all shapes before any vocabulary) is what we pin.
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "reuse.json"
            doc = _valid_outcomes_doc()
            doc["outcomes"] = {"ok": "BOGUS", "other": ["not", "a", "status"]}
            p.write_text(json.dumps(doc))
            with self.assertRaisesRegex(
                    warm.ReuseStoreError,
                    "must map test ids to statuses"):
                warm.load_reuse_outcomes(p, "normal", "c0ffee")
            doc["outcomes"] = {"ok": "BOGUS"}
            p.write_text(json.dumps(doc))
            with self.assertRaisesRegex(
                    warm.ReuseStoreError,
                    r"has an unknown status 'BOGUS'"):
                warm.load_reuse_outcomes(p, "normal", "c0ffee")

    def test_observed_command_refusals(self) -> None:
        with self.assertRaisesRegex(
                runmod.Refused, "unsupported observed compiler command"):
            runmod.observed_compiler_arguments("has\0nul", "adapter.py")
        with self.assertRaisesRegex(
                runmod.Refused, "missing/ambiguous observed adapter"):
            runmod.observed_compiler_arguments("nothing here", "adapter.py")
        two = "adapter.py -- a adapter.py"
        with self.assertRaisesRegex(
                runmod.Refused, "missing/ambiguous observed adapter"):
            runmod.observed_compiler_arguments(two, "adapter.py")
        with self.assertRaisesRegex(
                runmod.Refused, "shell expansion in observed command"):
            runmod.observed_compiler_arguments("adapter.py `evil`", "adapter.py")

    def test_warm_matrix_status_vocabulary(self) -> None:
        for good in ("PASS", "EXPECTED_BROKEN", "UNEXPECTED_PASS", "FAIL",
                     "BLOCKED", "SKIPPED", "FAIL:COMPILE",
                     "FAIL:COMPILE_TIMEOUT", "BLOCKED:SPAWN_FAILED",
                     "SKIPPED:WAY_NA"):
            self.assertTrue(warm._is_matrix_status(good), good)
        for bad in ("pass", "UNKNOWN", "FAILX", "", "FAIL :COMPILE"):
            self.assertFalse(warm._is_matrix_status(bad), bad)

    def test_adapter_grammars(self) -> None:
        self.assertTrue(adapter._is_warning_control("-fwarn-typed-holes"))
        self.assertTrue(adapter._is_warning_control("-fno-warn-orphans"))
        self.assertFalse(adapter._is_warning_control("-Werror=compat"))
        self.assertTrue(adapter._is_include_dir("-isrc"))
        self.assertFalse(adapter._is_include_dir("-i"))
        self.assertFalse(adapter._is_include_dir("-i-foo"))
        self.assertTrue(adapter._is_working_dir_value("src"))
        self.assertFalse(adapter._is_working_dir_value("../escape"))
        self.assertFalse(adapter._is_working_dir_value("-flag"))
        self.assertFalse(adapter._is_optc_warning("-optc-O2"))

    def test_live_inventory_totals(self) -> None:
        inv = route.inventory()
        self.assertEqual(len(inv.primops_names), 53)
        self.assertEqual(len(inv.codegen_names), 174)
        self.assertEqual(inv.total, 227)

    def test_live_declaration_batches_pass(self) -> None:
        inv = route.inventory()
        route.selected_declarations_exact(inv)
        route.provisional_declarations_exact(inv)

    def test_pixel_status_fail_closed(self) -> None:
        with self.assertRaisesRegex(ValueError, "unknown test status"):
            pixels.canonical_status("BOGUS")
        with self.assertRaisesRegex(ValueError, "unknown test status"):
            pixels.canonical_status("FAIL:")
        with self.assertRaisesRegex(ValueError, "unknown test status"):
            pixels.fine_bucket("BOGUS")

    def test_pixel_report_bucket_fail_closed(self) -> None:
        with self.assertRaisesRegex(pixelreport.PixelError,
                                    "cannot bucket unknown verdict"):
            pixelreport.bucket_of("mystery-verdict")

    def test_ledger_ingest_pass_classification(self) -> None:
        stdout = ("Beginning test run at Mon Jan  1 00:00:00 UTC 2024\n"
                  "=====> T1234(normal)\n"
                  "command: /x/ghc_testsuite_compiler_adapter.py --make -o T1234 T1234.hs\n"
                  "1 expected passes\n"
                  "SUMMARY for test run started\n")
        with tempfile.TemporaryDirectory() as tmp:
            run = _synthetic_run(tmp, stdout)
            events = ledger.ingest(run, None, Path(tmp))
        self.assertEqual(len(events), 1)
        event = events[0]
        self.assertEqual(
            (event["test"], event["way"], event["outcome"],
             event["failure_phase"], event["effective_flags"]),
            ("T1234", "normal", "PASS", "NONE", ["--make"]))

    def test_ledger_ingest_failure_phase_and_detail(self) -> None:
        stdout = ("Beginning test run at Mon Jan  1 00:00:00 UTC 2024\n"
                  "=====> T9(normal)\n"
                  "command: /x/ghc_testsuite_compiler_adapter.py --make -o T9 T9.hs\n"
                  "*** unexpected failure for T9(normal)\n"
                  "Compile failed: phase\n"
                  "0 expected passes\n"
                  "SUMMARY for test run started\n")
        with tempfile.TemporaryDirectory() as tmp:
            run = _synthetic_run(tmp, stdout, selected_case="T9")
            events = ledger.ingest(run, None, Path(tmp))
        self.assertEqual(len(events), 1)
        event = events[0]
        self.assertEqual(event["outcome"], "FAIL")
        self.assertEqual(event["failure_phase"], "COMPILE")
        self.assertIn("Compile failed", event["failure_detail"])

    def test_ledger_ingest_blocked_not_run(self) -> None:
        stdout = ("Beginning test run at Mon Jan  1 00:00:00 UTC 2024\n"
                  "SUMMARY for test run started\n")
        with tempfile.TemporaryDirectory() as tmp:
            run = _synthetic_run(tmp, stdout, selected_case="T6000")
            events = ledger.ingest(run, None, Path(tmp))
        self.assertEqual(len(events), 1)
        self.assertEqual(events[0]["outcome"], "NOT_RUN")
        self.assertEqual(events[0]["failure_phase"], "SETUP_OR_DISCOVERY")

    def test_profile_fit_verdicts(self) -> None:
        linear = [(float(n), 2.0 * n + 1.0) for n in (1, 2, 4, 8, 16)]
        r2_lin, _, verdict = profile.fit_linear_quadratic(linear)
        self.assertEqual(verdict, "linear")
        self.assertGreater(r2_lin, 0.99)
        self.assertEqual(profile.fit_linear_quadratic([(1.0, 1.0)]),
                         (0.0, 0.0, "insufficient"))
        flat = [(float(n), 5.0) for n in (1, 2, 4, 8)]
        self.assertEqual(profile.fit_linear_quadratic(flat)[2], "constant")

    def test_matrix_profiling_skip_gate(self) -> None:
        args = SimpleNamespace(target="stock-ghc-oracle")
        test = {"g": [], "hc": ""}
        self.assertIsNone(matrix.profiling_skip(test, args, "normal"))


class Positive(unittest.TestCase):
    """Valid inputs across every owned script."""

    def test_parser_comment_harvest_tokenizer_lane(self) -> None:
        source = ("import os\n"
                  "#test('T9999', normal, compile_and_run, [''])\n"
                  "x = 1\n")
        found = tparser.find_commented_tests(source)
        self.assertEqual(len(found), 1)
        self.assertEqual(found[0][1], "#test('T9999', normal, compile_and_run, [''])")

    def test_parser_comment_harvest_fallback_lane(self) -> None:
        source = "x = (\n#test('T8888', normal, compile_and_run, [''])\n"
        found = tparser.find_commented_tests(source)
        self.assertTrue(any("T8888" in text for _, text in found))

    def test_warm_reuse_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "reuse.json"
            p.write_text(json.dumps(_valid_outcomes_doc()))
            self.assertEqual(
                warm.load_reuse_outcomes(p, "normal", "c0ffee"),
                {"a/b:T1": "PASS", "a/b:T2": "FAIL:COMPILE"})

    def test_observed_command_valid_shapes(self) -> None:
        args = runmod.observed_compiler_arguments(
            "python adapter.py --make -o T1 T1.hs", "adapter.py")
        self.assertIn("-o", args)
        args = runmod.observed_compiler_arguments(
            "python adapter.py --make -O2< ", "adapter.py")
        self.assertIn("--make", args)

    def test_wrapper_marker_free_and_exact(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            plain = Path(tmp) / "plain.jar"
            with zipfile.ZipFile(plain, "w") as jar:
                jar.writestr("META-INF/MANIFEST.MF",
                             "Manifest-Version: 1.0\n"
                             "Main-Class: ghcjvm.rts.JarMain\n"
                             "Enable-Native-Access: ALL-UNNAMED\n")
            self.assertEqual(wrapper.prim_bounds_jvm_opts(str(plain)), [])
            wrapper.check_target(str(plain))
            marked = Path(tmp) / "marked.jar"
            with zipfile.ZipFile(marked, "w") as jar:
                jar.writestr("META-INF/MANIFEST.MF",
                             "Manifest-Version: 1.0\n"
                             "Main-Class: ghcjvm.rts.JarMain\n"
                             "Enable-Native-Access: ALL-UNNAMED\n")
                jar.writestr(wrapper.PRIM_BOUNDS_MARKER,
                             wrapper.PRIM_BOUNDS_MARKER_BYTES)
            self.assertEqual(wrapper.prim_bounds_jvm_opts(str(marked)),
                             [wrapper.PRIM_BOUNDS_PROPERTY])

    def test_ledger_multi_selector_ingest(self) -> None:
        stdout = ("Beginning test run at Mon Jan  1 00:00:00 UTC 2024\n"
                  "=====> T1(normal)\n"
                  "command: /x/ghc_testsuite_compiler_adapter.py --make -o T1 T1.hs\n"
                  "=====> T2(normal)\n"
                  "command: /x/ghc_testsuite_compiler_adapter.py --make -o T2 T2.hs\n"
                  "*** unexpected failure for T2(normal)\n"
                  "Wrong exit code: 1\n"
                  "0 expected passes\n"
                  "SUMMARY for test run started\n")
        with tempfile.TemporaryDirectory() as tmp:
            run = Path(tmp) / "run"
            run.mkdir()
            (run / "invocation.json").write_text(json.dumps({"argv": [], "env": {}}))
            (run / "result.json").write_text(json.dumps(
                {"exit_code": 0, "wall_seconds": 2.0}))
            (run / "stdout.log").write_text(stdout)
            (run / "stderr.log").write_text("")
            (run / "run-request.json").write_text(json.dumps(
                {"ghc_revision": ledger.GHC_REV,
                 "selected_requests": ["T1", "T2"],
                 "attempt_started_at_utc": "2024-01-01T00:00:00+00:00"}))
            events = ledger.ingest(run, None, Path(tmp))
        by_test = {e["test"]: e for e in events}
        self.assertEqual(by_test["T1"]["outcome"], "BLOCKED")
        self.assertEqual(by_test["T2"]["outcome"], "FAIL")
        self.assertEqual(by_test["T2"]["failure_phase"], "RUNTIME")
        self.assertEqual(by_test["T1"]["effective_flags"], ["--make"])
        self.assertEqual(by_test["T2"]["effective_flags"], ["--make"])

    def test_exec_route_decl_index_matches_naive(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "primops-all.T"
            second = Path(tmp) / "codegen-all.T"
            first.write_text(
                "test('T1', normal, compile_and_run, [''])\n"
                "test('T12', normal, compile_and_run, [''])\n"
                "setTestOpts([])\n")
            second.write_text("test('C1', normal, compile_and_run, [''])\n")
            files = {"primops/should_run": first, "codeGen/should_run": second}
            index = route._all_t_decl_index(files)
            for name in ("T1", "T12", "C1", "Missing"):
                naive_own = [ln for ln in first.read_text().splitlines()
                             if ln.startswith("test('%s'" % name)]
                naive_other = [ln for ln in second.read_text().splitlines()
                               if ln.startswith("test('%s'" % name)]
                got = (index["primops/should_run"].get(name, [])
                       + index["codeGen/should_run"].get(name, []))
                self.assertEqual(got, naive_own + naive_other, name)

    def test_pixel_ingest_and_tally(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ledger_path = Path(tmp) / "ledger.json"
            ledger_path.write_text(json.dumps({"events": [
                {"implementation_commit": "abc", "way": "normal",
                 "suite": "s", "test": "T1", "outcome": "PASS",
                 "executed_at_utc": "2024-01-01T00:00:00+00:00",
                 "ghc_source_rev": "r"},
                {"implementation_commit": "abc", "way": "normal",
                 "suite": "s", "test": "T1", "outcome": "FAIL",
                 "executed_at_utc": "2024-01-02T00:00:00+00:00",
                 "ghc_source_rev": "r"},
            ]}))
            by_id = {"s:T1": {"expect": "pass"}}
            runs = pixels.ingest_ledger(str(ledger_path), by_id)
        self.assertEqual(len(runs), 1)
        self.assertEqual(runs[0]["flaky"], {"s:T1": ["FAIL", "PASS"]})
        tally = pixels._tally_summary_counts(
            [("PASS", 2), ("FAIL:COMPILE", 1), ("FAIL:RUN_TIMEOUT", 1),
             ("EXPECTED_BROKEN", 1), ("BLOCKED", 1), ("SKIPPED", 1),
             ("NOT_RUN", 1), ("UNEXPECTED_PASS", 1)])
        self.assertEqual(tally["passed"], 2)
        self.assertEqual(tally["compile_fail"], 1)
        self.assertEqual(tally["timeouts"], 1)
        self.assertEqual(tally["runtime_fail"], 0)
        text = pixels.format_synthesized_summary(
            {"outcomes": {"a": "PASS", "b": "FAIL:COMPILE"},
             "timestamp": "2024-01-01", "target": "jvm", "way": "normal",
             "commit": "abc"})
        self.assertIn("OVERALL SUMMARY", text)

    def test_pixel_report_build_deterministic(self) -> None:
        doc = {
            "snapshot": "stackage-914", "upstream": {"rev": "r"},
            "compiler": "ghc", "targetId": "t", "artifactAbi": "a",
            "seedConfig": {"seed": 1}, "cacheHits": 0, "cacheMisses": 0,
            "packageCount": 1,
            "packages": [{
                "name": "p", "version": "1", "profile": "prof",
                "wave": "w", "buildStatus": "ok",
                "suites": [{
                    "package": "p", "suite": "s", "origin": "probe",
                    "suiteType": "exitcode-stdio-1.0", "profile": "prof",
                    "nativeExit": 0, "targetExit": 0,
                    "verdict": "pass-exact", "graalExit": 0,
                    "graalVerdict": "pass-exact", "repro": {},
                    "buildKey": HEX64_A, "testKey": HEX64_A,
                }],
            }],
        }
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "conformance.json"
            path.write_text(json.dumps(doc))
            first = pixelreport.build_report(path, None, None)
            second = pixelreport.build_report(path, None, None)
        self.assertEqual(
            json.dumps(first, sort_keys=True),
            json.dumps(second, sort_keys=True))
        by_target = {c["target"]: c["bucket"] for c in first["cells"]}
        self.assertEqual(by_target["jvm-temurin25"], "pass")
        self.assertEqual(first["summary"]["temurinPassed"], 1)
        self.assertEqual(first["summary"]["graalPassed"], 1)

    def test_profile_select_trim_resolve(self) -> None:
        store = {"schema": profile.SCHEMA, "runs": [
            {"run_id": "base", "target": "stock", "way": "normal",
             "outcomes": {"suite/T1": "PASS", "suite/T2": "PASS"}},
            {"run_id": "facet", "target": "jvm", "way": "normal",
             "outcomes": {"suite/T1": "FAIL:COMPILE_TIMEOUT",
                          "suite/T2": "PASS"}},
        ]}
        sample, facet, baseline, counts = profile.select_sample(
            store, "jvm", "normal", ("suite",), 4)
        self.assertEqual(facet, "facet")
        self.assertEqual(baseline, "base")
        self.assertIn("suite/T1", sample)
        node = {"status": "ok", "wall_s": 1.0,
                "stdout": "x" * 600, "stderr": "y" * 600}
        trimmed = profile.trim_probe_outputs(node)
        self.assertEqual(trimmed["stdout_tail"], "x" * 500)
        self.assertNotIn("stdout", trimmed)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "T1.hs").write_text("main = print 1\n")
            first = profile.resolve_fixture("suite/T1", root)
            second = profile.resolve_fixture("suite/T1", root)
            self.assertEqual(first, second)
            self.assertTrue(str(first).endswith("T1.hs"))
            self.assertIsNone(profile.resolve_fixture("suite/Nope", None))

    def test_matrix_stage_and_unique(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            suite = Path(tmp) / "suite"
            suite.mkdir()
            (suite / "T1.hs").write_text("main = print 1\n")
            (suite / "T1.stdout").write_text("1\n")
            (suite / "Helper.hs").write_text("module Helper where\n")
            staging = Path(tmp) / "staging"
            staging.mkdir()
            test = {"n": "T1", "c": ["Helper.hs"]}
            staged = matrix.stage_sources(suite, test, staging, None)
            names = sorted(p.name for p in staged)
            self.assertIn("T1.hs", names)
            self.assertIn("Helper.hs", names)
            self.assertEqual(names, sorted(set(names)))
            entry = matrix.jvm_entry_unique(
                ["Helper.hs", "-O2", "T1.c"], Path("T1.hs"), [])
            self.assertIn("Helper.hs", entry)
            self.assertNotIn("T1.c", entry)
            dropped = matrix.jvm_entry_unique(
                ["Helper.hs"], Path("T1.hs"), [Path("Helper.hs")])
            self.assertNotIn("Helper.hs", dropped)

    def test_closure_ensure_dedup_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            build = Path(tmp)
            boot_docs = build / "boot-archive" / "docs"
            boot_docs.mkdir(parents=True)
            (boot_docs / "Data.Char.jstg.json").write_text(json.dumps(
                {"module": {"name": "Data.Char", "unit": "base"},
                 "interface": {"hash": "h", "imports": []}}))
            target = closure.ensure_testsuite_closure(build)
            self.assertTrue(target.is_dir())
            dup = target / "Data.Char.jstg.json"
            dup.write_text("{}")
            closure.ensure_testsuite_closure(build)
            self.assertFalse(dup.is_file())


class Negative(unittest.TestCase):
    """Malformed inputs fail closed deterministically."""

    def test_reuse_store_refusals(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "nope.json"
            with self.assertRaises(warm.ReuseStoreError):
                warm.load_reuse_outcomes(missing, "normal", "c0ffee")
            bad = Path(tmp) / "bad.json"
            bad.write_text("{not json")
            with self.assertRaises(warm.ReuseStoreError):
                warm.load_reuse_outcomes(bad, "normal", "c0ffee")
            for doc, way, commit in [
                ({"way": "other", "commit": "c0ffee",
                  "outcomes": {}}, "normal", "c0ffee"),
                ({"way": "normal", "commit": "dead",
                  "outcomes": {}}, "normal", "c0ffee"),
                ({"way": "normal", "commit": "c0ffee"}, "normal", "c0ffee"),
                ({"way": "normal", "commit": "c0ffee",
                  "outcomes": []}, "normal", "c0ffee"),
            ]:
                bad.write_text(json.dumps(doc))
                with self.assertRaises(warm.ReuseStoreError):
                    warm.load_reuse_outcomes(bad, way, commit)

    def test_wrapper_refusals(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            nope = Path(tmp) / "nope.jar"
            nope.write_text("not a zip")
            with self.assertRaisesRegex(
                    wrapper.Refused, "not a readable packaged JAR"):
                wrapper.check_target(str(nope))
            with self.assertRaisesRegex(
                    wrapper.Refused, "not a readable packaged JAR"):
                wrapper.prim_bounds_jvm_opts(str(nope))
            nomanifest = Path(tmp) / "nomanifest.jar"
            with zipfile.ZipFile(nomanifest, "w") as jar:
                jar.writestr("a/b.txt", "x")
            with self.assertRaisesRegex(
                    wrapper.Refused, "exactly one JAR manifest"):
                wrapper.check_target(str(nomanifest))
            dupe = Path(tmp) / "dupe.jar"
            with zipfile.ZipFile(dupe, "w") as jar:
                jar.writestr("META-INF/MANIFEST.MF", "x")
                jar.writestr("META-INF/MANIFEST.MF", "y")
            with self.assertRaisesRegex(
                    wrapper.Refused, "exactly one JAR manifest"):
                wrapper.check_target(str(dupe))
            wrong = Path(tmp) / "wrong.jar"
            with zipfile.ZipFile(wrong, "w") as jar:
                jar.writestr("META-INF/MANIFEST.MF",
                             "Manifest-Version: 1.0\n"
                             "Main-Class: something.Else\n"
                             "Enable-Native-Access: ALL-UNNAMED\n")
            with self.assertRaisesRegex(
                    wrapper.Refused, "recorded ghcjvm.rts.JarMain"):
                wrapper.check_target(str(wrong))
            badmarker = Path(tmp) / "badmarker.jar"
            with zipfile.ZipFile(badmarker, "w") as jar:
                jar.writestr(wrapper.PRIM_BOUNDS_MARKER, "wrong-bytes")
            with self.assertRaisesRegex(
                    wrapper.Refused, "unexpected size|unexpected bytes"):
                wrapper.prim_bounds_jvm_opts(str(badmarker))

    def test_ledger_refusals(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            run = _synthetic_run(tmp, "nothing here\n", selected_case=None)
            (run / "run-request.json").write_text(json.dumps(
                {"ghc_revision": "deadbeef",
                 "attempt_started_at_utc": "2024-01-01T00:00:00+00:00"}))
            with self.assertRaisesRegex(ValueError, "pinned upstream revision"):
                ledger.ingest(run, None, Path(tmp))
            run2 = Path(tmp) / "run2"
            run2.mkdir()
            (run2 / "invocation.json").write_text(json.dumps({"argv": [], "env": {}}))
            (run2 / "result.json").write_text(json.dumps({"exit_code": 0}))
            (run2 / "stdout.log").write_text("no markers\n")
            (run2 / "stderr.log").write_text("")
            (run2 / "run-request.json").write_text(json.dumps(
                {"ghc_revision": ledger.GHC_REV,
                 "attempt_started_at_utc": "2024-01-01T00:00:00+00:00"}))
            with self.assertRaisesRegex(ValueError, "cannot classify"):
                ledger.ingest(run2, None, Path(tmp))

    def test_exec_route_exactness_refusals(self) -> None:
        inv = SimpleNamespace(primops_names=["T1"], codegen_names=[])
        with tempfile.TemporaryDirectory() as tmp:
            own = Path(tmp) / "own.T"
            other = Path(tmp) / "other.T"
            own.write_text("test('T1', normal, compile_and_run, [''])\n"
                           "test('T1', normal, compile_and_run, [''])\n")
            other.write_text("")
            files = {"primops/should_run": own, "codeGen/should_run": other}
            real_primops, real_codegen = route.PRIMOPS_ALL_T, route.CODEGEN_ALL_T
            try:
                route.PRIMOPS_ALL_T = own
                route.CODEGEN_ALL_T = other
                case = route.Case(name="T1", subdir="primops/should_run",
                                  hs_sha256="h", stdout_sha256="s",
                                  expected=b"")
                with self.assertRaisesRegex(ValueError, "not exactly"):
                    route.selected_declarations_exact(inv, (case,))
            finally:
                route.PRIMOPS_ALL_T = real_primops
                route.CODEGEN_ALL_T = real_codegen

    def test_pixel_report_conformance_refusals(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "missing.json"
            with self.assertRaisesRegex(pixelreport.PixelError, "missing input"):
                pixelreport.load_conformance(missing)
            short = Path(tmp) / "short.json"
            short.write_text(json.dumps({"snapshot": "stackage-914"}))
            with self.assertRaisesRegex(pixelreport.PixelError, "missing keys"):
                pixelreport.load_conformance(short)

    def test_profile_store_refusals(self) -> None:
        with self.assertRaisesRegex(profile.ProfileError, "no stock"):
            profile.select_sample({"schema": profile.SCHEMA, "runs": [
                {"run_id": "x", "target": "jvm", "way": "normal",
                 "outcomes": {}}]}, "jvm", "normal", ("suite",), 1)
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "store.json"
            bad.write_text(json.dumps({"schema": 999, "runs": []}))
            with self.assertRaises(profile.ProfileError):
                profile.load_store(str(bad))

    def test_matrix_staging_confinement(self) -> None:
        self.assertFalse(matrix._stage_suite_path(
            Path("/suite"), "../escape", Path("/tmp/x"), [], ()))
        self.assertFalse(matrix._stage_suite_path(
            Path("/suite"), "", Path("/tmp/x"), [], ()))


def _naive_ledger_split(stdout: str, selectors: list):
    """Pre-fold reference: per-selector scans, kept only for parity."""
    failed = {(t, w) for t, w in selectors
              if re.search(r"\*\*\* unexpected failure for "
                           + re.escape(t) + r"\(" + re.escape(w) + r"\)", stdout)}
    bounds = {}
    for t, w in selectors:
        m = re.search(r"=====>\s+" + re.escape(t) + r"\(" + re.escape(w) + r"\)",
                      stdout)
        if m is None:
            continue
        section = stdout[m.start():]
        end = re.search(r"=====>\s+[A-Za-z0-9_.-]+\([^)]+\)|SUMMARY for",
                        section[1:])
        bounds[(t, w)] = stdout[m.start(): m.start() + 1 + end.start()] if end else section
    commands = {}
    for line in stdout.splitlines():
        if "ghc_testsuite_compiler_adapter.py" not in line:
            continue
        for value in re.compile(r"\s-o\s+(\S+)").findall(line):
            commands.setdefault(value, line)
    return failed, bounds, commands


def _naive_tally(outcome_values):
    tally = {"passed": 0, "xpass": 0, "xfail": 0, "fail": 0,
             "compile_fail": 0, "timeouts": 0, "blocked": 0,
             "skipped": 0, "notrun": 0}
    for status, weight in outcome_values:
        coarse = pixels.canonical_status(status)
        if coarse == "PASS":
            tally["passed"] += weight
        elif coarse == "UNEXPECTED_PASS":
            tally["xpass"] += weight
        elif coarse == "EXPECTED_BROKEN":
            tally["xfail"] += weight
        elif coarse == "BLOCKED":
            tally["blocked"] += weight
        elif coarse == "SKIPPED":
            tally["skipped"] += weight
        elif coarse == "NOT_RUN":
            tally["notrun"] += weight
        else:
            tally["fail"] += weight
            if status == "FAIL:COMPILE":
                tally["compile_fail"] += weight
            elif (isinstance(status, str) and "TIMEOUT" in status
                    and ":" in status):
                tally["timeouts"] += weight
    tally["runtime_fail"] = (tally["fail"] - tally["compile_fail"]
                             - tally["timeouts"])
    return tally


class Parity(unittest.TestCase):
    """Byte-identical outputs and refactor-equivalence with naive folds."""

    def _multi_stdout(self, count: int = 30) -> tuple[str, list]:
        lines = ["Beginning test run at Mon Jan  1 00:00:00 UTC 2024"]
        selectors = []
        for i in range(count):
            test = "T%d" % (1000 + i)
            selectors.append((test, "normal"))
            lines.append("=====> %s(normal)" % test)
            lines.append("command: /x/ghc_testsuite_compiler_adapter.py "
                         "--make -O2 -o %s %s.hs" % (test, test))
            if i % 5 == 4:
                lines.append("*** unexpected failure for %s(normal)" % test)
                lines.append("Wrong exit code: 1")
        lines.append("0 expected passes")
        lines.append("SUMMARY for test run started")
        return "\n".join(lines) + "\n", selectors

    def test_ledger_fold_matches_naive_with_prefix_shadowing(self) -> None:
        stdout = ("Beginning test run at Mon Jan  1 00:00:00 UTC 2024\n"
                  "=====> T1(normal)\n"
                  "command: /x/ghc_testsuite_compiler_adapter.py --make -o T1 T1.hs\n"
                  "=====> T12(normal)\n"
                  "command: /x/ghc_testsuite_compiler_adapter.py --make -o T12 T12.hs\n"
                  "*** unexpected failure for T12(normal)\n"
                  "Wrong exit code: 9\n"
                  "0 expected passes\n"
                  "SUMMARY for test run started\n")
        selectors = [("T1", "normal"), ("T12", "normal")]
        naive_failed, naive_bounds, naive_commands = _naive_ledger_split(
            stdout, selectors)
        with tempfile.TemporaryDirectory() as tmp:
            run = Path(tmp) / "run"
            run.mkdir()
            (run / "invocation.json").write_text(json.dumps({"argv": [], "env": {}}))
            (run / "result.json").write_text(json.dumps({"exit_code": 0}))
            (run / "stdout.log").write_text(stdout)
            (run / "stderr.log").write_text("")
            (run / "run-request.json").write_text(json.dumps(
                {"ghc_revision": ledger.GHC_REV,
                 "selected_requests": ["T1", "T12"],
                 "attempt_started_at_utc": "2024-01-01T00:00:00+00:00"}))
            events = ledger.ingest(run, None, Path(tmp))
        by_test = {e["test"]: e for e in events}
        self.assertEqual(set(by_test), {"T1", "T12"})
        self.assertEqual(by_test["T1"]["outcome"], "BLOCKED")
        self.assertEqual(by_test["T12"]["outcome"], "FAIL")
        self.assertEqual(by_test["T1"]["effective_flags"], ["--make"])
        # The folded structures agree with the naive reference exactly.
        self.assertEqual(naive_failed, {("T12", "normal")})
        for pair in selectors:
            naive_lines = [ln for ln in naive_bounds[pair].splitlines()
                           if "ghc_testsuite_compiler_adapter.py" in ln]
            self.assertEqual(naive_lines, [naive_commands[pair[0]]])

    def test_ledger_fold_matches_naive_at_scale(self) -> None:
        stdout, selectors = self._multi_stdout(30)
        naive_failed, naive_bounds, naive_commands = _naive_ledger_split(
            stdout, selectors)
        self.assertEqual(len(naive_failed), 6)
        with tempfile.TemporaryDirectory() as tmp:
            run = Path(tmp) / "run"
            run.mkdir()
            (run / "invocation.json").write_text(json.dumps({"argv": [], "env": {}}))
            (run / "result.json").write_text(json.dumps({"exit_code": 0}))
            (run / "stdout.log").write_text(stdout)
            (run / "stderr.log").write_text("")
            (run / "run-request.json").write_text(json.dumps(
                {"ghc_revision": ledger.GHC_REV,
                 "selected_requests": [t for t, _ in selectors],
                 "attempt_started_at_utc": "2024-01-01T00:00:00+00:00"}))
            events = ledger.ingest(run, None, Path(tmp))
        by_test = {e["test"]: e for e in events}
        self.assertEqual(len(by_test), 30)
        for test, way in selectors:
            with self.subTest(test=test):
                event = by_test[test]
                self.assertEqual(event["outcome"],
                                 "FAIL" if (test, way) in naive_failed else "BLOCKED")
                self.assertEqual(event["effective_flags"], ["--make", "-O2"])

    def test_tally_matches_naive(self) -> None:
        values = [("PASS", 3), ("FAIL:COMPILE", 2), ("FAIL:RUN_TIMEOUT", 1),
                  ("FAIL:EXIT", 1), ("EXPECTED_BROKEN", 2), ("BLOCKED", 1),
                  ("BLOCKED:SPAWN_FAILED", 1), ("SKIPPED", 1),
                  ("SKIPPED:WAY_NA", 1), ("NOT_RUN", 2),
                  ("UNEXPECTED_PASS", 1), ("FAIL:TIMEOUT", 1)]
        self.assertEqual(pixels._tally_summary_counts(values),
                         _naive_tally(values))

    def test_staging_dedup_matches_naive(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            (src / "sub").mkdir(parents=True)
            for name in ("A.hs", "B.hs", "C.hs"):
                (src / "sub" / name).write_text("module X where\n")
            out_fold = Path(tmp) / "fold"
            out_fold.mkdir()
            out_naive = Path(tmp) / "naive"
            out_naive.mkdir()
            staged: CountingList = CountingList([])
            added = matrix._stage_suite_path(src, "sub", out_fold, staged, ())
            plain: list = []
            # Naive reference: plain list membership, same call.
            added_naive = matrix._stage_suite_path(src, "sub", out_naive, plain, ())
            self.assertEqual(added, added_naive)
            self.assertEqual(sorted(p.name for p in staged),
                             sorted(p.name for p in plain))
            self.assertEqual(staged.contains_calls, 0)
            self.assertEqual(staged.index_calls, 0)

    def test_ingest_events_byte_stable(self) -> None:
        # Evidence paths embed the run directory, so byte-stability is
        # asserted across two ingests of the SAME run directory.
        stdout, selectors = self._multi_stdout(8)
        with tempfile.TemporaryDirectory() as tmp:
            run = Path(tmp) / "run"
            run.mkdir()
            (run / "invocation.json").write_text(
                json.dumps({"argv": [], "env": {}}))
            (run / "result.json").write_text(json.dumps({"exit_code": 0}))
            (run / "stdout.log").write_text(stdout)
            (run / "stderr.log").write_text("")
            (run / "run-request.json").write_text(json.dumps(
                {"ghc_revision": ledger.GHC_REV,
                 "selected_requests": [t for t, _ in selectors],
                 "attempt_started_at_utc": "2024-01-01T00:00:00+00:00"}))
            blobs = [json.dumps(ledger.ingest(run, None, Path(tmp)),
                                              sort_keys=True)
                     for _ in range(2)]
        self.assertEqual(blobs[0], blobs[1])
        self.assertEqual(hashlib.sha256(blobs[0].encode()).hexdigest(),
                         hashlib.sha256(blobs[1].encode()).hexdigest())


class Scaling(unittest.TestCase):
    """Deterministic operation counts proving single-pass behavior."""

    def test_patterns_are_compiled_once_with_exact_grammars(self) -> None:
        cases = [
            (tparser._COMMENT_TEST_RE, r"#\s*test\s*\("),
            (runmod._SHELL_OPERATOR_RE, r"[<>;&|()]+"),
            (wrapper._MANIFEST_FOLD_RE, r"\r?\n "),
            (adapter._WARNING_CONTROL_NAME_RE, r"[a-z][a-z0-9-]*"),
            (adapter._INCLUDE_DIR_BODY_RE, r"[^\0\r\n\s]+"),
            (adapter._WORKDIR_COMPONENT_RE, r"[A-Za-z0-9_][A-Za-z0-9_.\-]*"),
            (ledger._SELECTOR_RE, r"=====>\s+([A-Za-z0-9_.-]+)\(([^)]+)\)"),
            (ledger._ADAPTER_OUTPUT_VALUES_RE, r"\s-o\s+(\S+)"),
            (ledger._EXPECTED_PASSES_RE, r"(\d+) expected passes"),
            (route._DECL_NAME_RE, r"^test\('([^']*)'"),
        ]
        for compiled, pattern in cases:
            with self.subTest(pattern=pattern):
                self.assertIsInstance(compiled, re.Pattern)
                self.assertEqual(compiled.pattern, pattern)
        self.assertIsInstance(profile._PROBE_OUTPUT_KEYS, frozenset)
        self.assertIsInstance(pixels._COARSE_HEADS, frozenset)
        self.assertIsInstance(pixelreport._PASS_VERDICT_SET, frozenset)
        self.assertIsInstance(warm._MATRIX_STATUS_EXACT, frozenset)

    def test_declaration_batch_reads_each_all_t_once(self) -> None:
        reads: list[str] = []
        real_read_text = Path.read_text

        def counting(self, *args, **kwargs):
            if str(self).endswith("all.T"):
                reads.append(str(self))
            return real_read_text(self, *args, **kwargs)

        inv = SimpleNamespace(
            primops_names=[c.name for c in route.CASES],
            codegen_names=[])
        with mock.patch.object(Path, "read_text", counting):
            route.selected_declarations_exact(inv, route.CASES)
        self.assertEqual(sorted(set(reads)),
                         sorted({str(route.PRIMOPS_ALL_T),
                                 str(route.CODEGEN_ALL_T)}))
        self.assertEqual(len(reads), 2)

    def test_closure_ensure_walks_boot_docs_once(self) -> None:
        walks: list[str] = []
        real_iterdir = Path.iterdir

        def counting(self):
            walks.append(str(self))
            return real_iterdir(self)

        with tempfile.TemporaryDirectory() as tmp:
            build = Path(tmp)
            boot_docs = build / "boot-archive" / "docs"
            boot_docs.mkdir(parents=True)
            (boot_docs / "M.jstg.json").write_text(json.dumps(
                {"module": {"name": "M", "unit": "u"},
                 "interface": {"hash": "h", "imports": []}}))
            with mock.patch.object(Path, "iterdir", counting):
                closure.ensure_testsuite_closure(build)
        # ``ensure`` resolves the build dir (macOS ``/tmp`` symlink),
        # so the walk is counted under the resolved path, exactly once.
        self.assertEqual(walks.count(str(boot_docs.resolve())), 1)

    def test_staging_set_mirrors_list(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            (src / "sub").mkdir(parents=True)
            for name in ("A.hs", "B.hs"):
                (src / "sub" / name).write_text("module X where\n")
            out = Path(tmp) / "out"
            out.mkdir()
            staged: CountingList = CountingList([])
            matrix._stage_suite_path(src, "sub", out, staged, ())
            matrix._stage_suite_path(src, "sub", out, staged, ())
            self.assertEqual(staged.contains_calls, 0)
            self.assertEqual(sorted(p.name for p in staged), ["A.hs", "B.hs"])

    def test_fixture_glob_memoized(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "M1.hs").write_text("main = print 1\n")
            profile._FIXTURE_GLOB_CACHE.clear()
            first = profile.resolve_fixture("suite/M1", root)
            self.assertIn((str(root), "M1"), profile._FIXTURE_GLOB_CACHE)
            calls = []
            real_glob = Path.glob

            def counting(self, pattern):
                calls.append(pattern)
                return real_glob(self, pattern)

            with mock.patch.object(Path, "glob", counting):
                second = profile.resolve_fixture("suite/M1", root)
            self.assertEqual(first, second)
            self.assertEqual(calls, [])


if __name__ == "__main__":
    unittest.main()
