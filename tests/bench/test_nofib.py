# SPDX-License-Identifier: Apache-2.0
"""nofib harness tests: discovery, verdicts, sandboxing, cleanup, report.

Covers ``scripts/run_nofib.py``: Makefile/PROG_ARGS/stdin/golden discovery
on the real Nix-store nofib tree, ``status == 0 and ended is None``
enforcement, credential stripping, sandboxed native/JVM launches, nested
child-session cleanup on timeout, baseline-report integrity, and an
end-to-end native+GHC-JVM byte-identical smoke run.
"""
from __future__ import annotations

import json
import os
import shutil
import signal
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import run_nofib as nofib  # noqa: E402

REPORT = ROOT / "docs" / "reports" / "NOFIB-BASELINE.md"
RESULTS_JSON = ROOT / "docs" / "reports" / "nofib-baseline.json"

IMAGINARY_15 = (
    "bernouilli", "digits-of-e1", "digits-of-e2", "exp3_8", "gen_regexps",
    "integrate", "kahan", "paraffins", "primes", "queens", "rfib", "tak",
    "wheel-sieve1", "wheel-sieve2", "x2n1",
)


def nofib_available() -> bool:
    try:
        nofib.discover_nofib_root(None)
        return True
    except FileNotFoundError:
        return False


def sandbox_available() -> bool:
    return (
        sys.platform == "darwin"
        and Path("/usr/bin/sandbox-exec").is_file()
    )


def full_backend_available() -> bool:
    from compile_adapters import BUILD_ROOT  # noqa: PLC0415
    return (
        shutil.which("ghc") is not None
        and shutil.which("java") is not None
        and (BUILD_ROOT / "jvm" / "compiler").is_dir()
    )


class DiscoveryTests(unittest.TestCase):
    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_discovers_all_fifteen_imaginary(self) -> None:
        root = nofib.discover_nofib_root(None)
        benches = nofib.discover_benchmarks(root, ("imaginary",))
        self.assertEqual(
            sorted(b.name for b in benches), sorted(IMAGINARY_15))

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_discovers_four_categories(self) -> None:
        root = nofib.discover_nofib_root(None)
        benches = nofib.discover_benchmarks(root)
        cats = {b.category for b in benches}
        self.assertEqual(cats, {"imaginary", "spectral", "shootout", "real"})
        counts = {}
        for b in benches:
            counts[b.category] = counts.get(b.category, 0) + 1
        self.assertEqual(counts["imaginary"], 15)
        self.assertEqual(counts["shootout"], 8)
        self.assertGreater(counts["spectral"], 40)
        self.assertGreater(counts["real"], 20)

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_explicit_root_and_parent(self) -> None:
        root = nofib.discover_nofib_root(None)
        self.assertEqual(nofib.discover_nofib_root(root), root)
        self.assertEqual(nofib.discover_nofib_root(root.parent), root)
        with self.assertRaises(FileNotFoundError):
            nofib.discover_nofib_root("/tmp/does-not-exist-nofib")

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_hartel_group_expands(self) -> None:
        root = nofib.discover_nofib_root(None)
        benches = nofib.discover_benchmarks(root, ("spectral",))
        names = [b.name for b in benches]
        self.assertIn("hartel/wang", names)
        self.assertIn("hartel/typecheck", names)
        self.assertNotIn("hartel", names)
        eff = [b.name for b in nofib.discover_benchmarks(root, ("real",))]
        self.assertIn("eff/CS", eff)
        self.assertNotIn("eff", eff)


class MakefileParsingTests(unittest.TestCase):
    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_prog_opts_and_srcs(self) -> None:
        root = nofib.discover_nofib_root(None)
        by_name = {b.name: b for b in nofib.discover_benchmarks(root)}
        tak = by_name["tak"]
        self.assertEqual(tak.make["fast_opts"], ["31", "16", "8"])
        self.assertEqual(tak.make["norm_opts"], ["35", "17", "8"])
        queens = by_name["queens"]
        self.assertEqual(queens.make["fast_opts"], ["12"])
        self.assertEqual(
            by_name["paraffins"].make["srcs"], ["Main.hs"])
        self.assertEqual(by_name["hidden"].make["prog_args"],
                         ["+RTS", "-K1m", "-RTS"])
        self.assertEqual(by_name["simple"].make["hc_opts"], ["-H110m"])

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_goldens_and_stdin(self) -> None:
        root = nofib.discover_nofib_root(None)
        by_name = {b.name: b for b in nofib.discover_benchmarks(root)}
        tak_dir = by_name["tak"].directory
        fast = nofib.golden_for(tak_dir, "tak", "fast")
        self.assertIsNotNone(fast)
        assert fast is not None
        self.assertEqual(fast.name, "tak.faststdout")
        norm = nofib.golden_for(tak_dir, "tak", "norm")
        assert norm is not None
        self.assertEqual(norm.name, "tak.stdout")
        rsa_dir = by_name["rsa"].directory
        fast_stdin = nofib.stdin_for(rsa_dir, "rsa", "fast", by_name["rsa"].make)
        self.assertIsNotNone(fast_stdin)
        assert fast_stdin is not None
        self.assertEqual(fast_stdin.name, "rsa.faststdin")
        norm_stdin = nofib.stdin_for(rsa_dir, "rsa", "norm", by_name["rsa"].make)
        assert norm_stdin is not None
        self.assertEqual(norm_stdin.name, "rsa.stdin")

    def test_speed_resolution_fallback(self) -> None:
        make = {"fast_opts": None, "norm_opts": ["80"],
                "slow_opts": ["150"], "prog_args": []}
        mode, args = nofib.resolve_speed_args(make, "fast")
        self.assertEqual((mode, args), ("norm_opts", ["80"]))
        mode, args = nofib.resolve_speed_args(make, "norm")
        self.assertEqual((mode, args), ("norm_opts", ["80"]))
        mode, args = nofib.resolve_speed_args(
            {"fast_opts": None, "norm_opts": None, "slow_opts": None,
             "prog_args": []}, "fast")
        self.assertEqual((mode, args), ("none", []))

    def test_rts_split(self) -> None:
        prog, rts = nofib.split_rts_args(["+RTS", "-K1m", "-RTS"])
        self.assertEqual((prog, rts), ([], ["-K1m"]))
        prog, rts = nofib.split_rts_args(["25"])
        self.assertEqual((prog, rts), (["25"], []))
        prog, rts = nofib.split_rts_args(["a", "+RTS", "-H1m", "-RTS", "b"])
        self.assertEqual((prog, rts), (["a", "b"], ["-H1m"]))

    def test_nplusk_and_cpp_detection(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            nplusk = tmpdir / "A.hs"
            nplusk.write_text("f (n+1) (x:xs) = x : f n xs\nf 0 [] = []\n",
                              encoding="utf-8")
            arith = tmpdir / "B.hs"
            arith.write_text("g xs = map (n+1) xs\nmain = print 1\n",
                             encoding="utf-8")
            pragma = tmpdir / "C.hs"
            pragma.write_text("{{-# LANGUAGE CPP #-}}\nmain = print 1\n",
                              encoding="utf-8")
            cpp = tmpdir / "D.hs"
            cpp.write_text("{{-# LANGUAGE CPP #-}}\n#define fail ioError\n"
                           "main = print 1\n", encoding="utf-8")
            self.assertEqual(nofib.detect_source_flags([nplusk]), (True, False))
            self.assertEqual(nofib.detect_source_flags([arith]), (False, False))
            self.assertEqual(nofib.detect_source_flags([pragma]), (False, False))
            self.assertEqual(nofib.detect_source_flags([cpp]), (False, True))

    def test_select_unknown_rejected(self) -> None:
        root = None
        if nofib_available():
            root = nofib.discover_nofib_root(None)
            benches = nofib.discover_benchmarks(root, ("imaginary",))
            with self.assertRaises(SystemExit):
                nofib.select_benchmarks(benches, ["no-such-benchmark"])
            selected = nofib.select_benchmarks(benches, ["tak", "queens"])
            self.assertEqual(sorted(b.name for b in selected),
                             ["queens", "tak"])

    def test_data_farm_entries(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            (base / "runtime_files").mkdir()
            (base / "runtime_files" / "houses.plate").write_text(
                "data", encoding="utf-8")
            (base / "Main.hs").write_text("main = print 1\n", encoding="utf-8")
            (base / "prog.stdin").write_text("in\n", encoding="utf-8")
            (base / "prog.stdout").write_text("out\n", encoding="utf-8")
            entries = nofib.farm_entries({"roots": [base]})
            self.assertEqual([e.name for e in entries], ["runtime_files"])

    def test_excluded_srcs_honored(self) -> None:
        if not nofib_available():
            self.skipTest("nofib tree not in Nix store")
        root = nofib.discover_nofib_root(None)
        by_name = {b.name: b for b in nofib.discover_benchmarks(root)}
        self.assertIn("Bah.hs", by_name["fulsom"].make["excluded_srcs"])
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(
                by_name["fulsom"], Path(tmp) / "stage")
            names = [p.name for p in plan["hs_files"]]
            self.assertNotIn("Bah.hs", names)
            self.assertIn("Main.hs", names)
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(
                by_name["infer"], Path(tmp) / "stage")
            names = [p.name for p in plan["hs_files"]]
            self.assertNotIn("TestTerm.hs", names)
            self.assertNotIn("TestType.hs", names)

    def test_main_preferred_over_srcs_order(self) -> None:
        if not nofib_available():
            self.skipTest("nofib tree not in Nix store")
        root = nofib.discover_nofib_root(None)
        by_name = {b.name: b for b in nofib.discover_benchmarks(root)}
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(
                by_name["compress"], Path(tmp) / "stage",
            )
            assert plan["main"] is not None
            self.assertEqual(plan["main"].name, "Main.hs")


class VerdictTests(unittest.TestCase):
    def test_ok_byte_identical_with_golden(self) -> None:
        verdict = nofib.decide(0, None, b"42\n", 0, None, b"42\n", b"42\n")
        self.assertTrue(verdict["ok"])
        self.assertTrue(verdict["byte_identical"])
        self.assertEqual(verdict["status"], nofib.OK_STATUS)
        self.assertEqual(verdict["golden_match"], "pass")

    def test_ok_without_golden(self) -> None:
        verdict = nofib.decide(0, None, b"42\n", 0, None, b"42\n", None)
        self.assertTrue(verdict["ok"])
        self.assertEqual(verdict["golden_match"], "n/a")

    def test_nonzero_exit_rejected_despite_match(self) -> None:
        verdict = nofib.decide(0, None, b"42\n", 1, None, b"42\n", None)
        self.assertFalse(verdict["ok"])
        self.assertFalse(verdict["byte_identical"])
        self.assertIn("jvm-run-failed", verdict["status"])

    def test_timeout_rejected_despite_match(self) -> None:
        verdict = nofib.decide(0, None, b"42\n", 0, "timeout", b"42\n", None)
        self.assertFalse(verdict["ok"])
        self.assertFalse(verdict["byte_identical"])

    def test_native_failure_rejected(self) -> None:
        verdict = nofib.decide(1, None, b"", 0, None, b"", None)
        self.assertFalse(verdict["ok"])
        self.assertIn("native-run-failed", verdict["status"])

    def test_stdout_mismatch_reports_offset(self) -> None:
        verdict = nofib.decide(0, None, b"abc", 0, None, b"abd", None)
        self.assertFalse(verdict["ok"])
        self.assertFalse(verdict["byte_identical"])
        self.assertIn("first-diff=2", verdict["blocker"])

    def test_golden_mismatch_blocks(self) -> None:
        verdict = nofib.decide(0, None, b"43\n", 0, None, b"43\n", b"42\n")
        self.assertFalse(verdict["ok"])
        self.assertTrue(verdict["byte_identical"])
        self.assertEqual(verdict["golden_match"], "fail")
        self.assertIn("golden-mismatch", verdict["status"])


class CredentialStrippingTests(unittest.TestCase):
    def test_sanitize_env_strips_credentials(self) -> None:
        env = {
            "PATH": "/usr/bin:/bin",
            "HOME": "/tmp/home",
            "NOFIB_TEST_SECRET": "s3cr3t",
            "GITHUB_TOKEN": "tok",
            "MY_PASSWORD": "pw",
            "AWS_SECRET_ACCESS_KEY": "key",
            "NIX_CONFIG": "access-tokens = x",
            "LANG": "C",
        }
        out = nofib.sanitize_env(env)
        self.assertEqual(out.get("PATH"), "/usr/bin:/bin")
        for key in out:
            self.assertNotIn("SECRET", key.upper())
            self.assertNotIn("TOKEN", key.upper())
            self.assertNotIn("PASSWORD", key.upper())
        self.assertNotIn("NIX_CONFIG", out)

    def test_child_subprocess_sees_no_credentials(self) -> None:
        marker = "NOFIB_TEST_SECRET_XYZ"
        saved = os.environ.get(marker)
        os.environ[marker] = "s3cr3t-value"
        try:
            proc = nofib.run_tracked(
                ["/usr/bin/env"], cwd=Path(tempfile.gettempdir()),
                env=nofib.child_env(), timeout=30.0,
            )
            self.assertEqual(proc.returncode, 0)
            self.assertNotIn(b"s3cr3t-value", proc.stdout)
            self.assertNotIn(marker.encode(), proc.stdout)
        finally:
            if saved is None:
                del os.environ[marker]
            else:
                os.environ[marker] = saved

    def test_jvm_argv_carries_required_flags(self) -> None:
        argv = nofib.jvm_argv("java", Path("/tmp/program.jar"))
        for flag in ("-Xrs", "-Dghcjvm.reexec.granted=1",
                     "--enable-native-access=ALL-UNNAMED", "-Xmx1g"):
            self.assertIn(flag, argv)
        self.assertIn("-jar", argv)
        self.assertEqual(argv[-1], "/tmp/program.jar")


class DriverResilienceTests(unittest.TestCase):
    def test_dead_note_detection(self) -> None:
        self.assertTrue(nofib._is_driver_dead_note(
            "batch driver write failed: [Errno 32] Broken pipe"))
        self.assertTrue(nofib._is_driver_dead_note(
            "batch driver exited (EOF on stdout)"))
        self.assertFalse(nofib._is_driver_dead_note(
            "batch driver refused: link-refused: ..."))
        self.assertFalse(nofib._is_driver_dead_note(
            "prune: reachable binding is missing: ..."))
        self.assertFalse(nofib._is_driver_dead_note("some other failure"))

    def test_broken_pipe_restarts_once(self) -> None:
        from compile_adapters import CompileFailed  # noqa: PLC0415

        class DeadDriver:
            def compile(self, *_args: object) -> dict:
                raise CompileFailed("batch driver write failed: [Errno 32]")

        class FreshDriver:
            def __init__(self) -> None:
                self.calls = 0

            def compile(self, *_args: object) -> dict:
                self.calls += 1
                return {"status": "ok"}

        fresh = FreshDriver()
        holder = {"java": "java", "driver": DeadDriver(), "restarts": 0,
                  "max_restarts": 3}
        with mock.patch.object(nofib, "_start_fresh_driver",
                               return_value=fresh) as start:
            response, note, restarted = nofib._driver_compile(
                holder, holder["driver"], "t", [], Path("/tmp/x.jar"))
        self.assertEqual(start.call_count, 1)
        self.assertTrue(restarted)
        self.assertEqual(response, {"status": "ok"})
        self.assertIsNone(note)
        self.assertEqual(holder["restarts"], 1)
        self.assertIs(holder["driver"], fresh)

    def test_restart_cap_exhausted(self) -> None:
        from compile_adapters import CompileFailed  # noqa: PLC0415

        class DeadDriver:
            def compile(self, *_args: object) -> dict:
                raise CompileFailed("batch driver write failed: [Errno 32]")

        holder = {"java": "java", "driver": DeadDriver(), "restarts": 3,
                  "max_restarts": 3}
        with mock.patch.object(nofib, "_start_fresh_driver") as start:
            response, note, restarted = nofib._driver_compile(
                holder, holder["driver"], "t", [], Path("/tmp/x.jar"))
        self.assertEqual(start.call_count, 0)
        self.assertFalse(restarted)
        self.assertIsNone(response)
        assert note is not None
        self.assertIn("write failed", note)

    def test_error_response_never_restarts(self) -> None:
        holder = {"java": "java", "driver": mock.Mock(), "restarts": 0,
                  "max_restarts": 3}
        holder["driver"].compile.return_value = {
            "status": "link-refused", "message": "nope"}
        with mock.patch.object(nofib, "_start_fresh_driver") as start:
            response, note, restarted = nofib._driver_compile(
                holder, holder["driver"], "t", [], Path("/tmp/x.jar"))
        self.assertEqual(start.call_count, 0)
        self.assertFalse(restarted)
        self.assertEqual(response, {"status": "link-refused",
                                    "message": "nope"})
        self.assertIsNone(note)


class SandboxedLaunchTests(unittest.TestCase):
    @unittest.skipUnless(sandbox_available(), "macOS sandbox-exec required")
    def test_native_launch_sandboxed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "home"
            home.mkdir()
            record, _ms = nofib.launch_program(
                ["/bin/echo", "nofib-ok"], readable=[],
                stdin_path=None, timeout=30.0, cpu_seconds=30,
                jdk=None, home=home,
            )
        self.assertEqual(record.status, 0)
        self.assertIsNone(record.ended)
        self.assertEqual(record.stdout, b"nofib-ok\n")

    @unittest.skipUnless(sandbox_available(), "macOS sandbox-exec required")
    def test_stdin_wrapper_delivers_stdin(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            home = tmpdir / "home"
            home.mkdir()
            stdin_file = tmpdir / "input.txt"
            stdin_file.write_text("hello-stdin\n", encoding="utf-8")
            record, _ms = nofib.launch_program(
                ["/bin/cat"], readable=[stdin_file],
                stdin_path=stdin_file, timeout=30.0, cpu_seconds=30,
                jdk=None, home=home,
            )
        self.assertEqual(record.status, 0)
        self.assertIsNone(record.ended)
        self.assertEqual(record.stdout, b"hello-stdin\n")

    @unittest.skipUnless(sandbox_available(), "macOS sandbox-exec required")
    def test_run_cwd_preserves_relative_layout(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            home = tmpdir / "home"
            home.mkdir()
            base = tmpdir / "base"
            data = base / "runtime_files"
            data.mkdir(parents=True)
            (data / "animals").write_text("bear\n", encoding="utf-8")
            record, _ms = nofib.launch_program(
                ["/bin/cat", "runtime_files/animals"], readable=[base],
                stdin_path=None, run_cwd=base,
                timeout=30.0, cpu_seconds=30, jdk=None, home=home,
            )
        self.assertEqual(record.status, 0)
        self.assertIsNone(record.ended)
        self.assertEqual(record.stdout, b"bear\n")

    @unittest.skipUnless(sandbox_available(), "macOS sandbox-exec required")
    def test_failed_run_recorded_honestly(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "home"
            home.mkdir()
            record, _ms = nofib.launch_program(
                ["/bin/cat", "/nonexistent-nofib-file"], readable=[],
                stdin_path=None, timeout=30.0, cpu_seconds=30,
                jdk=None, home=home,
            )
        self.assertNotEqual(record.status, 0)
        verdict = nofib.decide(record.status, record.ended, record.stdout,
                               0, None, b"", None)
        self.assertFalse(verdict["ok"])


class ChildCleanupTests(unittest.TestCase):
    def test_outer_timeout_kills_nested_session(self) -> None:
        before = set(nofib._ACTIVE_CHILD_PGIDS)
        with self.assertRaises(subprocess.TimeoutExpired):
            nofib.run_tracked(
                ["/bin/sleep", "300"], cwd=Path(tempfile.gettempdir()),
                env=nofib.child_env(), timeout=2.0,
            )
        self.assertEqual(set(nofib._ACTIVE_CHILD_PGIDS), before)

    def test_terminate_tracked_groups_sigterm_then_sigkill(self) -> None:
        proc = subprocess.Popen(["/bin/sleep", "300"], start_new_session=True)
        try:
            nofib._ACTIVE_CHILD_PGIDS.add(proc.pid)
            nofib.terminate_tracked_groups(grace=1.0)
            proc.wait(timeout=10.0)
            self.assertIsNotNone(proc.poll())
            with self.assertRaises(OSError):
                os.killpg(proc.pid, 0)
        finally:
            nofib._ACTIVE_CHILD_PGIDS.discard(proc.pid)
            if proc.poll() is None:
                proc.kill()
                proc.wait()

    def test_signal_handler_clears_children(self) -> None:
        proc = subprocess.Popen(["/bin/sleep", "300"], start_new_session=True)
        try:
            nofib._ACTIVE_CHILD_PGIDS.add(proc.pid)
            with self.assertRaises(SystemExit) as ctx:
                nofib._handle_termination(signal.SIGTERM, None)
            self.assertEqual(ctx.exception.code, 128 + signal.SIGTERM)
            proc.wait(timeout=10.0)
            self.assertIsNotNone(proc.poll())
        finally:
            nofib._ACTIVE_CHILD_PGIDS.discard(proc.pid)
            if proc.poll() is None:
                proc.kill()
                proc.wait()


class StagingTests(unittest.TestCase):
    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_stage_tak(self) -> None:
        root = nofib.discover_nofib_root(None)
        bench = next(
            b for b in nofib.discover_benchmarks(root, ("imaginary",))
            if b.name == "tak")
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(bench, Path(tmp) / "stage")
            self.assertIsNotNone(plan["main"])
            assert plan["main"] is not None
            self.assertEqual(plan["main"].name, "Main.hs")
            self.assertEqual(plan["c_files"], [])
            self.assertEqual(plan["roots"], [plan["base"]])
            flags, needs_nplusk, needs_xcpp = nofib.language_flags(
                plan, bench.make.get("text", ""))
            self.assertEqual(flags, [])
            self.assertFalse(needs_nplusk)
            self.assertFalse(needs_xcpp)

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_stage_group_child_keeps_parent_layout(self) -> None:
        root = nofib.discover_nofib_root(None)
        bench = next(
            b for b in nofib.discover_benchmarks(root, ("spectral",))
            if b.name == "hartel/wang")
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(
                bench, Path(tmp) / "stage", group=True)
            assert plan["main"] is not None
            self.assertTrue((plan["base"] / "Main.hs").is_file())
            # `#include "../Fast2haskell.hs"` must resolve from the base.
            self.assertTrue((plan["main"].parent.parent
                             / "Fast2haskell.hs").is_file())
            self.assertEqual(len(plan["roots"]), 2)

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_stage_multi_module_rsa(self) -> None:
        root = nofib.discover_nofib_root(None)
        bench = next(
            b for b in nofib.discover_benchmarks(root, ("real",))
            if b.name == "rsa")
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(bench, Path(tmp) / "stage")
            names = sorted(p.name for p in plan["hs_files"])
            self.assertEqual(names, ["Main.hs", "NofibUtils.hs", "Rsa.hs"])


class ReportIntegrityTests(unittest.TestCase):
    def _load(self) -> dict:
        self.assertTrue(
            RESULTS_JSON.is_file(),
            f"campaign JSON missing: {RESULTS_JSON} "
            "(run scripts/run_nofib.py first)")
        self.assertTrue(
            REPORT.is_file(), f"baseline report missing: {REPORT}")
        with RESULTS_JSON.open(encoding="utf-8") as fh:
            return json.load(fh)

    def test_report_covers_all_fifteen_imaginary(self) -> None:
        campaign = self._load()
        names = [r["benchmark"] for r in campaign["results"]]
        for expected in IMAGINARY_15:
            self.assertIn(expected, names,
                          f"imaginary benchmark {expected} missing from results")
        text = REPORT.read_text(encoding="utf-8")
        for expected in IMAGINARY_15:
            self.assertIn(expected, text)

    def test_summary_counts_match_results(self) -> None:
        campaign = self._load()
        summary = campaign["summary"]
        for category, cell in summary.items():
            rows = [r for r in campaign["results"]
                    if r["category"] == category]
            self.assertEqual(cell["discovered"], len(rows))
            self.assertEqual(
                cell["passed"], sum(1 for r in rows if r.get("ok")))
            self.assertEqual(
                cell["native_compiled"],
                sum(1 for r in rows
                    if r["native_compile"].get("status") == "ok"))
            self.assertEqual(
                cell["jvm_compiled"],
                sum(1 for r in rows
                    if r["jvm_compile"].get("status") == "ok"))

    def test_report_tables_match_json(self) -> None:
        campaign = self._load()
        text = REPORT.read_text(encoding="utf-8")
        for record in campaign["results"]:
            self.assertIn(record["benchmark"], text)
            self.assertIn(record["status"], text)
        for category in campaign["summary"]:
            self.assertIn(category, text)

    def test_ok_means_byte_identical(self) -> None:
        campaign = self._load()
        for record in campaign["results"]:
            if record.get("ok"):
                self.assertTrue(
                    record.get("byte_identical"),
                    f"{record['benchmark']}: ok without byte-identical")
                self.assertEqual(record.get("status"), nofib.OK_STATUS)
            else:
                self.assertTrue(
                    record.get("blocker"),
                    f"{record['benchmark']}: failed without a blocker")

    def test_provenance_pins_present(self) -> None:
        campaign = self._load()
        provenance = campaign["provenance"]
        for key in ("native_ghc", "jvm_version", "machine", "profile",
                    "nofib_root"):
            self.assertIn(key, provenance)
            self.assertTrue(provenance[key],
                            f"provenance {key} is empty")
        text = REPORT.read_text(encoding="utf-8")
        self.assertIn("INV-COMP-003", text)
        self.assertIn("INV-TEST-002", text)


class EndToEndTests(unittest.TestCase):
    @unittest.skipUnless(full_backend_available(),
                         "native GHC + built JVM backend required")
    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_tak_native_and_jvm_byte_identical(self) -> None:
        from compile_adapters import FullBackendDriver  # noqa: PLC0415
        root = nofib.discover_nofib_root(None)
        bench = next(
            b for b in nofib.discover_benchmarks(root, ("imaginary",))
            if b.name == "tak")
        with tempfile.TemporaryDirectory(prefix="nofib-e2e-") as tmp:
            tmpdir = Path(tmp)
            work_root = tmpdir / "work"
            home = tmpdir / "home"
            work_root.mkdir()
            home.mkdir()
            java = shutil.which("java") or "java"
            _, jdk = nofib.resolve_java(java)
            driver = FullBackendDriver(java=java)
            try:
                driver.start()
                record = nofib.run_benchmark(
                    bench, speed="fast", forks=1,
                    ghc=shutil.which("ghc") or "ghc",
                    java=java, jdk=jdk,
                    driver=driver, work_root=work_root,
                    home=home, run_timeout=120.0, compile_timeout=600.0,
                )
            finally:
                try:
                    driver.stop()
                except Exception:  # noqa: BLE001
                    pass
        self.assertEqual(record["native_compile"].get("status"), "ok")
        self.assertEqual(record["jvm_compile"].get("status"), "ok")
        self.assertTrue(record.get("byte_identical"),
                        f"e2e stdout diverged: {record.get('blocker')}")
        self.assertEqual(record.get("status"), nofib.OK_STATUS)
        self.assertEqual(record.get("golden_match"), "pass")


if __name__ == "__main__":
    unittest.main()
