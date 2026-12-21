# SPDX-License-Identifier: Apache-2.0
"""nofib harness tests: discovery, verdicts, sandboxing, cleanup, report.

Covers ``scripts/run_nofib.py``: Makefile/PROG_ARGS/stdin/golden discovery
on the real Nix-store nofib tree, ``status == 0 and ended is None``
enforcement, credential stripping, sandboxed native/JVM launches, nested
child-session cleanup on timeout, baseline-report integrity, and an
end-to-end native+GHC-JVM byte-identical smoke run.
"""
from __future__ import annotations

import contextlib
import hashlib
import io
import json
import os
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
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
            cpp.write_text("{-# LANGUAGE CPP #-}\n#define fail ioError\n"
                           "main = print 1\n", encoding="utf-8")
            bare_cpp = tmpdir / "D2.hs"
            bare_cpp.write_text("#define fail ioError\n"
                                "main = print 1\n", encoding="utf-8")
            self.assertEqual(nofib.detect_source_flags([nplusk]), (True, False))
            self.assertEqual(nofib.detect_source_flags([arith]), (False, False))
            self.assertEqual(nofib.detect_source_flags([pragma]), (False, False))
            # A file that enables CPP for itself (LANGUAGE pragma) is
            # self-sufficient: the global flag would only break sibling
            # modules (``real/hpg`` ``Main.lhs`` string gaps), so it must
            # not trigger ``-XCPP``. A bare directive with no pragma does.
            self.assertEqual(nofib.detect_source_flags([cpp]), (False, False))
            self.assertEqual(
                nofib.detect_source_flags([bare_cpp]), (False, True))

    def test_cpp_heuristic_ignores_non_directives(self) -> None:
        # Only real preprocessor directives (``#`` + if/ifdef/ifndef/elif/
        # else/endif/include/define/undef) enable ``-XCPP``. ``#`` inside
        # string literals, LaTeX ``#1`` parameters, shebangs, and option
        # pragmas never do: the flag is program-wide, and CPP's
        # backslash-newline splicing would otherwise break the string gaps
        # of sibling modules (``real/hpg``, ``real/mkhprog``).
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            string_hash = tmpdir / "StringHash.hs"
            string_hash.write_text(
                "module StringHash where\n"
                "mac = \"#define FOO 1\"\n"
                "tex = \"\\\\newcommand{\\\\lpage}[3]\\n  #1#2#3}\"\n"
                "main = putStrLn (mac ++ tex)\n",
                encoding="utf-8")
            self.assertEqual(
                nofib.detect_source_flags([string_hash]), (False, False))
            latex = tmpdir / "Latex.hs"
            latex.write_text(
                "module Latex where\n"
                "page = unlines\n"
                "  [ \"\\\\newcommand{\\\\lpage}[3]\"\n"
                "  , \"  #1#2#3}\"\n"
                "  ]\n",
                encoding="utf-8")
            self.assertEqual(
                nofib.detect_source_flags([latex]), (False, False))
            shebang = tmpdir / "Run.hs"
            shebang.write_text(
                "#!/usr/bin/env runhaskell\nmain = print 1\n",
                encoding="utf-8")
            self.assertEqual(
                nofib.detect_source_flags([shebang]), (False, False))
            for keyword in ("if", "ifdef", "ifndef", "elif", "else",
                            "endif", "include", "define", "undef"):
                directive = tmpdir / f"Directive{keyword}.hs"
                directive.write_text(
                    f"#  {keyword}"
                    f"{' <vector>' if keyword == 'include' else ''}"
                    f"{' FOO' if keyword in ('ifdef', 'ifndef', 'define') else ''}\n"
                    "main = print 1\n",
                    encoding="utf-8")
                self.assertEqual(
                    nofib.detect_source_flags([directive]), (False, True),
                    f"directive #{keyword} must trigger -XCPP")

    def test_support_exports_table(self) -> None:
        # Every support-export entry names a real unit, real modules, and
        # list flags; unknown benchmarks export nothing (the driver refusal
        # then names the gap exactly instead of a silent empty program).
        self.assertTrue(nofib._SUPPORT_EXPORTS)
        for bench_id, batches in nofib._SUPPORT_EXPORTS.items():
            self.assertTrue(batches, bench_id)
            for unit_id, store_glob, src_subdir, modules, extra_flags in batches:
                self.assertIn("-", unit_id, bench_id)
                self.assertTrue(modules, bench_id)
                self.assertIsInstance(extra_flags, list, bench_id)
        with tempfile.TemporaryDirectory() as tmp:
            docs, names, note = nofib.export_support_jstg(
                "imaginary/tak", "frontend",
                Path(tmp) / "support", Path(tmp) / "obj", 5.0)
            self.assertEqual((docs, names, note), ([], [], None))
        self.assertIsNone(
            nofib._support_source_root("*-no-such-unit-xyz-src"))

    def test_identifier_apostrophe_not_char_literal(self) -> None:
        # In Haskell an apostrophe preceded by an identifier character is
        # part of the identifier (``f'``), never a character literal: the
        # stray ``'`` must not swallow the following ``{- ... -}`` block
        # comment, and a stray quote must never span a newline either.
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            primed = tmpdir / "Primed.hs"
            primed.write_text(
                "f' x = x\n"
                "{- #include <vector> -}\n"
                "main = print (f' 1)\n",
                encoding="utf-8")
            self.assertEqual(
                nofib.detect_source_flags([primed]), (False, False))
            stripped = nofib._strip_haskell_block_comments(
                primed.read_text(encoding="utf-8"))
            self.assertNotIn("#include", stripped)
            self.assertIn("f' x = x", stripped)
            stray = tmpdir / "Stray.hs"
            stray.write_text(
                "'\n"
                "{- #include <vector> -}\n"
                "main = print 1\n",
                encoding="utf-8")
            self.assertEqual(
                nofib.detect_source_flags([stray]), (False, False))
            self.assertNotIn(
                "#include",
                nofib._strip_haskell_block_comments(
                    stray.read_text(encoding="utf-8")))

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
        for flag in ("-Xrs", "-Dghcjvm.reexec.xrs=true",
                     "--enable-native-access=ALL-UNNAMED", "-Xmx1g"):
            self.assertIn(flag, argv)
        self.assertNotIn("-Dghcjvm.reexec.granted=1", argv)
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
    def test_seeded_run_dir_allows_program_outputs(self) -> None:
        # maillist shape: read ``runtime_files/fast``, write
        # ``runtime_files/fast.tex`` next to it. The seeded copy plus the
        # scoped write allow lets the write succeed.
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            home = tmpdir / "home"
            home.mkdir()
            base = tmpdir / "base"
            data = base / "runtime_files"
            data.mkdir(parents=True)
            (data / "fast").write_text("bear\n", encoding="utf-8")
            rundir = nofib.seed_run_dir({"base": base},
                                        tmpdir / "runs" / "fork0")
            record, _ms = nofib.launch_program(
                ["/bin/bash", "-c",
                 "IFS= read -r line < runtime_files/fast; "
                 "echo \"$line\" > runtime_files/fast.tex"],
                readable=[base, rundir], stdin_path=None, run_cwd=rundir,
                timeout=30.0, cpu_seconds=30, jdk=None, home=home,
                sandbox_extra=(
                    f'(allow file-write* (subpath "{rundir}"))',),
            )
            tex = rundir / "runtime_files" / "fast.tex"
            self.assertTrue(tex.is_file())
            self.assertEqual(tex.read_bytes(), b"bear\n")
        self.assertEqual(record.status, 0)
        self.assertIsNone(record.ended)
        self.assertEqual(record.stdout, b"")

    @unittest.skipUnless(sandbox_available(), "macOS sandbox-exec required")
    def test_staged_tree_denies_program_outputs_by_default(self) -> None:
        # Without the scoped write allow, program outputs next to the
        # inputs stay denied (deny-default confinement is intact): the
        # maillist failure mode, pinned at the harness layer.
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            home = tmpdir / "home"
            home.mkdir()
            base = tmpdir / "base"
            data = base / "runtime_files"
            data.mkdir(parents=True)
            (data / "fast").write_text("bear\n", encoding="utf-8")
            record, _ms = nofib.launch_program(
                ["/bin/bash", "-c", "echo bear > runtime_files/fast.tex"],
                readable=[base], stdin_path=None, run_cwd=base,
                timeout=30.0, cpu_seconds=30, jdk=None, home=home,
            )
            self.assertNotEqual(record.status, 0)
            self.assertFalse((data / "fast.tex").exists())

    @unittest.skipUnless(sandbox_available(), "macOS sandbox-exec required")
    def test_scoped_write_allow_confines_to_own_run_dir(self) -> None:
        # With the write allow scoped to one (side, fork) run directory,
        # writes inside that directory succeed while writes to the staged
        # tree or a sibling run directory stay denied: per-(side, fork)
        # isolation holds at the sandbox layer, not just by naming.
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            home = tmpdir / "home"
            home.mkdir()
            stage = tmpdir / "stage"
            (stage / "runtime_files").mkdir(parents=True)
            (stage / "runtime_files" / "fast").write_text(
                "bear\n", encoding="utf-8")
            plan = {"base": stage}
            native_dir = nofib.seed_run_dir(
                plan, tmpdir / "runs" / "run-native-0")
            allow_write_dir = jvm_dir = nofib.seed_run_dir(
                plan, tmpdir / "runs" / "run-jvm-0")
            allow = (f'(allow file-write* (subpath "{allow_write_dir}"))',)
            record, _ms = nofib.launch_program(
                ["/bin/bash", "-c",
                 "IFS= read -r line < runtime_files/fast; "
                 "echo \"$line\" > runtime_files/fast.tex"],
                readable=[stage, jvm_dir], stdin_path=None,
                run_cwd=jvm_dir,
                timeout=30.0, cpu_seconds=30, jdk=None, home=home,
                sandbox_extra=allow,
            )
            self.assertEqual(record.status, 0)
            self.assertEqual(
                (jvm_dir / "runtime_files" / "fast.tex").read_bytes(),
                b"bear\n")
            for outside in (stage / "runtime_files" / "fast.tex",
                            native_dir / "runtime_files" / "fast.tex"):
                denied, _ms = nofib.launch_program(
                    ["/bin/bash", "-c",
                     f"echo bear > {shlex.quote(str(outside))}"],
                    readable=[stage, native_dir, jvm_dir],
                    stdin_path=None, run_cwd=jvm_dir,
                    timeout=30.0, cpu_seconds=30, jdk=None, home=home,
                    sandbox_extra=allow,
                )
                self.assertNotEqual(denied.status, 0)
                self.assertFalse(outside.exists())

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


class MaillistStagingTests(unittest.TestCase):
    """``real/maillist`` input staging and argv<->golden contract (W5-4).

    The campaign recorded ``golden-mismatch:stdout=9900B:golden=11600B``
    with byte-identical native/JVM output. The staged input is the genuine
    30-byte upstream ``runtime_files/fast`` (no synthetic input is ever
    generated for maillist); both sides printed the program's own
    ``Can't read`` handler because ``runtime_files/fast.tex`` could not be
    created next to the input. These tests pin the genuine input and the
    argv<->golden byte contract the writable run-farm fix preserves.
    """

    def _maillist(self) -> nofib.NofibBenchmark:
        root = nofib.discover_nofib_root(None)
        return next(
            b for b in nofib.discover_benchmarks(root, ("real",))
            if b.name == "maillist")

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_maillist_staged_input_is_upstream(self) -> None:
        bench = self._maillist()
        upstream = (bench.directory / "runtime_files" / "fast").read_bytes()
        self.assertEqual(
            upstream, b"Name1\nAddress1\nCity1\nCountry1\n",
            "upstream runtime_files/fast changed; re-diagnose maillist")
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(bench, Path(tmp) / "stage",
                                         group=True)
            staged = plan["base"] / "runtime_files" / "fast"
            self.assertTrue(staged.is_file())
            self.assertEqual(staged.read_bytes(), upstream)

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_maillist_campaign_layout_exposes_data_farm(self) -> None:
        bench = self._maillist()
        mode, args = nofib.resolve_speed_args(bench.make, "fast")
        self.assertEqual(args, ["runtime_files/fast"])
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(bench, Path(tmp) / "stage",
                                         group=True)
            farm = sorted(p.name for p in nofib.farm_entries(plan))
            self.assertEqual(farm, ["runtime_files", "src"])

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_maillist_golden_shape_embeds_argv(self) -> None:
        # Main.hs prompts (``putStr "\\nFile to be converted: "`` and the
        # ``Conversion completed; file <fn>.tex written.`` /
        # ``Goodbye!`` tails): with ``args == ["runtime_files/fast"]``,
        # one replicateM_ iteration is 116 bytes, hence 11600 for 100.
        bench = self._maillist()
        golden = (bench.directory / "maillist.faststdout").read_bytes()
        self.assertEqual(len(golden), 11600)
        _, args = nofib.resolve_speed_args(bench.make, "fast")
        self.assertEqual(len(args), 1)
        prompt = b"\nFile to be converted: "
        completion = (b"\nConversion completed; file "
                      + args[0].encode("utf-8") + b".tex written.\n")
        goodbye = b"\nGoodbye!\n"
        iteration = prompt + completion + prompt + goodbye
        self.assertEqual(len(iteration), 116)
        self.assertEqual(golden, iteration * 100)

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_maillist_write_blocked_signature_is_9900(self) -> None:
        # When ``runtime_files/fast.tex`` cannot be created, the Main.hs
        # ``catch`` handler prints ``Can't read <fn>; try again.`` and the
        # tail call prints the goodbye prompt: 99 bytes per iteration, so
        # a fully write-blocked run prints exactly 9900 bytes on either
        # side. Pins the failure signature; not a golden edit.
        bench = self._maillist()
        _, args = nofib.resolve_speed_args(bench.make, "fast")
        prompt = b"\nFile to be converted: "
        blocked = (prompt + b"\nCan't read " + args[0].encode("utf-8")
                   + b"; try again.\n" + prompt + b"\nGoodbye!\n")
        self.assertEqual(len(blocked), 99)
        self.assertEqual(len(blocked) * 100, 9900)


class RunFarmTests(unittest.TestCase):
    """Private writable run directories (W5-4 maillist fix)."""

    def _mini_bench(self, tmpdir: Path, with_data: bool) -> nofib.NofibBenchmark:
        src = tmpdir / "src"
        src.mkdir(exist_ok=True)
        (src / "Main.hs").write_text(
            "module Main where\nmain = print 1\n", encoding="utf-8")
        if with_data:
            data = src / "runtime_files"
            data.mkdir(exist_ok=True)
            (data / "fast").write_text("Name1\n", encoding="utf-8")
        make = {"fast_opts": ["1"], "norm_opts": None,
                "slow_opts": None, "prog_args": [],
                "srcs": None, "excluded_srcs": [],
                "hc_opts": [], "stdin_file": None, "text": ""}
        return nofib.NofibBenchmark(
            category="imaginary", name="mini", directory=src, make=make)

    def test_seed_run_dir_mirrors_staged_base(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "base"
            (base / "runtime_files").mkdir(parents=True)
            (base / "runtime_files" / "fast").write_text(
                "Name1\n", encoding="utf-8")
            (base / "Main.hs").write_text("module Main where\n",
                                          encoding="utf-8")
            seeded = nofib.seed_run_dir({"base": base},
                                        tmpdir / "runs" / "fork0")
            self.assertEqual(
                (seeded / "runtime_files" / "fast").read_bytes(), b"Name1\n")
            self.assertTrue((seeded / "Main.hs").is_file())

    def test_seed_run_dir_is_owner_writable_and_stage_untouched(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "base"
            (base / "runtime_files").mkdir(parents=True)
            fast = base / "runtime_files" / "fast"
            fast.write_text("Name1\n", encoding="utf-8")
            fast.chmod(0o444)
            base.chmod(0o555)
            (base / "runtime_files").chmod(0o555)
            seeded = nofib.seed_run_dir({"base": base},
                                        tmpdir / "runs" / "fork0")
            probe = seeded / "runtime_files" / "fast.tex"
            probe.write_text("out\n", encoding="utf-8")
            self.assertEqual(probe.read_bytes(), b"out\n")
            self.assertFalse((base / "runtime_files" / "fast.tex").exists())

    def test_seed_run_dir_returns_resolved_path(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "base"
            base.mkdir()
            seeded = nofib.seed_run_dir({"base": base},
                                        tmpdir / "runs" / "fork0")
            self.assertEqual(seeded, seeded.resolve())

    @staticmethod
    def _rec(body: bytes, status: int = 0) -> object:
        class FakeRec:
            pass
        rec = FakeRec()
        rec.status = status
        rec.ended = None
        rec.stdout = body
        rec.stderr = b""
        return rec

    def _run_with_mocks(self, tmpdir: Path, with_data: bool) -> tuple:
        from unittest import mock
        bench = self._mini_bench(tmpdir, with_data)

        def fake_native(ghc: str, plan: dict, extra: list[str],
                        hc_opts: list[str], out_bin: Path, obj_dir: Path,
                        timeout: float) -> dict:
            out_bin.write_bytes(b"bin")
            return {"status": "ok"}

        def fake_jvm(driver: object, bench_id: str, plan: dict,
                     extra: list[str], build_dir: Path, out_jar: Path,
                     timeout: float,
                     hc_opts: list[str] | None = None,
                     **_kwargs: object) -> dict:
            out_jar.write_bytes(b"jar")
            return {"status": "ok"}

        seen: list[dict] = []

        def fake_launch(*args: object, **kwargs: object) -> object:
            seen.append(dict(kwargs))
            return (RunFarmTests._rec(b"ok\n"), 10.0)

        with (
            mock.patch.object(nofib, "compile_native",
                              side_effect=fake_native),
            mock.patch.object(nofib, "compile_jvm",
                              side_effect=fake_jvm),
            mock.patch.object(nofib, "native_readable",
                              return_value=[]),
            mock.patch.object(nofib, "launch_program",
                              side_effect=fake_launch),
        ):
            record = nofib.run_benchmark(
                bench, speed="fast", forks=2, ghc="ghc", java="java",
                jdk=None, driver=mock.Mock(), work_root=tmpdir / "work",
                home=tmpdir / "home", run_timeout=30.0,
                # keep_work=True: the tests below assert on the seeded
                # per-fork run dirs after the call (not weakened).
                compile_timeout=60.0, keep_work=True)
        return record, seen

    def test_run_benchmark_seeds_per_fork_writable_dirs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record, seen = self._run_with_mocks(tmpdir, with_data=True)
            self.assertTrue(record["ok"])
            # Two native plus two JVM launches, each in its own (side, fork)
            # directory: 4 distinct writable run directories.
            self.assertEqual(len(seen), 4)
            cwds = [call["run_cwd"] for call in seen]
            self.assertEqual(len({str(c) for c in cwds}), 4)
            # ABBA fork interleaving: even fork native-then-JVM, odd fork
            # JVM-then-native.
            self.assertEqual(
                [Path(c).name for c in cwds],
                ["run-native-0", "run-jvm-0",
                 "run-jvm-1", "run-native-1"])
            for cwd in cwds:
                assert cwd is not None
                self.assertEqual(Path(cwd).parent.name, "runs")
                self.assertEqual(
                    (Path(cwd) / "runtime_files" / "fast").read_bytes(),
                    b"Name1\n")
            # The staged tree itself is never the run cwd.
            stage = tmpdir / "work" / "imaginary" / "mini" / "stage"
            for cwd in cwds:
                self.assertNotEqual(Path(cwd).resolve(),
                                    stage.resolve())
            # Each launch carries the scoped write allow for its own dir.
            for call in seen:
                cwd = call["run_cwd"]
                self.assertEqual(
                    call["sandbox_extra"],
                    (f'(allow file-write* (subpath "{cwd}"))',))
            self.assertEqual(record["run_cwd"], "staged")
            self.assertEqual(record["data_farm"], ["runtime_files"])

    def test_run_benchmark_native_outputs_do_not_leak_into_jvm_dirs(
            self) -> None:
        # The maillist shape: the native run writes ``fast.tex`` into its
        # cwd. The JVM run must not see it: each (side, fork) directory is
        # seeded fresh and never shared across sides.
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench = self._mini_bench(tmpdir, with_data=True)

            def fake_native(ghc: str, plan: dict, extra: list[str],
                            hc_opts: list[str], out_bin: Path,
                            obj_dir: Path, timeout: float) -> dict:
                out_bin.write_bytes(b"bin")
                return {"status": "ok"}

            def fake_jvm(driver: object, bench_id: str, plan: dict,
                         extra: list[str], build_dir: Path, out_jar: Path,
                         timeout: float,
                         hc_opts: list[str] | None = None,
                         **_kwargs: object) -> dict:
                out_jar.write_bytes(b"jar")
                return {"status": "ok"}

            jvm_saw_tex: list[bool] = []

            def fake_launch(*args: object, **kwargs: object) -> object:
                cwd = kwargs.get("run_cwd")
                assert cwd is not None
                name = Path(str(cwd)).name
                if name.startswith("run-native-"):
                    (Path(str(cwd)) / "runtime_files" / "fast.tex"
                     ).write_text("native\n", encoding="utf-8")
                elif name.startswith("run-jvm-"):
                    jvm_saw_tex.append(
                        (Path(str(cwd)) / "runtime_files" / "fast.tex"
                         ).exists())
                return (RunFarmTests._rec(b"ok\n"), 10.0)

            with (
                mock.patch.object(nofib, "compile_native",
                                  side_effect=fake_native),
                mock.patch.object(nofib, "compile_jvm",
                                  side_effect=fake_jvm),
                mock.patch.object(nofib, "native_readable",
                                  return_value=[]),
                mock.patch.object(nofib, "launch_program",
                                  side_effect=fake_launch),
            ):
                # keep_work=True: the assertions below inspect the
                # seeded per-fork run dirs after the call (not weakened).
                record = nofib.run_benchmark(
                    bench, speed="fast", forks=2, ghc="ghc", java="java",
                    jdk=None, driver=mock.Mock(), work_root=tmpdir / "work",
                    home=tmpdir / "home", run_timeout=30.0,
                    compile_timeout=60.0, keep_work=True)
            self.assertTrue(record["ok"])
            # Both JVM forks ran and neither saw the native output.
            self.assertEqual(jvm_saw_tex, [False, False])
            runs = tmpdir / "work" / "imaginary" / "mini" / "runs"
            for fork in (0, 1):
                self.assertTrue(
                    (runs / f"run-native-{fork}" / "runtime_files"
                     / "fast.tex").is_file())
                self.assertFalse(
                    (runs / f"run-jvm-{fork}" / "runtime_files"
                     / "fast.tex").exists())

    def test_run_benchmark_without_farm_keeps_no_cwd(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record, seen = self._run_with_mocks(tmpdir, with_data=False)
            self.assertTrue(record["ok"])
            self.assertEqual(len(seen), 4)
            for call in seen:
                self.assertIsNone(call["run_cwd"])
                self.assertEqual(call["sandbox_extra"], ())
            self.assertEqual(record["run_cwd"], "sandbox-work")


class CampaignWorkDirTests(unittest.TestCase):
    """Exercise the campaign teardown that runs after per-program cleanup."""

    def run_fixture(self, *, keep: bool, passed: bool) -> Path:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        work = base / "nofib-campaign"
        boot = base / "boot.jar"
        boot.write_bytes(b"original")
        combined = base / "ephemeral" / "combined.jar"
        combined.parent.mkdir()
        combined.write_bytes(b"combined")
        report = base / "results.json"

        def bench(item, *, work_root, keep_work, **kwargs):
            self.assertEqual(keep_work, keep)
            for name in ("build/program.jar", "runs/output"):
                path = work_root / item.category / item.name / name
                path.parent.mkdir(parents=True)
                path.write_bytes(item.name.encode())
            return {"category": item.category, "benchmark": item.name,
                    "native_compile": {"status": "ok"}, "jvm_compile": {"status": "ok"},
                    "ok": passed, "status": "ok" if passed else "blocked: stdout-mismatch"}

        fixtures = [SimpleNamespace(category="spectral", name="exact-reals"),
                    SimpleNamespace(category="shootout", name="pidigits")]
        argv = ["--use-exe-ghc", "--no-aot-cache", "--out", str(report),
                "--report", str(base / "results.md")]
        if keep:
            argv.append("--keep-work")
        output = io.StringIO()
        with contextlib.redirect_stdout(output), mock.patch.multiple(
            nofib, _USE_EXE_GHC=True, install_signal_handlers=mock.Mock(),
            set_frontend_opt_override=mock.Mock(), bridge_exe_ghc_env=mock.Mock(),
            resolve_exe_ghc=mock.Mock(), resolve_production_boot_jar=lambda: boot,
            ensure_combined_production_boot_jar=lambda: combined,
            discover_nofib_root=mock.Mock(return_value=base),
            discover_benchmarks=mock.Mock(return_value=fixtures),
            resolve_toolchain=mock.Mock(return_value="ghc"),
            resolve_java_for_variant=mock.Mock(return_value=("java", base)),
            run_benchmark=bench, collect_provenance=mock.Mock(return_value={}),
            git_provenance=dict, write_report=mock.Mock(),
        ), mock.patch.object(nofib.tempfile, "mkdtemp", return_value=str(work)):
            status = nofib.main(argv)
        self.assertEqual(status, 0 if passed else 1)
        rows = json.loads(report.read_text())["results"]
        self.assertEqual([row["ok"] for row in rows], [passed, passed])
        self.assertFalse(combined.parent.exists())
        self.assertEqual(boot.read_bytes(), b"original")
        if keep:
            self.assertTrue(work.exists())
            self.assertIn(str(work), output.getvalue())
        return work

    def test_regression_keep_work_preserves_both_program_jars(self) -> None:
        work = self.run_fixture(keep=True, passed=True)
        for key in ("spectral/exact-reals", "shootout/pidigits"):
            jar = work / key / "build/program.jar"
            self.assertEqual(jar.read_bytes(), Path(key).name.encode())

    def test_keep_work_preserves_diagnostics_on_mismatch(self) -> None:
        work = self.run_fixture(keep=True, passed=False)
        self.assertEqual((work / "shootout/pidigits/runs/output").read_bytes(), b"pidigits")

    def test_default_cleans_workspace_even_after_mismatch(self) -> None:
        for passed in (True, False):
            with self.subTest(passed=passed):
                self.assertFalse(self.run_fixture(keep=False, passed=passed).exists())


class WorkDirCleanupTests(unittest.TestCase):
    """Per-benchmark staging cleanup (WO-NOFIB-CLEANUP).

    By default (``keep_work=False``) the heavy ``build/`` and ``runs/``
    subdirectories are removed as each benchmark completes, while the
    staged tree and the in-memory JSON report record stay intact. With
    ``keep_work=True`` (``--keep-work``) they are preserved for
    post-mortem inspection. The shared AOT cache outside the benchmark
    work dir is never removed either way.
    """

    def _mini_bench(self, tmpdir: Path) -> nofib.NofibBenchmark:
        src = tmpdir / "src"
        src.mkdir(exist_ok=True)
        (src / "Main.hs").write_text(
            "module Main where\nmain = print 1\n", encoding="utf-8")
        data = src / "runtime_files"
        data.mkdir(exist_ok=True)
        (data / "fast").write_text("Name1\n", encoding="utf-8")
        make = {"fast_opts": ["1"], "norm_opts": None,
                "slow_opts": None, "prog_args": [],
                "srcs": None, "excluded_srcs": [],
                "hc_opts": [], "stdin_file": None, "text": ""}
        return nofib.NofibBenchmark(
            category="imaginary", name="mini", directory=src, make=make)

    @staticmethod
    def _rec(body: bytes = b"ok\n") -> object:
        class FakeRec:
            pass
        rec = FakeRec()
        rec.status = 0
        rec.ended = None
        rec.stdout = body
        rec.stderr = b""
        return rec

    def _run(self, tmpdir: Path, **kwargs: object) -> dict:
        bench = self._mini_bench(tmpdir)

        def fake_native(ghc: str, plan: dict, extra: list[str],
                        hc_opts: list[str], out_bin: Path, obj_dir: Path,
                        timeout: float) -> dict:
            out_bin.write_bytes(b"bin")
            return {"status": "ok"}

        def fake_jvm(driver: object, bench_id: str, plan: dict,
                     extra: list[str], build_dir: Path, out_jar: Path,
                     timeout: float,
                     hc_opts: list[str] | None = None,
                     **_kwargs: object) -> dict:
            out_jar.write_bytes(b"jar")
            return {"status": "ok"}

        def fake_launch(*args: object, **kwargs: object) -> object:
            return (self._rec(), 10.0)

        with (
            mock.patch.object(nofib, "compile_native",
                              side_effect=fake_native),
            mock.patch.object(nofib, "compile_jvm",
                              side_effect=fake_jvm),
            mock.patch.object(nofib, "native_readable",
                              return_value=[]),
            mock.patch.object(nofib, "launch_program",
                              side_effect=fake_launch),
        ):
            return nofib.run_benchmark(
                bench, speed="fast", forks=2, ghc="ghc", java="java",
                jdk=None, driver=mock.Mock(), work_root=tmpdir / "work",
                home=tmpdir / "home", run_timeout=30.0,
                compile_timeout=60.0, **kwargs)

    def test_default_removes_build_and_runs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = self._run(tmpdir)
            self.assertTrue(record["ok"])
            bench_work = tmpdir / "work" / "imaginary" / "mini"
            self.assertFalse((bench_work / "build").exists())
            self.assertFalse((bench_work / "runs").exists())
            # Lightweight staging and the report record stay intact.
            self.assertTrue((bench_work / "stage").is_dir())
            self.assertEqual(len(record["native_runs"]), 2)
            self.assertEqual(len(record["jvm_runs"]), 2)
            self.assertEqual(record["status"], nofib.OK_STATUS)

    def test_keep_work_preserves_build_and_runs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = self._run(tmpdir, keep_work=True)
            self.assertTrue(record["ok"])
            bench_work = tmpdir / "work" / "imaginary" / "mini"
            self.assertTrue((bench_work / "build" / "program_native").is_file())
            self.assertTrue((bench_work / "build" / "program.jar").is_file())
            self.assertTrue(
                (bench_work / "runs" / "run-native-0" / "runtime_files"
                 / "fast").is_file())
            self.assertTrue(
                (bench_work / "runs" / "run-jvm-1" / "runtime_files"
                 / "fast").is_file())

    def test_shared_aot_cache_never_removed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            external = tmpdir / "shared-aot"
            external.mkdir()
            shared_jar = external / "shared.jar"
            cache = external / "cache.aot"
            shared_jar.write_bytes(b"shared")
            cache.write_bytes(b"cache")
            record = self._run(
                tmpdir, keep_work=False,
                aot=(None, shared_jar, cache))
            self.assertTrue(record["ok"])
            self.assertTrue(shared_jar.is_file())
            self.assertTrue(cache.is_file())
            self.assertEqual(record["jvm_aot"]["cache"], str(cache))

    def test_keep_work_cli_flag_defaults_off(self) -> None:
        self.assertFalse(nofib.build_parser().parse_args([]).keep_work)
        self.assertTrue(
            nofib.build_parser().parse_args(["--keep-work"]).keep_work)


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
        for key in ("native_ghc_version", "frontend_ghc_profile",
                    "frontend_ghc_version", "jstg_abi", "rts_abi",
                    "machine_model", "host_model", "rts_entry",
                    "artifact_sha256"):
            self.assertIn(key, provenance, f"INV-COMP-003 pin {key} missing")
            self.assertTrue(provenance[key],
                            f"provenance {key} is empty")
        self.assertEqual(provenance["native_ghc_version"], "9.8.4")
        self.assertEqual(provenance["frontend_ghc_profile"], "stable-ghc-9.14")
        self.assertEqual(provenance["frontend_ghc_version"], "ghc-9.14")
        self.assertEqual(provenance["jstg_abi"], "jstg-2.2-draft")
        self.assertEqual(
            provenance.get("jstg_abi_java"), provenance["jstg_abi"])
        digests = provenance["artifact_sha256"]
        for label in ("ghc_jvm_frontend", "ghc_jvm_compiler_jar",
                      "ghc_jvm_rts_jar"):
            self.assertIn(label, digests)
            self.assertTrue(str(digests[label]).startswith("sha256:"),
                            f"{label} digest missing")
        text = REPORT.read_text(encoding="utf-8")
        self.assertIn("INV-COMP-003", text)
        self.assertIn("INV-TEST-002", text)
        self.assertIn("jstg-2.2-draft", text)
        self.assertIn("ghc-9.14", text)

    def test_passing_rows_carry_identical_fork_stdout_sha256(self) -> None:
        # Every passing record pins a 64-hex-char stdout_sha256 on ALL
        # native_runs and jvm_runs fork entries, and all forks within a
        # passing benchmark agree (deterministic across forks and
        # byte-identical between native and JVM).
        import re as _re
        campaign = self._load()
        passing = [r for r in campaign["results"] if r.get("ok")]
        self.assertGreater(len(passing), 0, "no passing benchmarks recorded")
        hex64 = _re.compile(r"^[0-9a-f]{64}$")
        for record in passing:
            forks = list(record.get("native_runs", []))
            forks += list(record.get("jvm_runs", []))
            self.assertGreater(
                len(forks), 0,
                f"{record['benchmark']}: passing without fork runs")
            seen = set()
            for fork in forks:
                digest = fork.get("stdout_sha256")
                self.assertIsInstance(
                    digest, str,
                    f"{record['benchmark']} fork {fork.get('fork')}: "
                    "stdout_sha256 missing")
                self.assertTrue(
                    hex64.match(digest),
                    f"{record['benchmark']} fork {fork.get('fork')}: "
                    f"stdout_sha256 {digest!r} is not 64 hex chars")
                seen.add(digest)
            self.assertEqual(
                len(seen), 1,
                f"{record['benchmark']}: fork stdout_sha256 values diverge")


    def test_medians_only_from_successful_forks(self) -> None:
        # Medians and ratios derive only from ``status == 0 and
        # ended is None`` forks (INV-TEST-002): a row with no
        # successful JVM forks carries ``jvm_ms_median is None`` and
        # ``ratio_jvm_native is None`` (likewise native), and a
        # non-null ratio appears only on ``ok`` rows.
        campaign = self._load()
        for record in campaign["results"]:
            name = record["benchmark"]
            for side in ("native", "jvm"):
                successful = [
                    run for run in record.get(f"{side}_runs", [])
                    if run.get("status") == 0
                    and run.get("ended") is None
                ]
                if not successful:
                    self.assertIsNone(
                        record.get(f"{side}_ms_median"),
                        f"{name}: no successful {side} forks but "
                        "median present")
            jvm_successful = [
                run for run in record.get("jvm_runs", [])
                if run.get("status") == 0 and run.get("ended") is None
            ]
            if not jvm_successful:
                self.assertIsNone(
                    record.get("ratio_jvm_native"),
                    f"{name}: no successful JVM forks but ratio present")
            if record.get("ratio_jvm_native") is not None:
                self.assertTrue(
                    record.get("ok"),
                    f"{name}: ratio present without ok")

    def test_ok_records_have_expected_fork_counts(self) -> None:
        # INV-TEST-003 (gpt-6-astra): an ``ok`` record with fewer forks
        # than the campaign ``forks`` must never pass (e.g. eff/VSM
        # stored with 1 fork under a 2-fork campaign).
        campaign = self._load()
        expected_forks = campaign["forks"]
        passing = [r for r in campaign["results"] if r.get("ok")]
        self.assertGreater(
            len(passing), 0, "no passing benchmarks recorded")
        for record in passing:
            name = record["benchmark"]
            self.assertEqual(
                len(record.get("native_runs", [])), expected_forks,
                f"{name}: ok with "
                f"{len(record.get('native_runs', []))} native runs, "
                f"expected {expected_forks}")
            self.assertEqual(
                len(record.get("jvm_runs", [])), expected_forks,
                f"{name}: ok with "
                f"{len(record.get('jvm_runs', []))} JVM runs, "
                f"expected {expected_forks}")

    def test_fork_verdicts_reproduce_stored_ok_and_status(self) -> None:
        # INV-TEST-003 (gpt-6-astra): re-evaluating
        # ``evaluate_verdict`` with ``forks=data["forks"]`` reproduces
        # the stored ``ok``/``status`` on every verdict-derived record.
        # Synthetic stdouts preserve only the stored equality relations
        # (byte-identical flag and golden_match) so the check exercises
        # fork completeness, per-fork success, and digest agreement
        # without materializing multi-megabyte outputs.
        campaign = self._load()
        expected_forks = campaign["forks"]
        for record in campaign["results"]:
            name = record["benchmark"]
            native_ok = (
                record.get("native_compile", {}).get("status") == "ok")
            jvm_ok = (
                record.get("jvm_compile", {}).get("status") == "ok")
            if not (native_ok and jvm_ok):
                # Compilation never reached the fork verdict; it must
                # never be stored as ok.
                self.assertFalse(
                    record.get("ok"),
                    f"{name}: compile-failed stored as ok")
                continue
            if record.get("byte_identical"):
                native_stdout = b"ok-sync"
                jvm_stdout = b"ok-sync"
            else:
                native_stdout = b"ok-sync"
                jvm_stdout = b"ok-DIFFERENT"
            golden_match = record.get("golden_match")
            if golden_match == "pass":
                golden = native_stdout
            elif golden_match == "fail":
                golden = b"golden-DIFFERENT"
            else:
                golden = None
            verdict = nofib.evaluate_verdict(
                native_runs=record.get("native_runs", []),
                jvm_runs=record.get("jvm_runs", []),
                forks=expected_forks,
                native_stdout=native_stdout,
                jvm_stdout=jvm_stdout,
                golden=golden,
            )
            self.assertEqual(
                verdict["ok"], record.get("ok"),
                f"{name}: re-evaluated ok={verdict['ok']} "
                f"({verdict.get('status')}) != stored ok={record.get('ok')} "
                f"({record.get('status')})")
            self.assertEqual(
                verdict["status"], record.get("status"),
                f"{name}: re-evaluated status={verdict['status']} "
                f"!= stored status={record.get('status')}")


class ClassDirHashTests(unittest.TestCase):
    def test_dir_classes_sha256_pins_sorted_class_entries(self) -> None:
        import hashlib as _hashlib
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "pkg").mkdir()
            (root / "pkg" / "B.class").write_bytes(b"bbb")
            (root / "A.class").write_bytes(b"aaa")
            (root / "notes.txt").write_text("ignored", encoding="utf-8")
            expected = _hashlib.sha256()
            for rel, body in (("A.class", b"aaa"), ("pkg/B.class", b"bbb")):
                expected.update(
                    f"{rel}:{_hashlib.sha256(body).hexdigest()}\n".encode())
            self.assertEqual(
                nofib._dir_classes_sha256(root),
                "sha256:" + expected.hexdigest())
            # Order-independent: rebuilt in reverse creation order.
            with tempfile.TemporaryDirectory() as tmp2:
                root2 = Path(tmp2)
                (root2 / "pkg").mkdir()
                (root2 / "A.class").write_bytes(b"aaa")
                (root2 / "pkg" / "B.class").write_bytes(b"bbb")
                self.assertEqual(
                    nofib._dir_classes_sha256(root2),
                    nofib._dir_classes_sha256(root))

    def test_dir_classes_sha256_empty_without_classes(self) -> None:
        import hashlib as _hashlib
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "notes.txt").write_text("no classes", encoding="utf-8")
            self.assertEqual(
                nofib._dir_classes_sha256(root),
                "sha256:" + _hashlib.sha256(b"").hexdigest())
            self.assertEqual(
                nofib._dir_classes_sha256(root / "does-not-exist"),
                "sha256:" + _hashlib.sha256(b"").hexdigest())

    def test_collect_provenance_includes_class_dir_hashes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            provenance = nofib.collect_provenance(
                "ghc", "java", None, Path(tmp))
            digests = provenance.get("artifact_sha256", {})
            for label in ("compiler_classes_sha256", "rts_classes_sha256"):
                self.assertIn(label, digests, f"{label} missing")
                self.assertTrue(
                    str(digests[label]).startswith("sha256:"),
                    f"{label} is not a sha256 digest: "
                    f"{digests[label]!r}")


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


def _fork_run(fork: int, body: bytes = b"ok\n", status: int = 0,
             ended: str | None = None, wall_ms: float = 10.0) -> dict:
    """Synthetic per-fork run record shaped like ``run_benchmark`` rows."""
    return {
        "fork": fork, "status": status, "ended": ended,
        "wall_ms": wall_ms, "stdout_bytes": len(body),
        "stdout_sha256": hashlib.sha256(body).hexdigest(),
        "stderr_tail": "",
    }


class ForkVerdictTests(unittest.TestCase):
    def test_all_forks_ok(self) -> None:
        verdict = nofib.evaluate_verdict(
            native_runs=[_fork_run(0), _fork_run(1)],
            jvm_runs=[_fork_run(0), _fork_run(1)],
            forks=2, native_stdout=b"ok\n", jvm_stdout=b"ok\n",
            golden=None,
        )
        self.assertTrue(verdict["ok"])
        self.assertEqual(verdict["status"], nofib.OK_STATUS)

    def test_second_fork_native_failure_rejected(self) -> None:
        verdict = nofib.evaluate_verdict(
            native_runs=[_fork_run(0), _fork_run(1, status=3)],
            jvm_runs=[_fork_run(0), _fork_run(1)],
            forks=2, native_stdout=b"ok\n", jvm_stdout=b"ok\n",
            golden=None,
        )
        self.assertFalse(verdict["ok"])
        self.assertNotEqual(verdict["status"], nofib.OK_STATUS)
        self.assertIn("native-run-failed", verdict["status"])
        self.assertIn("fork=1", verdict["blocker"])

    def test_second_fork_jvm_timeout_rejected(self) -> None:
        verdict = nofib.evaluate_verdict(
            native_runs=[_fork_run(0), _fork_run(1)],
            jvm_runs=[_fork_run(0), _fork_run(1, ended="timeout")],
            forks=2, native_stdout=b"ok\n", jvm_stdout=b"ok\n",
            golden=None,
        )
        self.assertFalse(verdict["ok"])
        self.assertIn("jvm-run-failed", verdict["status"])
        self.assertIn("fork=1", verdict["blocker"])

    def test_second_fork_stdout_mismatch_rejected(self) -> None:
        verdict = nofib.evaluate_verdict(
            native_runs=[_fork_run(0), _fork_run(1, body=b"ok\n")],
            jvm_runs=[_fork_run(0), _fork_run(1, body=b"EVIL\n")],
            forks=2, native_stdout=b"ok\n", jvm_stdout=b"ok\n",
            golden=None,
        )
        self.assertFalse(verdict["ok"])
        self.assertIn("stdout-mismatch", verdict["status"])
        self.assertIn("fork=1", verdict["blocker"])

    def test_incomplete_forks_rejected(self) -> None:
        verdict = nofib.evaluate_verdict(
            native_runs=[_fork_run(0)],
            jvm_runs=[_fork_run(0), _fork_run(1)],
            forks=2, native_stdout=b"ok\n", jvm_stdout=b"ok\n",
            golden=None,
        )
        self.assertFalse(verdict["ok"])
        self.assertIn("incomplete-forks", verdict["status"])

    def test_error_entry_rejected(self) -> None:
        bad = {"fork": 1, "error": "boom"}
        verdict = nofib.evaluate_verdict(
            native_runs=[_fork_run(0), bad],
            jvm_runs=[_fork_run(0), _fork_run(1)],
            forks=2, native_stdout=b"ok\n", jvm_stdout=b"ok\n",
            golden=None,
        )
        self.assertFalse(verdict["ok"])
        self.assertIn("native-run-failed", verdict["status"])

    def test_failed_runs_excluded_from_medians(self) -> None:
        runs = [_fork_run(0, wall_ms=10.0),
                _fork_run(1, status=1, wall_ms=999.0),
                {"fork": 2, "error": "boom"}]
        self.assertEqual(nofib._successful_ms(runs), [10.0])
        self.assertEqual(nofib._median(nofib._successful_ms(runs)), 10.0)
        self.assertIsNone(nofib._median(nofib._successful_ms(
            [_fork_run(0, status=2)])))


class RunBenchmarkRatioTests(unittest.TestCase):
    """``run_benchmark`` only reports medians/ratio after an ``ok`` verdict."""

    def _bench(self, tmpdir: Path) -> nofib.NofibBenchmark:
        src = tmpdir / "src"
        src.mkdir(exist_ok=True)
        (src / "Main.hs").write_text(
            "module Main where\nmain = print 1\n", encoding="utf-8")
        make = {"fast_opts": ["1"], "norm_opts": None,
                "slow_opts": None, "prog_args": [],
                "srcs": None, "excluded_srcs": [],
                "hc_opts": [], "stdin_file": None, "text": ""}
        return nofib.NofibBenchmark(
            category="imaginary", name="mini", directory=src, make=make)

    def _compiles(self) -> tuple[object, object]:
        def fake_native(ghc: str, plan: dict, extra: list[str],
                        hc_opts: list[str], out_bin: Path,
                        obj_dir: Path, timeout: float) -> dict:
            out_bin.write_bytes(b"bin")
            return {"status": "ok"}

        def fake_jvm(driver: object, bench_id: str, plan: dict,
                     extra: list[str], build_dir: Path, out_jar: Path,
                     timeout: float,
                     hc_opts: list[str] | None = None,
                     **_kwargs: object) -> dict:
            out_jar.write_bytes(b"jar")
            return {"status": "ok"}

        return fake_native, fake_jvm

    def _record(self, tmpdir: Path,
                launches: list[tuple[object, float]]) -> dict:
        bench = self._bench(tmpdir)
        fake_native, fake_jvm = self._compiles()
        queue = list(launches)

        def fake_launch(*args: object, **kwargs: object) -> object:
            return queue.pop(0)

        with (
            mock.patch.object(nofib, "compile_native",
                              side_effect=fake_native),
            mock.patch.object(nofib, "compile_jvm",
                              side_effect=fake_jvm),
            mock.patch.object(nofib, "native_readable",
                              return_value=[]),
            mock.patch.object(nofib, "launch_program",
                              side_effect=fake_launch),
        ):
            return nofib.run_benchmark(
                bench, speed="fast", forks=2, ghc="ghc", java="java",
                jdk=None, driver=mock.Mock(), work_root=tmpdir / "work",
                home=tmpdir / "home", run_timeout=30.0,
                compile_timeout=60.0)

    @staticmethod
    def _rec(body: bytes, status: int = 0) -> object:
        class FakeRec:
            pass
        rec = FakeRec()
        rec.status = status
        rec.ended = None
        rec.stdout = body
        rec.stderr = b""
        return rec

    def test_second_jvm_fork_failure_clears_median_and_ratio(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            # ABBA launch order: native-0, jvm-0, jvm-1 (failed), native-1.
            record = self._record(Path(tmp), [
                (self._rec(b"ok\n"), 10.0),
                (self._rec(b"ok\n"), 30.0),
                (self._rec(b"ok\n", status=1), 999.0),
                (self._rec(b"ok\n"), 20.0),
            ])
        self.assertIs(record["ok"], False)
        self.assertIsNone(record["jvm_ms_median"])
        self.assertIsNone(record["ratio_jvm_native"])

    def test_stdout_mismatch_clears_ratio(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            # ABBA launch order: native-0, jvm-0, jvm-1, native-1.
            record = self._record(Path(tmp), [
                (self._rec(b"same\n"), 10.0),
                (self._rec(b"different\n"), 30.0),
                (self._rec(b"different\n"), 40.0),
                (self._rec(b"same\n"), 20.0),
            ])
        self.assertIs(record["ok"], False)
        self.assertIsNone(record["ratio_jvm_native"])


class SanitizedEnvTests(unittest.TestCase):
    SECRET_VARS = ("AWS_SECRET_ACCESS_KEY", "GITHUB_TOKEN")

    def _install_secrets(self) -> dict[str, str | None]:
        saved = {key: os.environ.get(key) for key in self.SECRET_VARS}
        os.environ["AWS_SECRET_ACCESS_KEY"] = "s3cr3t-value"
        os.environ["GITHUB_TOKEN"] = "tok-value"
        return saved

    def _restore(self, saved: dict[str, str | None]) -> None:
        for key, value in saved.items():
            if value is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = value

    def test_scope_strips_and_restores(self) -> None:
        saved = self._install_secrets()
        try:
            with nofib._sanitized_process_env():
                for key in self.SECRET_VARS:
                    self.assertNotIn(key, os.environ)
                self.assertIn("PATH", os.environ)
            for key in self.SECRET_VARS:
                self.assertIn(key, os.environ)
        finally:
            self._restore(saved)

    def _expect_restored(self, saved: dict[str, str | None]) -> None:
        for key, value in saved.items():
            if value is None:
                self.assertNotIn(key, os.environ)
            else:
                self.assertEqual(os.environ.get(key), value)

    def test_start_fresh_driver_strips_secrets(self) -> None:
        seen: dict[str, str | None] = {}
        watched = (*self.SECRET_VARS, "PATH")

        class FakeDriver:
            def __init__(
                self, java: str | None = None,
                compiler_java_opts: object = (),
            ) -> None:
                self.java = java
                self.compiler_java_opts = list(
                    compiler_java_opts  # type: ignore[arg-type]
                )

            def start(self) -> None:
                seen.update(
                    {key: os.environ.get(key) for key in watched})

        saved = self._install_secrets()
        try:
            with mock.patch.object(nofib, "FullBackendDriver", FakeDriver):
                nofib._start_fresh_driver("java")
        finally:
            self._restore(saved)
        for key in self.SECRET_VARS:
            self.assertIsNone(seen[key])
        self.assertTrue(seen["PATH"])
        self._expect_restored(saved)

    def test_compile_and_restart_strip_secrets(self) -> None:
        from compile_adapters import CompileFailed  # noqa: PLC0415

        seen_compile: list[dict[str, str | None]] = []
        seen_start: dict[str, str | None] = {}
        watched = (*self.SECRET_VARS, "PATH")

        def snapshot() -> dict[str, str | None]:
            return {key: os.environ.get(key) for key in watched}

        class DeadDriver:
            def compile(self, *_args: object) -> dict:
                seen_compile.append(snapshot())
                raise CompileFailed("batch driver write failed: [Errno 32]")

        class FreshDriver:
            def __init__(
                self, java: str | None = None,
                compiler_java_opts: object = (),
            ) -> None:
                self.java = java
                self.compiler_java_opts = list(
                    compiler_java_opts  # type: ignore[arg-type]
                )

            def start(self) -> None:
                seen_start.update(snapshot())

            def compile(self, *_args: object) -> dict:
                seen_compile.append(snapshot())
                return {"status": "ok"}

        saved = self._install_secrets()
        try:
            holder: dict = {"java": "java", "driver": DeadDriver(),
                            "restarts": 0, "max_restarts": 3}
            with mock.patch.object(nofib, "FullBackendDriver", FreshDriver):
                response, note, restarted = nofib._driver_compile(
                    holder, holder["driver"], "t", [], Path("/tmp/x.jar"))
        finally:
            self._restore(saved)
        self.assertTrue(restarted)
        self.assertEqual(response, {"status": "ok"})
        self.assertIsNone(note)
        self.assertEqual(len(seen_compile), 2)
        for snap in seen_compile:
            for key in self.SECRET_VARS:
                self.assertIsNone(snap[key])
        for key in self.SECRET_VARS:
            self.assertIsNone(seen_start[key])
        self.assertTrue(seen_start["PATH"])
        self._expect_restored(saved)


class CommentAwareCppTests(unittest.TestCase):
    def _detect(self, text: str, suffix: str = ".hs") -> tuple[bool, bool]:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / f"Main{suffix}"
            path.write_text(text, encoding="utf-8")
            return nofib.detect_source_flags([path])

    def test_block_comment_include_ignored(self) -> None:
        text = ("{- From Sergey Mechveliani\n\n"
                "#include <vector>\n"
                "#include <algorithm>\n\n"
                "-}\n"
                "main = print 1\n")
        self.assertEqual(self._detect(text), (False, False))

    def test_nested_block_comment_ignored(self) -> None:
        text = ("{- outer {- inner #ifdef FOO -} still comment -}\n"
                "main = print 1\n")
        self.assertEqual(self._detect(text), (False, False))

    def test_pragma_preserved_without_cpp(self) -> None:
        text = "{-# LANGUAGE CPP #-}\nmain = print 1\n"
        self.assertEqual(self._detect(text), (False, False))

    def test_self_pragma_ifdef_needs_no_global_flag(self) -> None:
        # A file that enables CPP for itself is self-sufficient (GHC honors
        # the per-file pragma): the program-wide flag would only break
        # sibling modules that never used CPP (``real/hpg`` ``Main.lhs``
        # string gaps vs ``NofibUtils.hs``), so it must not trigger it.
        text = ("{-# LANGUAGE CPP #-}\n"
                "#ifdef FOO\n"
                "x = 1\n"
                "#endif\n"
                "main = print x\n")
        self.assertEqual(self._detect(text), (False, False))

    def test_directive_after_comment_still_triggers(self) -> None:
        text = ("{- a comment -}\n"
                "#define FOO 1\n"
                "main = print 1\n")
        self.assertEqual(self._detect(text), (False, True))

    def test_string_literal_with_comment_opener_safe(self) -> None:
        text = ('x = "{- not a comment -}"\n'
                "main = print x\n")
        self.assertEqual(self._detect(text), (False, False))

    def test_bird_track_prose_hash_ignored(self) -> None:
        text = ("Literate docs about #t values.\n"
                "> main = print 1\n")
        self.assertEqual(self._detect(text, ".lhs"), (False, False))

    def test_bird_track_directive_triggers(self) -> None:
        text = ("Docs.\n"
                "> #define FOO 1\n"
                "> main = print 1\n")
        self.assertEqual(self._detect(text, ".lhs"), (False, True))

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_cryptarithm1_needs_no_cpp(self) -> None:
        root = nofib.discover_nofib_root(None)
        by_name = {b.name: b for b in nofib.discover_benchmarks(root)}
        main = by_name["cryptarithm1"].directory / "Main.hs"
        self.assertEqual(nofib.detect_source_flags([main]), (False, False))


class HcOptsForwardingTests(unittest.TestCase):
    def test_split_rts_vs_compiler_flags(self) -> None:
        compiler, rts = nofib.split_hc_opts(
            ["-H110m", "-K1m", "-M500m", "-A1m", "-fno-warn-tabs",
             "-XBangPatterns", "-package", "containers"])
        self.assertEqual(rts, ["-H110m", "-K1m", "-M500m", "-A1m"])
        self.assertEqual(compiler, ["-fno-warn-tabs", "-XBangPatterns",
                                    "-package", "containers"])

    def test_jvm_frontend_gets_compiler_flags_not_rts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            main = tmpdir / "Main.hs"
            main.write_text("module Main where\nmain = print 1\n",
                            encoding="utf-8")
            plan = {"main": main, "base": tmpdir, "roots": [tmpdir],
                    "hs_files": [main], "c_files": [], "data": [],
                    "lhs_unlit": {}}
            build = tmpdir / "build"
            (build / "jstg").mkdir(parents=True)
            out_jar = build / "program.jar"
            captured: dict[str, list[str]] = {}

            def fake_tracked(argv: list[str], **kwargs: object) -> object:
                captured["argv"] = argv
                (build / "jstg" / "Main.jstg.json").write_text(
                    "{}", encoding="utf-8")
                return subprocess.CompletedProcess(argv, 0, b"", b"")

            def fake_driver_compile(*args: object) -> tuple[object, object, bool]:
                (build / "raw_program.jar").write_bytes(b"jar")
                return {"status": "ok"}, None, False

            with (
                mock.patch.object(nofib, "resolve_frontend",
                                  return_value="/tmp/fake-frontend"),
                mock.patch.object(nofib, "run_tracked",
                                  side_effect=fake_tracked),
                mock.patch.object(nofib, "_driver_compile",
                                  side_effect=fake_driver_compile),
                mock.patch.object(
                    nofib, "package_self_contained_jar",
                    side_effect=lambda raw, out, **kw: out.write_bytes(b"jar")),
            ):
                result = nofib.compile_jvm(
                    mock.Mock(), "cat/bench", plan, ["-XCPP"], build,
                    out_jar, 60.0, ["-XBangPatterns", "-H110m"])
            self.assertEqual(result["status"], "ok")
            argv = captured["argv"]
            self.assertIn("-XCPP", argv)
            self.assertIn("-XBangPatterns", argv)
            self.assertNotIn("-H110m", argv)

    def test_run_benchmark_records_split_flags(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            src = tmpdir / "src"
            src.mkdir()
            (src / "Main.hs").write_text(
                "module Main where\nmain = print 1\n", encoding="utf-8")
            make = {"fast_opts": ["1"], "norm_opts": None,
                    "slow_opts": None, "prog_args": [],
                    "srcs": None, "excluded_srcs": [],
                    "hc_opts": ["-H110m", "-XBangPatterns"],
                    "stdin_file": None, "text": ""}
            bench = nofib.NofibBenchmark(
                category="imaginary", name="mini", directory=src, make=make)

            class FakeRec:
                status = 0
                ended = None
                stdout = b"42\n"
                stderr = b""

            def fake_native(ghc: str, plan: dict, extra: list[str],
                            hc_opts: list[str], out_bin: Path,
                            obj_dir: Path, timeout: float) -> dict:
                assert hc_opts == ["-H110m", "-XBangPatterns"]
                out_bin.write_bytes(b"bin")
                return {"status": "ok"}

            seen_jvm: dict[str, list[str]] = {}

            def fake_jvm(driver: object, bench_id: str, plan: dict,
                         extra: list[str], build_dir: Path, out_jar: Path,
                         timeout: float,
                         hc_opts: list[str] | None = None,
                         **_kwargs: object) -> dict:
                seen_jvm["hc_opts"] = list(hc_opts or [])
                seen_jvm["extra"] = list(extra)
                seen_jvm["jvm_files"] = [str(path) for path in
                                         nofib.jvm_sources(plan)]
                out_jar.write_bytes(b"jar")
                return {"status": "ok"}

            with (
                mock.patch.object(nofib, "compile_native",
                                  side_effect=fake_native),
                mock.patch.object(nofib, "compile_jvm",
                                  side_effect=fake_jvm),
                mock.patch.object(nofib, "native_readable",
                                  return_value=[]),
                mock.patch.object(nofib, "launch_program",
                                  return_value=(FakeRec(), 1.0)),
            ):
                record = nofib.run_benchmark(
                    bench, speed="fast", forks=2, ghc="ghc", java="java",
                    jdk=None, driver=mock.Mock(), work_root=tmpdir / "work",
                    home=tmpdir / "home", run_timeout=30.0,
                    compile_timeout=60.0)
            self.assertEqual(record["status"], nofib.OK_STATUS)
            self.assertEqual(record["native_ghc_flags"],
                             ["-H110m", "-XBangPatterns"])
            self.assertEqual(record["jvm_frontend_flags"], ["-XBangPatterns"])
            self.assertEqual(record["withheld_rts_hc_opts"], ["-H110m"])
            self.assertEqual(seen_jvm["hc_opts"],
                             ["-H110m", "-XBangPatterns"])


class MissingInputTests(unittest.TestCase):
    REVCOMP_MAKE = (
        "TOP = ../..\n"
        "FAST_OPTS =  5000000\n"
        "ifeq \"$(mode)\" \"slow\"\n"
        " INPUT_FILE = reverse-complement.slowstdin\n"
        "else\n"
        " ifeq \"$(mode)\" \"fast\"\n"
        "  INPUT_FILE = reverse-complement.faststdin\n"
        " else\n"
        "  INPUT_FILE = reverse-complement.stdin\n"
        " endif\n"
        "endif\n"
        "boot :: $(INPUT_FILE) $(OUTPUT_FILE)\n"
    )
    BANNER_MAKE = (
        "TOP = ../..\n"
        "CLEAN_FILES += banner.stdin banner.stdout\n"
        "banner.stdin banner.stdout: boot.sh banner.stdin.template\n"
        "\tbash boot.sh . . $(HC) $(mode)\n"
        "boot :: banner.stdout banner.stdin\n"
    )

    def _make(self, text: str) -> dict:
        return {"fast_opts": None, "norm_opts": None, "slow_opts": None,
                "prog_args": [], "srcs": None, "excluded_srcs": [],
                "hc_opts": [], "stdin_file": None, "text": text}

    def test_input_file_branches_by_speed(self) -> None:
        make = self._make(self.REVCOMP_MAKE)
        self.assertEqual(
            nofib.required_stdin_name("reverse-complement", make, "fast"),
            "reverse-complement.faststdin")
        self.assertEqual(
            nofib.required_stdin_name("reverse-complement", make, "norm"),
            "reverse-complement.stdin")

    def test_boot_target_stdin_required(self) -> None:
        make = self._make(self.BANNER_MAKE)
        self.assertEqual(
            nofib.required_stdin_name("banner", make, "fast"),
            "banner.stdin")

    def test_no_reference_means_no_requirement(self) -> None:
        make = self._make("FAST_OPTS = 31 16 8\n")
        self.assertIsNone(nofib.required_stdin_name("tak", make, "fast"))

    def test_stdin_file_honored(self) -> None:
        make = self._make("")
        make["stdin_file"] = "custom.stdin"
        self.assertEqual(
            nofib.required_stdin_name("rsa", make, "fast"), "custom.stdin")

    def test_template_generation_replicates(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bench_dir = Path(tmp) / "banner"
            bench_dir.mkdir()
            (bench_dir / "Main.hs").write_text(
                "main = putStr =<< getContents\n", encoding="utf-8")
            (bench_dir / "boot.sh").write_text(
                "FAST_OPTS=3\nNORM_OPTS=30\n", encoding="utf-8")
            (bench_dir / "banner.stdin.template").write_bytes(b"AB\n")
            (bench_dir / "banner.stdout.template").write_bytes(b"CD\n")
            bench = nofib.NofibBenchmark(
                category="spectral", name="banner", directory=bench_dir,
                make=self._make(self.BANNER_MAKE))
            stage = Path(tmp) / "stage"
            stage.mkdir()
            staged, reference, size = nofib.generate_required_stdin(
                bench, "banner.stdin", "fast", stage, Path(tmp) / "work",
                "ghc", 60.0)
            assert staged is not None
            self.assertEqual(staged.read_bytes(), b"AB\n" * 3)
            self.assertEqual(reference, b"CD\n" * 3)
            self.assertIsNone(size)

    def test_fasta_generation_uses_exact_makefile_size(self) -> None:
        # The requested workload is never silently clamped: a
        # ``FAST_OPTS = 5000000`` benchmark stages exactly 5000000 fasta
        # units, so the report's fast_opts and the staged input agree.
        # The generator itself runs sandboxed (``/bin/echo`` stands in
        # for the cached native binary here).
        with tempfile.TemporaryDirectory() as tmp:
            shootout = Path(tmp) / "shootout"
            src = shootout / "reverse-complement"
            src.mkdir(parents=True)
            (shootout / "fasta").mkdir()
            (shootout / "fasta" / "Main.hs").write_text(
                "main = print 1\n", encoding="utf-8")
            make = self._make(
                "FAST_OPTS =  5000000\n"
                "INPUT_FILE = reverse-complement.faststdin\n")
            make["fast_opts"] = ["5000000"]
            bench = nofib.NofibBenchmark(
                category="shootout", name="reverse-complement",
                directory=src, make=make)
            stage = Path(tmp) / "stage"
            stage.mkdir()
            with mock.patch.object(
                    nofib, "_ensure_fasta_generator",
                    return_value=Path("/bin/echo")):
                generated = nofib._generate_fasta_stdin(
                    bench, "reverse-complement.faststdin", "fast", stage,
                    Path(tmp) / "work", "ghc", 60.0)
            assert generated is not None
            staged, size = generated
            self.assertEqual(size, 5000000)
            self.assertTrue(staged.is_file())
            self.assertEqual(staged.read_bytes(), b"5000000\n")

    def test_fasta_generator_runs_sandboxed(self) -> None:
        # The sandboxed path captures stdout through the sandbox
        # launcher with the native_readable allowlist; a nonzero status,
        # a reader-ended run, or empty stdout yields None instead of
        # staging a bogus input. run_tracked is never an execution path.
        binary = Path("/tmp/fasta-gen/fasta")
        readable = [binary]
        ok = nofib.jvm_sandbox.Record(
            status=0, stdout=b"7\n", stderr=b"",
            ended=None, fatal_error_report=None)
        with (
            mock.patch.object(
                nofib, "native_readable",
                return_value=readable) as fake_readable,
            mock.patch.object(
                nofib.jvm_sandbox, "launch",
                return_value=ok) as fake_launch,
            mock.patch.object(
                nofib, "run_tracked",
                side_effect=AssertionError("must stay sandboxed")),
        ):
            self.assertEqual(
                nofib._run_fasta_generator_sandboxed(
                    binary, 7, timeout=60.0),
                b"7\n")
        fake_readable.assert_called_once_with(binary)
        launched_argv, launched_kwargs = fake_launch.call_args
        self.assertEqual(
            list(launched_argv[0]), [str(binary), "7"])
        self.assertEqual(launched_kwargs["readable"], readable)
        for bad in (
            nofib.jvm_sandbox.Record(
                status=1, stdout=b"7\n", stderr=b"",
                ended=None, fatal_error_report=None),
            nofib.jvm_sandbox.Record(
                status=0, stdout=b"7\n", stderr=b"",
                ended="timeout", fatal_error_report=None),
            nofib.jvm_sandbox.Record(
                status=0, stdout=b"", stderr=b"",
                ended=None, fatal_error_report=None),
        ):
            with (
                mock.patch.object(
                    nofib, "native_readable", return_value=readable),
                mock.patch.object(
                    nofib.jvm_sandbox, "launch", return_value=bad),
                mock.patch.object(
                    nofib, "run_tracked",
                    side_effect=AssertionError(
                        "must stay sandboxed")) as fake_tracked,
            ):
                self.assertIsNone(
                    nofib._run_fasta_generator_sandboxed(
                        binary, 7, timeout=60.0))
                fake_tracked.assert_not_called()

    def test_fasta_generator_fails_closed_without_unsandboxed_fallback(
            self) -> None:
        # Sandbox unavailability or failure never falls back to
        # run_tracked: a missing launcher, a raising launcher
        # (FileNotFoundError, UnsafePath), or a raising native_readable
        # all yield None with run_tracked uncalled.
        binary = Path("/tmp/fasta-gen/fasta")
        readable = [binary]
        failures = (
            FileNotFoundError("sandbox-exec missing"),
            nofib.jvm_sandbox.UnsafePath("UnsafePath"),
            ValueError("UnsafePath"),
            OSError("sandbox denied"),
        )
        for failure in failures:
            with (
                mock.patch.object(
                    nofib, "native_readable", return_value=readable),
                mock.patch.object(
                    nofib.jvm_sandbox, "launch", side_effect=failure),
                mock.patch.object(
                    nofib, "run_tracked") as fake_tracked,
            ):
                self.assertIsNone(
                    nofib._run_fasta_generator_sandboxed(
                        binary, 7, timeout=60.0),
                    msg=f"launch raising {failure!r} must fail closed")
                fake_tracked.assert_not_called()
        with mock.patch.object(
                nofib.jvm_sandbox, "launch", None):
            with mock.patch.object(
                    nofib, "run_tracked") as fake_tracked:
                self.assertIsNone(
                    nofib._run_fasta_generator_sandboxed(
                        binary, 7, timeout=60.0))
                fake_tracked.assert_not_called()
        with (
            mock.patch.object(
                nofib, "native_readable",
                side_effect=OSError("otool probe failed")),
            mock.patch.object(
                nofib.jvm_sandbox, "launch") as fake_launch,
            mock.patch.object(nofib, "run_tracked") as fake_tracked,
        ):
            self.assertIsNone(
                nofib._run_fasta_generator_sandboxed(
                    binary, 7, timeout=60.0))
            fake_launch.assert_not_called()
            fake_tracked.assert_not_called()

    def test_missing_input_blocks_without_running(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            src = tmpdir / "needsinput"
            src.mkdir()
            (src / "Main.hs").write_text(
                "module Main where\nmain = print 1\n", encoding="utf-8")
            make = self._make(
                "INPUT_FILE = needsinput.faststdin\n"
                "boot :: $(INPUT_FILE)\n")
            bench = nofib.NofibBenchmark(
                category="spectral", name="needsinput", directory=src,
                make=make)

            launched: list[list[str]] = []

            def fake_native(ghc: str, plan: dict, extra: list[str],
                            hc_opts: list[str], out_bin: Path,
                            obj_dir: Path, timeout: float) -> dict:
                out_bin.write_bytes(b"bin")
                return {"status": "ok"}

            def fake_jvm(*args: object, **kwargs: object) -> dict:
                (tmpdir / "work" / "spectral"
                 / "needsinput").mkdir(parents=True, exist_ok=True)
                return {"status": "ok"}

            def fake_launch(*args: object, **kwargs: object) -> object:
                raise AssertionError("must not launch without stdin")

            with (
                mock.patch.object(nofib, "compile_native",
                                  side_effect=fake_native),
                mock.patch.object(nofib, "compile_jvm",
                                  side_effect=fake_jvm),
                mock.patch.object(nofib, "launch_program",
                                  side_effect=fake_launch),
            ):
                record = nofib.run_benchmark(
                    bench, speed="fast", forks=2, ghc="ghc", java="java",
                    jdk=None, driver=mock.Mock(), work_root=tmpdir / "work",
                    home=tmpdir / "home", run_timeout=30.0,
                    compile_timeout=60.0)
            self.assertFalse(record.get("ok"))
            self.assertEqual(record["status"], "blocked: missing-input")
            self.assertIn("needsinput.faststdin", record["blocker"])
            self.assertEqual(record["native_runs"], [])
            self.assertEqual(record["jvm_runs"], [])

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_real_makefiles_require_stdin(self) -> None:
        root = nofib.discover_nofib_root(None)
        by_name = {b.name: b for b in nofib.discover_benchmarks(root)}
        self.assertEqual(
            nofib.required_stdin_name(
                "reverse-complement",
                by_name["reverse-complement"].make, "fast"),
            "reverse-complement.faststdin")
        self.assertEqual(
            nofib.required_stdin_name(
                "k-nucleotide", by_name["k-nucleotide"].make, "fast"),
            "k-nucleotide.faststdin")
        self.assertEqual(
            nofib.required_stdin_name(
                "banner", by_name["banner"].make, "fast"),
            "banner.stdin")


class UnlitStagingTests(unittest.TestCase):
    def test_bird_tracks_unlit_with_line_numbers(self) -> None:
        # GHC's unlit replaces `>` with a space (column-preserving), so
        # `> code` becomes two leading spaces, never a column shift.
        text = ("Docs line one.\n"
                "> module Main where\n"
                "More docs.\n"
                "\n"
                "> main = print 1\n")
        out = nofib.unlit_lhs(text)
        self.assertEqual(len(out.splitlines()), len(text.splitlines()))
        lines = out.splitlines()
        self.assertEqual(lines[1], "  module Main where")
        self.assertEqual(lines[4], "  main = print 1")
        self.assertEqual(lines[0], "")
        self.assertEqual(lines[2], "")

    def test_bird_track_column_preservation(self) -> None:
        # A tab after `>` must expand from column 1 (the `>` already
        # occupies column 0), exactly like GHC's unlit `egetc`, so the
        # two equations below stay layout-aligned at column 8.
        out = nofib.unlit_lhs("> \tratio x 0 = 1\n>       ratio x y = 2\n")
        lines = out.splitlines()
        cols = [len(line) - len(line.lstrip()) for line in lines]
        self.assertEqual(cols, [8, 8])
        self.assertTrue(all("\t" not in line for line in lines))

    def test_latex_code_blocks_unlit(self) -> None:
        text = ("Intro docs.\n"
                "\\begin{code}\n"
                "module Main where\n"
                "main = print 1\n"
                "\\end{code}\n"
                "Outro docs.\n")
        out = nofib.unlit_lhs(text)
        lines = out.splitlines()
        self.assertEqual(len(lines), 6)
        self.assertEqual(lines[2], "module Main where")
        self.assertEqual(lines[3], "main = print 1")
        self.assertEqual(lines[0], "")
        self.assertEqual(lines[5], "")

    def test_module_and_imports_detected_in_bird_tracks(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "Main.lhs"
            path.write_text(
                "Docs.\n"
                "> module Main where\n"
                "> import Helper\n"
                "> main = print 1\n",
                encoding="utf-8")
            self.assertEqual(nofib.main_module_of(path), "Main")

    def test_stage_writes_unlit_twins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            src = tmpdir / "mini"
            src.mkdir()
            (src / "Main.lhs").write_text(
                "Docs.\n"
                "> module Main where\n"
                "> main = print 42\n",
                encoding="utf-8")
            make = {"fast_opts": ["1"], "norm_opts": None,
                    "slow_opts": None, "prog_args": [],
                    "srcs": None, "excluded_srcs": [],
                    "hc_opts": [], "stdin_file": None, "text": ""}
            bench = nofib.NofibBenchmark(
                category="imaginary", name="mini", directory=src, make=make)
            plan = nofib.stage_benchmark(bench, tmpdir / "stage")
            assert plan["main"] is not None
            self.assertEqual(plan["main"].name, "Main.lhs")
            # Native still compiles the .lhs original ...
            self.assertEqual([p.name for p in plan["hs_files"]],
                             ["Main.lhs"])
            # ... while the JVM uses the unliterated twin.
            twins = plan["lhs_unlit"]
            self.assertEqual(len(twins), 1)
            twin = twins[plan["main"]]
            self.assertEqual(twin.name, "Main.hs")
            self.assertTrue(twin.is_file())
            original_lines = (src / "Main.lhs").read_text(
                encoding="utf-8").splitlines()
            twin_lines = twin.read_text(encoding="utf-8").splitlines()
            self.assertEqual(len(twin_lines), len(original_lines))
            self.assertIn("main = print 42",
                          [line.strip() for line in twin_lines])
            self.assertEqual(nofib.jvm_sources(plan), [twin])

    @unittest.skipUnless(nofib_available(), "nofib tree not in Nix store")
    def test_real_lhs_line_counts_preserved(self) -> None:
        root = nofib.discover_nofib_root(None)
        by_name = {b.name: b for b in nofib.discover_benchmarks(root)}
        main = by_name["digits-of-e1"].directory / "Main.lhs"
        text = main.read_text(encoding="utf-8")
        out = nofib.unlit_lhs(text)
        self.assertEqual(len(out.splitlines()), len(text.splitlines()))
        self.assertIn("module Main where", out)


class PerBenchmarkOverrideTests(unittest.TestCase):
    def test_heap_defaults_to_1g(self) -> None:
        self.assertEqual(nofib.jvm_heap_for("imaginary/tak"), "-Xmx1g")
        self.assertEqual(nofib.jvm_heap_for("tak"), "-Xmx1g")
        self.assertEqual(nofib.jvm_heap_for("spectral/dom-lt"), "-Xmx1g")

    def test_eff_heap_override(self) -> None:
        self.assertEqual(nofib.jvm_heap_for("real/eff/CS"), "-Xmx4g")
        self.assertEqual(nofib.jvm_heap_for("real/eff/CSD"), "-Xmx4g")
        # FS retains a larger live set: 1g and 4g both OOM.
        self.assertEqual(nofib.jvm_heap_for("real/eff/FS"), "-Xmx8g")
        # Unknown bare names keep the default (short keys would match here,
        # mirroring _SUPPORT_EXPORTS).
        self.assertEqual(nofib.jvm_heap_for("CS"), "-Xmx1g")

    def test_jvm_argv_heap_position(self) -> None:
        argv = nofib.jvm_argv("java", Path("/tmp/program.jar"))
        self.assertIn("-Xmx1g", argv)
        self.assertEqual(argv[-1], "/tmp/program.jar")
        self.assertEqual(argv[argv.index("-Xmx1g") + 1], "-jar")
        custom = nofib.jvm_argv("java", Path("/tmp/program.jar"), "-Xmx4g")
        self.assertIn("-Xmx4g", custom)
        self.assertNotIn("-Xmx1g", custom)
        self.assertEqual(custom[-1], "/tmp/program.jar")

    def test_frontend_opt_default(self) -> None:
        self.assertEqual(nofib.frontend_opt_for("imaginary/tak"), "-O1")
        self.assertEqual(nofib.frontend_opt_for("real/eff/CS"), "-O1")

    def test_frontend_opt_overrides(self) -> None:
        # No benchmark is overridden: W5-1 fixed the bytestring -O2
        # closure, so shootout/fasta compiles and runs cleanly at -O1;
        # the dom-lt and fannkuch-redux overrides were measured and
        # reverted.
        self.assertEqual(nofib._FRONTEND_OPT_OVERRIDES, {})
        self.assertEqual(nofib.frontend_opt_for("shootout/fasta"), "-O1")
        self.assertEqual(nofib.frontend_opt_for("spectral/dom-lt"), "-O1")
        self.assertEqual(
            nofib.frontend_opt_for("shootout/fannkuch-redux"), "-O1")
        self.assertEqual(nofib.frontend_opt_for("dom-lt"), "-O1")

    def _compile_with_fake_frontend(self, bench_id: str) -> tuple[dict, list[str]]:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            main = tmpdir / "Main.hs"
            main.write_text("module Main where\nmain = print 1\n",
                            encoding="utf-8")
            plan = {"main": main, "base": tmpdir, "roots": [tmpdir],
                    "hs_files": [main], "c_files": [], "data": [],
                    "lhs_unlit": {}}
            build = tmpdir / "build"
            (build / "jstg").mkdir(parents=True)
            out_jar = build / "program.jar"
            captured: dict[str, list[str]] = {}

            def fake_tracked(argv: list[str], **kwargs: object) -> object:
                captured["argv"] = argv
                return subprocess.CompletedProcess(argv, 1, b"", b"boom")

            with (
                mock.patch.object(nofib, "resolve_frontend",
                                  return_value="/tmp/fake-frontend"),
                mock.patch.object(nofib, "run_tracked",
                                  side_effect=fake_tracked),
            ):
                result = nofib.compile_jvm(
                    mock.Mock(), bench_id, plan, [], build,
                    out_jar, 60.0, [])
            return result, captured["argv"]

    def test_compile_jvm_uses_override_opt(self) -> None:
        # The override plumbing still applies _FRONTEND_OPT_OVERRIDES
        # entries to the frontend invocation (exercised with a synthetic
        # entry; no benchmark ships an override today).
        with mock.patch.dict(
                nofib._FRONTEND_OPT_OVERRIDES,
                {"imaginary/tak": "-O0"}, clear=False):
            result, argv = self._compile_with_fake_frontend("imaginary/tak")
        self.assertIn("-O0", argv)
        self.assertNotIn("-O1", argv)
        self.assertEqual(result["frontend_opt"], "-O0")

    def test_compile_jvm_default_opt(self) -> None:
        result, argv = self._compile_with_fake_frontend("imaginary/tak")
        self.assertIn("-O1", argv)
        self.assertNotIn("-O0", argv)
        self.assertEqual(result["frontend_opt"], "-O1")

    def test_run_benchmark_wires_heap_and_opt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            src = tmpdir / "src"
            src.mkdir()
            (src / "Main.hs").write_text(
                "module Main where\nmain = print 1\n", encoding="utf-8")
            make = {"fast_opts": ["1"], "norm_opts": None,
                    "slow_opts": None, "prog_args": [],
                    "srcs": None, "excluded_srcs": [],
                    "hc_opts": [], "stdin_file": None, "text": ""}
            bench = nofib.NofibBenchmark(
                category="real", name="eff/CS", directory=src, make=make)

            class FakeRec:
                status = 0
                ended = None
                stdout = b"CS\n"
                stderr = b""

            seen_argv: list[list[str]] = []

            def fake_native(ghc: str, plan: dict, extra: list[str],
                            hc_opts: list[str], out_bin: Path,
                            obj_dir: Path, timeout: float) -> dict:
                out_bin.write_bytes(b"bin")
                return {"status": "ok"}

            def fake_jvm(driver: object, bench_id: str, plan: dict,
                         extra: list[str], build_dir: Path, out_jar: Path,
                         timeout: float,
                         hc_opts: list[str] | None = None,
                         **_kwargs: object) -> dict:
                out_jar.write_bytes(b"jar")
                return {"status": "ok", "frontend_opt": "-O1"}

            def fake_launch(argv: list[str], **kwargs: object) -> tuple[object, float]:
                seen_argv.append(list(argv))
                return FakeRec(), 1.0

            with (
                mock.patch.object(nofib, "compile_native",
                                  side_effect=fake_native),
                mock.patch.object(nofib, "compile_jvm",
                                  side_effect=fake_jvm),
                mock.patch.object(nofib, "native_readable",
                                  return_value=[]),
                mock.patch.object(nofib, "launch_program",
                                  side_effect=fake_launch),
            ):
                record = nofib.run_benchmark(
                    bench, speed="fast", forks=2, ghc="ghc", java="java",
                    jdk=None, driver=mock.Mock(), work_root=tmpdir / "work",
                    home=tmpdir / "home", run_timeout=30.0,
                    compile_timeout=60.0)
            self.assertEqual(record["status"], nofib.OK_STATUS)
            self.assertEqual(record["jvm_heap"], "-Xmx4g")
            self.assertEqual(record["frontend_opt"], "-O1")
            self.assertTrue(seen_argv)
            for argv in seen_argv:
                if "-jar" in argv:
                    heap_index = argv.index("-Xmx4g") if "-Xmx4g" in argv else -1
                    self.assertNotEqual(heap_index, -1)


class AbbaForkOrderTests(unittest.TestCase):
    """ABBA fork execution order across native/JVM sides (+)."""

    def test_even_fork_runs_native_then_jvm(self) -> None:
        self.assertEqual(
            nofib.fork_runtime_order(("native", "jvm"), 0),
            ["native", "jvm"],
        )

    def test_odd_fork_runs_jvm_then_native(self) -> None:
        self.assertEqual(
            nofib.fork_runtime_order(("native", "jvm"), 1),
            ["jvm", "native"],
        )

    def test_order_does_not_mutate_input(self) -> None:
        sides = ("native", "jvm")
        nofib.fork_runtime_order(sides, 1)
        self.assertEqual(list(sides), ["native", "jvm"])


class ReexecXrsRegressionTests(unittest.TestCase):
    """In-process reexec marker survives heap overrides; load readings degrade."""

    def test_heap_override_keeps_xrs_marker(self) -> None:
        argv = nofib.jvm_argv("java", Path("/tmp/p.jar"), "-Xmx8g")
        self.assertIn("-Dghcjvm.reexec.xrs=true", argv)
        self.assertNotIn("-Dghcjvm.reexec.granted=1", argv)
        self.assertIn("-Xmx8g", argv)

    def test_host_loadavg_none_when_unavailable(self) -> None:
        with mock.patch.object(nofib.os, "getloadavg",
                               side_effect=OSError("no loadavg")):
            self.assertIsNone(nofib.host_loadavg_1m())

    def test_in_process_image_pins_sandbox_tmpdir(self) -> None:
        # Without exec-time tmpdir forwarding the in-process image
        # extracts native assets outside the sandbox-owned dir and
        # refuses; pin it to the sandbox work/ dir instead (the
        # placeholder is substituted per launch by jvm_sandbox.launch).
        argv = nofib.jvm_argv("java", Path("/tmp/p.jar"))
        self.assertIn("-Djava.io.tmpdir={work}", argv)

    def test_in_process_image_preserves_reexec_ergonomics(self) -> None:
        # Bypassing Reexec drops its JIT/CPU defaults; without
        # -XX:-DontCompileHugeMethods, generated Haskell module methods
        # above 8000 bytecodes are excluded from C2 compilation.
        argv = nofib.jvm_argv("java", Path("/tmp/p.jar"))
        self.assertIn("-XX:-DontCompileHugeMethods", argv)
        self.assertIn("-XX:ActiveProcessorCount=4", argv)
        jar_at = argv.index("-jar")
        self.assertLess(argv.index("-XX:-DontCompileHugeMethods"), jar_at)
        self.assertLess(argv.index("-XX:ActiveProcessorCount=4"), jar_at)
        self.assertLess(argv.index("-Djava.io.tmpdir={work}"), jar_at)

    def test_heap_override_keeps_ergonomics(self) -> None:
        argv = nofib.jvm_argv("java", Path("/tmp/p.jar"), "-Xmx8g")
        self.assertIn("-XX:-DontCompileHugeMethods", argv)
        self.assertIn("-XX:ActiveProcessorCount=4", argv)
        self.assertIn("-Xmx8g", argv)


class AbbaInterleaveTests(unittest.TestCase):
    """ABBA execution, byte-exact oracles on reversed forks, load telemetry."""

    def _bench(self, tmpdir: Path) -> nofib.NofibBenchmark:
        src = tmpdir / "src"
        src.mkdir(exist_ok=True)
        (src / "Main.hs").write_text(
            "module Main where\nmain = print 1\n", encoding="utf-8")
        data = src / "runtime_files"
        data.mkdir(exist_ok=True)
        (data / "fast").write_text("Name1\n", encoding="utf-8")
        make = {"fast_opts": ["1"], "norm_opts": None,
                "slow_opts": None, "prog_args": [],
                "srcs": None, "excluded_srcs": [],
                "hc_opts": [], "stdin_file": None, "text": ""}
        return nofib.NofibBenchmark(
            category="imaginary", name="mini", directory=src, make=make)

    @staticmethod
    def _rec(body: bytes, status: int = 0) -> object:
        class FakeRec:
            pass
        rec = FakeRec()
        rec.status = status
        rec.ended = None
        rec.stdout = body
        rec.stderr = b""
        return rec

    def _run(self, tmpdir: Path, launches: list,
             loads: list) -> tuple[dict, list[tuple[str, str]]]:
        bench = self._bench(tmpdir)

        def fake_native(ghc: str, plan: dict, extra: list[str],
                        hc_opts: list[str], out_bin: Path,
                        obj_dir: Path, timeout: float) -> dict:
            out_bin.write_bytes(b"bin")
            return {"status": "ok"}

        def fake_jvm(driver: object, bench_id: str, plan: dict,
                     extra: list[str], build_dir: Path, out_jar: Path,
                     timeout: float,
                     hc_opts: list[str] | None = None,
                     **_kwargs: object) -> dict:
            out_jar.write_bytes(b"jar")
            return {"status": "ok"}

        queue = list(launches)
        seen: list[tuple[str, str]] = []

        def fake_launch(argv: object, **kwargs: object) -> object:
            side = "jvm" if list(argv)[0] == "java" else "native"
            seen.append((side, Path(str(kwargs.get("run_cwd"))).name))
            item = queue.pop(0)
            if isinstance(item, BaseException):
                raise item
            return item

        with (
            mock.patch.object(nofib, "compile_native",
                              side_effect=fake_native),
            mock.patch.object(nofib, "compile_jvm",
                              side_effect=fake_jvm),
            mock.patch.object(nofib, "native_readable",
                              return_value=[]),
            mock.patch.object(nofib, "launch_program",
                              side_effect=fake_launch),
            mock.patch.object(nofib, "host_loadavg_1m",
                              side_effect=list(loads)),
        ):
            record = nofib.run_benchmark(
                bench, speed="fast", forks=2, ghc="ghc", java="java",
                jdk=None, driver=mock.Mock(), work_root=tmpdir / "work",
                home=tmpdir / "home", run_timeout=30.0,
                compile_timeout=60.0)
        return record, seen

    def test_abba_launch_order_and_byte_identical_oracle(self) -> None:
        # Positive: the odd (reversed) fork still pairs byte-exactly by
        # fork slot, and per-fork load readings land on every run row.
        with tempfile.TemporaryDirectory() as tmp:
            record, seen = self._run(Path(tmp), [
                (self._rec(b"ok\n"), 10.0),
                (self._rec(b"ok\n"), 12.0),
                (self._rec(b"ok\n"), 14.0),
                (self._rec(b"ok\n"), 11.0),
            ], [0.5, 0.75])
        self.assertEqual(
            seen,
            [("native", "run-native-0"), ("jvm", "run-jvm-0"),
             ("jvm", "run-jvm-1"), ("native", "run-native-1")],
        )
        self.assertTrue(record["ok"])
        self.assertEqual(record["status"], nofib.OK_STATUS)
        self.assertTrue(record["byte_identical"])
        native_by_fork = {row["fork"]: row for row in record["native_runs"]}
        jvm_by_fork = {row["fork"]: row for row in record["jvm_runs"]}
        for fork in (0, 1):
            self.assertEqual(native_by_fork[fork]["stdout_sha256"],
                             jvm_by_fork[fork]["stdout_sha256"])
        self.assertEqual(record["native_runs"][1]["loadavg_1m"], 0.75)
        self.assertEqual(record["jvm_runs"][1]["loadavg_1m"], 0.75)
        self.assertEqual(record["max_loadavg_1m"], 0.75)
        self.assertIs(record["noisy_host"], False)
        self.assertEqual(record["native_ms_median"], 10.5)
        self.assertEqual(record["jvm_ms_median"], 13.0)

    def test_odd_fork_stdout_divergence_rejected(self) -> None:
        # Negative: a JVM stdout divergence on the reversed odd fork is
        # never averaged in and names its fork slot.
        with tempfile.TemporaryDirectory() as tmp:
            record, _seen = self._run(Path(tmp), [
                (self._rec(b"same\n"), 10.0),
                (self._rec(b"same\n"), 12.0),
                (self._rec(b"EVIL\n"), 14.0),
                (self._rec(b"same\n"), 11.0),
            ], [0.5, 0.75])
        self.assertFalse(record["ok"])
        self.assertIn("stdout-mismatch", record["status"])
        self.assertIn("fork=1", record["blocker"])
        self.assertIsNone(record["ratio_jvm_native"])

    def test_odd_fork_jvm_launch_error_keeps_fork_slots(self) -> None:
        # Negative: a JVM launch error on the odd fork stops that side but
        # keeps fork slots, so the verdict names the failed side and fork.
        with tempfile.TemporaryDirectory() as tmp:
            record, _seen = self._run(Path(tmp), [
                (self._rec(b"ok\n"), 10.0),
                (self._rec(b"ok\n"), 12.0),
                RuntimeError("jvm fork lost"),
                (self._rec(b"ok\n"), 11.0),
            ], [0.5, 0.75])
        self.assertFalse(record["ok"])
        self.assertIn("jvm-run-failed", record["status"])
        self.assertIn("fork=1", record["blocker"])
        self.assertIsNone(record["ratio_jvm_native"])
        self.assertIsNone(record["jvm_ms_median"])
        self.assertEqual(record["native_ms_median"], 10.5)

    def test_missing_loadavg_degrades_and_still_passes(self) -> None:
        # Regression: unavailable host/load data degrades to None/False
        # instead of failing the campaign or dropping the oracle.
        with tempfile.TemporaryDirectory() as tmp:
            record, _seen = self._run(Path(tmp), [
                (self._rec(b"ok\n"), 10.0),
                (self._rec(b"ok\n"), 12.0),
                (self._rec(b"ok\n"), 14.0),
                (self._rec(b"ok\n"), 11.0),
            ], [None, None])
        self.assertTrue(record["ok"])
        self.assertIsNone(record["max_loadavg_1m"])
        self.assertIs(record["noisy_host"], False)
        for row in record["native_runs"] + record["jvm_runs"]:
            self.assertIsNone(row["loadavg_1m"])

    def test_sustained_overload_flags_noisy_host(self) -> None:
        # Regression: load far above ncpu flags the record without
        # changing the byte-exact verdict.
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(nofib.os, "cpu_count", return_value=2):
                record, _seen = self._run(Path(tmp), [
                    (self._rec(b"ok\n"), 10.0),
                    (self._rec(b"ok\n"), 12.0),
                    (self._rec(b"ok\n"), 14.0),
                    (self._rec(b"ok\n"), 11.0),
                ], [8.0, 9.0])
        self.assertTrue(record["ok"])
        self.assertEqual(record["max_loadavg_1m"], 9.0)
        self.assertIs(record["noisy_host"], True)


if __name__ == "__main__":
    unittest.main()
