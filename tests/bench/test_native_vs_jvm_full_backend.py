# SPDX-License-Identifier: Apache-2.0
"""Full Java backend: adapter routing, runtime flags, and packaging."""
from __future__ import annotations

import hashlib
import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
HARNESS = ROOT / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import compile_adapters  # noqa: E402
from compile_adapters import (  # noqa: E402
    COMPILERS,
    FULL_BACKEND_ENTRY_JSON,
    FULL_BACKEND_MANIFEST,
    CompileFailed,
    CompileRefused,
    FullBackendDriver,
    build_command,
    full_backend_provenance,
    generate_exports_stub_text,
    package_self_contained_jar,
    parse_stub_prototypes,
)

import run_native_vs_jvm_bench as runner  # noqa: E402


class FullBackendAdapterTests(unittest.TestCase):
    def test_compilers_include_full_backend(self) -> None:
        self.assertIn("jvm-full-backend", COMPILERS)

    def test_full_backend_has_no_single_argv(self) -> None:
        with self.assertRaises(CompileRefused):
            build_command(
                "jvm-full-backend", tool="t",
                source=Path("Main.hs"), output=Path("/tmp/o.jar"),
            )

    def test_stage1_cli_include_dirs(self) -> None:
        argv = build_command(
            "jvm-stage1-cli", tool="t",
            source=Path("Main.hs"), output=Path("/tmp/o.jar"),
            include_dirs=[Path("/tmp/inc")],
        )
        self.assertIn("-i/tmp/inc", argv)

    def test_stage1_cli_empty_includes_preserved(self) -> None:
        argv = build_command(
            "jvm-stage1-cli", tool="t",
            source=Path("Main.hs"), output=Path("/tmp/o.jar"),
        )
        self.assertNotIn("-i/tmp/inc", argv)
        self.assertIn("--no-daemon", argv)

    def test_ghcd_include_dirs(self) -> None:
        argv = build_command(
            "jvm-ghcd", tool="t",
            source=Path("Main.hs"), output=Path("/tmp/o.jar"),
            socket=Path("/tmp/sock"), include_dirs=[Path("/tmp/inc")],
        )
        self.assertIn("-i/tmp/inc", argv)


class RuntimeArgvTests(unittest.TestCase):
    def test_jar_main_flags_present(self) -> None:
        argv = runner.jvm_runtime_argv("java", Path("/tmp/p.jar"), "native")
        self.assertIn("-Xrs", argv)
        self.assertIn("-Dghcjvm.reexec.xrs=true", argv)
        self.assertNotIn("-Dghcjvm.reexec.granted=1", argv)
        self.assertIn("--enable-native-access=ALL-UNNAMED", argv)
        self.assertIn("-Dghcjvm.allowUserFfi=true", argv)
        self.assertIn("-Xmx1g", argv)
        self.assertIn("-jar", argv)

    def test_pure_profile_keeps_ffi_false(self) -> None:
        argv = runner.jvm_runtime_argv("java", Path("/tmp/p.jar"), "pure")
        self.assertIn("-Dghcjvm.allowUserFfi=false", argv)


class ReexecBypassArgvTests(unittest.TestCase):
    """In-process launches preserve Reexec-owned JVM ergonomics.

    Bypassing Reexec via ``-Dghcjvm.reexec.xrs=true`` skips its
    owned-TMPDIR forwarding and JIT/CPU defaults, so the harness pins an
    explicit resolved private ``-Djava.io.tmpdir`` plus
    ``-XX:-DontCompileHugeMethods`` and ``-XX:ActiveProcessorCount=4``.
    """

    def test_ergonomics_flags_present_before_jar(self) -> None:
        argv = runner.jvm_runtime_argv("java", Path("/tmp/p.jar"), "native")
        self.assertIn("-XX:-DontCompileHugeMethods", argv)
        self.assertIn("-XX:ActiveProcessorCount=4", argv)
        jar_at = argv.index("-jar")
        self.assertLess(argv.index("-XX:-DontCompileHugeMethods"), jar_at)
        self.assertLess(argv.index("-XX:ActiveProcessorCount=4"), jar_at)

    def test_explicit_overrides_are_never_duplicated(self) -> None:
        argv = runner.with_reexec_jvm_defaults([
            "java", "-XX:+DontCompileHugeMethods",
            "-XX:ActiveProcessorCount=8",
        ])
        self.assertIn("-XX:+DontCompileHugeMethods", argv)
        self.assertNotIn("-XX:-DontCompileHugeMethods", argv)
        self.assertIn("-XX:ActiveProcessorCount=8", argv)
        self.assertNotIn("-XX:ActiveProcessorCount=4", argv)

    def test_private_tmpdir_is_resolved_0700(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out_dir = Path(tmp) / "out"
            out_dir.mkdir()
            tmpdir = runner.ensure_private_jvm_tmpdir(out_dir)
            self.assertTrue(tmpdir.is_dir())
            self.assertEqual(tmpdir, tmpdir.resolve())
            self.assertEqual(os.stat(tmpdir).st_mode & 0o777, 0o700)

    def test_tmpdir_flag_present_and_resolved(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = runner.ensure_private_jvm_tmpdir(Path(tmp), "jvm-tmp")
            argv = runner.jvm_runtime_argv(
                "java", Path("/tmp/p.jar"), "native", tmpdir=tmpdir
            )
            tmp_flags = [
                a for a in argv if a.startswith("-Djava.io.tmpdir=")
            ]
            self.assertEqual(len(tmp_flags), 1)
            self.assertEqual(tmp_flags[0], f"-Djava.io.tmpdir={tmpdir}")
            self.assertLess(
                argv.index(tmp_flags[0]), argv.index("-jar")
            )

    def test_no_literal_work_template_without_sandbox(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = runner.ensure_private_jvm_tmpdir(Path(tmp))
            argv = runner.jvm_runtime_argv(
                "java", Path("/tmp/p.jar"), "native", tmpdir=tmpdir
            )
            self.assertNotIn("{work}", " ".join(argv))

    def test_run_cold_cell_uses_private_tmpdir(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out_dir = Path(tmp)
            program = out_dir / "program.jar"
            program.write_bytes(b"fake-jar")
            captured_cold: dict[str, list[str]] = {}

            def fake_run(argv: list[str], **kwargs) -> object:
                captured_cold["argv"] = list(argv)
                return mock.Mock(
                    wall_ns=1_000_000, user_cpu_ns=100, system_cpu_ns=50,
                    peak_rss_bytes=1024, exit_kind="exit", exit_code=0,
                    censored=False, stdout=b"out", stderr=b"",
                )

            cell = {"id": "tail-sum", "variant": "int64"}
            with mock.patch.object(
                runner, "run_supervised", side_effect=fake_run
            ):
                samples = runner.run_cold_cell(
                    cell, runtime="temurin", program=program, java="java",
                    forks=1, seed_base=0, extra_args=[], timeout_s=30.0,
                    out_dir=out_dir, profile="native",
                )
            self.assertEqual(len(samples), 1)
            tmp_flags = [
                a for a in captured_cold["argv"]
                if a.startswith("-Djava.io.tmpdir=")
            ]
            self.assertEqual(len(tmp_flags), 1)
            claimed = Path(tmp_flags[0].split("=", 1)[1])
            self.assertEqual(claimed, claimed.resolve())
            self.assertTrue(claimed.is_dir())
            self.assertEqual(os.stat(claimed).st_mode & 0o777, 0o700)
            self.assertIn(
                "-XX:-DontCompileHugeMethods", captured_cold["argv"]
            )
            self.assertIn(
                "-XX:ActiveProcessorCount=4", captured_cold["argv"]
            )

    def test_run_warm_cell_uses_private_tmpdir(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out_dir = Path(tmp)
            program = out_dir / "program.jar"
            program.write_bytes(b"fake-jar")
            captured: dict[str, list[str]] = {}

            def fake_run(argv: list[str], **kwargs) -> object:
                captured["argv"] = list(argv)
                return mock.Mock(
                    exit_kind="exit", user_cpu_ns=100, system_cpu_ns=50,
                    peak_rss_bytes=1024,
                )

            cell_label = "tail-sum-int64-temurin-warm"
            metrics = out_dir / "metrics" / f"{cell_label}.json"
            metrics.parent.mkdir(parents=True, exist_ok=True)
            metrics.write_text(
                "sample wall_ns=1000000 result=1 seed=1\n"
                "sample wall_ns=1100000 result=1 seed=2\n",
                encoding="utf-8",
            )
            cell = {"id": "tail-sum", "variant": "int64"}
            with mock.patch.object(
                runner, "run_supervised", side_effect=fake_run
            ):
                records, diagnostics = runner.run_warm_cell(
                    cell, runtime="temurin", program=program, java="java",
                    warmup=0, iterations=2, seed_base=1, timeout_s=30.0,
                    out_dir=out_dir, cell_label=cell_label,
                    extra_args=[], profile="native",
                )
            self.assertTrue(diagnostics["metrics_ok"])
            self.assertEqual(len(records), 2)
            tmp_flags = [
                a for a in captured["argv"]
                if a.startswith("-Djava.io.tmpdir=")
            ]
            self.assertEqual(len(tmp_flags), 1)
            claimed = Path(tmp_flags[0].split("=", 1)[1])
            self.assertTrue(claimed.is_dir())
            self.assertEqual(os.stat(claimed).st_mode & 0o777, 0o700)
            self.assertIn("-XX:-DontCompileHugeMethods", captured["argv"])
            self.assertIn("-XX:ActiveProcessorCount=4", captured["argv"])


class SummarizeFilterTests(unittest.TestCase):
    def _series(self) -> tuple[dict, dict]:
        flat = {
            "tail-sum:int64:warm-jit:O1": {
                "native": [10.0, 11.0, 12.0],
                "temurin": [20.0, 22.0, 24.0],
            }
        }
        meta = {"tail-sum:int64:warm-jit:O1": {}}
        return flat, meta

    def test_default_emits_both_jvm_runtimes(self) -> None:
        flat, meta = self._series()
        cells = runner.summarize_cells(
            flat, meta, threshold=0.05, jfr_threshold=10.0
        )
        self.assertEqual({c["runtime"] for c in cells}, {"temurin", "graalvm"})

    def test_temurin_only_skips_graalvm(self) -> None:
        flat, meta = self._series()
        cells = runner.summarize_cells(
            flat, meta, threshold=0.05, jfr_threshold=10.0,
            runtimes=("temurin",),
        )
        self.assertEqual([c["runtime"] for c in cells], ["temurin"])

    def test_degenerate_zero_statistics_are_unresolved(self) -> None:
        flat = {
            "sentinel:default:warm-jit:O1": {
                "native": [0.0, 0.0, 0.0],
                "temurin": [0.0, 0.0, 0.0],
            }
        }
        meta = {"sentinel:default:warm-jit:O1": {}}
        cells = runner.summarize_cells(
            flat, meta, threshold=0.05, jfr_threshold=10.0,
            runtimes=("temurin",),
        )
        self.assertEqual(len(cells), 1)
        self.assertIsNone(cells[0]["ratio"])
        self.assertEqual(cells[0]["classification"], "unresolved")
        self.assertIn("degenerate", cells[0].get("note", ""))


class StubPackagingTests(unittest.TestCase):
    def test_stub_parsing_drops_stg_unused(self) -> None:
        text = (
            "extern void myCb(void *cif STG_UNUSED, void* resp, "
            "void** args, void* the_stableptr);\n"
        )
        protos = parse_stub_prototypes(text)
        self.assertEqual(len(protos), 1)
        self.assertEqual(protos[0].params[0], ("void *", "cif"))

    def test_stub_render_has_forwarders_and_shims(self) -> None:
        text = "extern void myCb(void *cif STG_UNUSED, void* resp);\n"
        rendered = generate_exports_stub_text([text])
        self.assertIn("__ghc_jvm_export_myCb", rendered)
        self.assertIn("hs_try_putmvar", rendered)
        self.assertIn("hs_init", rendered)

    def test_package_self_contained_jar(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            raw = tmp_path / "raw.jar"
            with zipfile.ZipFile(raw, "w") as jar:
                jar.writestr("hs/Main.class", b"APP")
                jar.writestr("hs/Main.link.json", b"{}")
            rts = tmp_path / "rts.jar"
            with zipfile.ZipFile(rts, "w") as jar:
                jar.writestr("ghcjvm/rts/JarMain.class", b"RTS")
                jar.writestr("META-INF/MANIFEST.MF", b"old")
                jar.writestr("META-INF/SIG.SF", b"sig")
                jar.writestr("module-info.class", b"mod")
            bc = tmp_path / "bc.jar"
            with zipfile.ZipFile(bc, "w") as jar:
                jar.writestr("org/bc/X.class", b"BC")
            native_json = tmp_path / "native.json"
            native_json.write_text('{"schema":1}', encoding="utf-8")
            dylib = tmp_path / "libposixsignal.dylib"
            dylib.write_bytes(b"DYLIB")
            out = tmp_path / "program.jar"
            package_self_contained_jar(
                raw, out, rts_jar=rts, bc_jar=bc,
                native_json=native_json, posi_dylib=dylib,
            )
            with zipfile.ZipFile(out) as jar:
                names = set(jar.namelist())
            self.assertIn("META-INF/MANIFEST.MF", names)
            self.assertIn("META-INF/ghcjvm/entry.json", names)
            self.assertIn("META-INF/ghcjvm/native.json", names)
            self.assertIn(
                "NATIVE/native/darwin64/libposixsignal.dylib", names
            )
            self.assertIn("ghcjvm/rts/JarMain.class", names)
            self.assertIn("org/bc/X.class", names)
            self.assertNotIn("META-INF/SIG.SF", names)
            self.assertNotIn("module-info.class", names)
            with zipfile.ZipFile(out) as jar:
                manifest = jar.read("META-INF/MANIFEST.MF")
                entry = jar.read("META-INF/ghcjvm/entry.json")
            self.assertEqual(manifest, FULL_BACKEND_MANIFEST)
            self.assertEqual(entry, FULL_BACKEND_ENTRY_JSON)


class ForkIdPairingTests(unittest.TestCase):
    def test_summarize_cells_pairs_by_fork_id_when_fork_fails(self) -> None:
        flat = {
            "tail-sum:int64:warm-jit:O1": {
                "native": [
                    {"fork": 0, "value": 100.0,
                     "censored": False, "eligible": True},
                    {"fork": 1, "value": 1000.0,
                     "censored": False, "eligible": True},
                    {"fork": 2, "value": 1000.0,
                     "censored": False, "eligible": True},
                ],
                "temurin": [
                    # Fork 0 failed (oracle mismatch): kept as an
                    # ineligible placeholder so forks 1-2 still pair
                    # with native forks 1-2, never with native fork 0.
                    {"fork": 0, "value": None,
                     "censored": False, "eligible": False},
                    {"fork": 1, "value": 2000.0,
                     "censored": False, "eligible": True},
                    {"fork": 2, "value": 2000.0,
                     "censored": False, "eligible": True},
                ],
            }
        }
        meta = {"tail-sum:int64:warm-jit:O1": {}}
        cells = runner.summarize_cells(
            flat, meta, threshold=0.05, jfr_threshold=10.0,
            runtimes=("temurin",),
        )
        self.assertEqual(len(cells), 1)
        cell = cells[0]
        self.assertEqual(cell["blocks"], 2)
        self.assertEqual(cell["jvm_blocks"], 2)
        # Paired ratios are 2000/1000 and 2000/1000: ratio 2.0, not the
        # 20.0 that positional zipping with fork 0 would produce.
        self.assertAlmostEqual(cell["ratio"], 2.0)

    def test_positional_float_lists_still_pair(self) -> None:
        flat = {
            "tail-sum:int64:warm-jit:O1": {
                "native": [1000.0, 1000.0, 1000.0],
                "temurin": [2000.0, 2000.0, 2000.0],
            }
        }
        meta = {"tail-sum:int64:warm-jit:O1": {}}
        cells = runner.summarize_cells(
            flat, meta, threshold=0.05, jfr_threshold=10.0,
            runtimes=("temurin",),
        )
        self.assertEqual(cells[0]["blocks"], 3)
        self.assertAlmostEqual(cells[0]["ratio"], 2.0)


class CompileStatusTests(unittest.TestCase):
    def _cell(self) -> dict:
        return {"id": "tail-sum", "variant": "int64",
                "path": "tier1/tail-sum"}

    def _compile(self, cell: dict, out: Path, **kwargs) -> dict:
        params: dict = {
            "compiler": "native-ghc", "opt": "O1",
            "out_dir": out, "repo_root": ROOT,
            "native_ghc": "/nonexistent-ghc-xyz",
            "stage1": None, "stage2_jar": None, "java": "java",
            "artifact": "pruned", "profile": "native",
            "timeout_s": 60.0,
        }
        params.update(kwargs)
        return runner.compile_cell(cell, **params)

    def test_missing_toolchain_is_missing_prerequisite(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rec = self._compile(self._cell(), Path(tmp))
        self.assertEqual(rec["status"], "missing-prerequisite")

    def test_failed_toolchain_is_compile_failed(self) -> None:
        # An existing executable that runs and exits nonzero is a
        # compilation failure, never a missing prerequisite.
        with tempfile.TemporaryDirectory() as tmp:
            rec = self._compile(
                self._cell(), Path(tmp), native_ghc=sys.executable
            )
        self.assertEqual(rec["status"], "compile-failed")
        self.assertIn("note", rec)

    def test_full_backend_refusal_is_compile_failed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            with (
                mock.patch.object(
                    runner, "get_full_backend_driver",
                    return_value=mock.MagicMock(),
                ),
                mock.patch.object(
                    runner, "build_full_backend_program",
                    side_effect=CompileFailed(
                        "frontend failed: syntax error"
                    ),
                ),
            ):
                rec = self._compile(
                    self._cell(), out, compiler="jvm-full-backend",
                    native_ghc=sys.executable,
                )
        self.assertEqual(rec["status"], "compile-failed")
        self.assertIn("syntax error", rec.get("note", ""))

    def test_full_backend_timeout_is_compile_timeout(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            with (
                mock.patch.object(
                    runner, "get_full_backend_driver",
                    return_value=mock.MagicMock(),
                ),
                mock.patch.object(
                    runner, "build_full_backend_program",
                    side_effect=subprocess.TimeoutExpired("frontend", 120.0),
                ),
            ):
                rec = self._compile(
                    self._cell(), out, compiler="jvm-full-backend",
                    native_ghc=sys.executable,
                )
        self.assertEqual(rec["status"], "compile-timeout")

    def test_full_backend_driver_timeout_is_compile_timeout(self) -> None:
        # A silent batch driver (readline timeout) is a compile-timeout,
        # never a missing-prerequisite.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            with (
                mock.patch.object(
                    runner, "get_full_backend_driver",
                    return_value=mock.MagicMock(),
                ),
                mock.patch.object(
                    runner, "build_full_backend_program",
                    side_effect=subprocess.TimeoutExpired(
                        "FullBackendDriver", 180.0
                    ),
                ),
            ):
                rec = self._compile(
                    self._cell(), out, compiler="jvm-full-backend",
                    native_ghc=sys.executable,
                )
        self.assertEqual(rec["status"], "compile-timeout")

    def test_full_backend_driver_eof_is_compile_failed(self) -> None:
        # An unexpected EOF from a started driver is compile-failed.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            with (
                mock.patch.object(
                    runner, "get_full_backend_driver",
                    return_value=mock.MagicMock(),
                ),
                mock.patch.object(
                    runner, "build_full_backend_program",
                    side_effect=CompileFailed(
                        "batch driver exited (EOF on stdout)"
                    ),
                ),
            ):
                rec = self._compile(
                    self._cell(), out, compiler="jvm-full-backend",
                    native_ghc=sys.executable,
                )
        self.assertEqual(rec["status"], "compile-failed")

    def test_full_backend_driver_bad_json_is_compile_failed(self) -> None:
        # Malformed JSON from a started driver is compile-failed.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            with (
                mock.patch.object(
                    runner, "get_full_backend_driver",
                    return_value=mock.MagicMock(),
                ),
                mock.patch.object(
                    runner, "build_full_backend_program",
                    side_effect=CompileFailed(
                        "batch driver startup produced no READY line: ???"
                    ),
                ),
            ):
                rec = self._compile(
                    self._cell(), out, compiler="jvm-full-backend",
                    native_ghc=sys.executable,
                )
        self.assertEqual(rec["status"], "compile-failed")

    def test_timed_subprocess_timeout_is_compile_timeout(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            with mock.patch.object(
                runner.subprocess, "run",
                side_effect=subprocess.TimeoutExpired("ghc", 60.0),
            ):
                rec = self._compile(
                    self._cell(), out, native_ghc=sys.executable
                )
        self.assertEqual(rec["status"], "compile-timeout")
        self.assertTrue(rec.get("censored", False))


class DriverReadlineTests(unittest.TestCase):
    def _driver_with_stdout(self, tmp: str, stdout) -> FullBackendDriver:
        build_root = Path(tmp) / "build"
        (build_root / "jvm" / "compiler").mkdir(parents=True)
        driver = FullBackendDriver(
            java=sys.executable, build_root=build_root
        )
        proc = mock.MagicMock()
        proc.stdout = stdout
        driver._proc = proc
        return driver

    def test_readline_eof_is_compile_failed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            stdout = mock.MagicMock()
            stdout.readline.return_value = ""
            driver = self._driver_with_stdout(tmp, stdout)
            with self.assertRaises(CompileFailed):
                driver._readline(5.0)

    def test_readline_timeout_is_timeout_expired(self) -> None:
        import threading

        with tempfile.TemporaryDirectory() as tmp:
            stdout = mock.MagicMock()
            # A reader that stays blocked past the deadline.
            stdout.readline.side_effect = (
                lambda: threading.Event().wait(5.0) or ""
            )
            driver = self._driver_with_stdout(tmp, stdout)
            with self.assertRaises(subprocess.TimeoutExpired):
                driver._readline(0.05)

    def test_readline_error_is_compile_failed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            stdout = mock.MagicMock()
            stdout.readline.side_effect = ValueError("closed")
            driver = self._driver_with_stdout(tmp, stdout)
            with self.assertRaises(CompileFailed):
                driver._readline(5.0)


class EnsureRuntimeProgramTests(unittest.TestCase):
    def _cell(self) -> dict:
        return {"id": "tail-sum", "variant": "int64",
                "path": "tier1/tail-sum"}

    def _ensure(self, cell: dict, out: Path, status: str):
        with mock.patch.object(
            runner, "compile_cell",
            return_value={"status": status, "note": f"boom: {status}"},
        ):
            return runner.ensure_runtime_program(
                cell, runtime="temurin", out_dir=out, repo_root=ROOT,
                native_ghc=sys.executable, stage1=None, stage2_jar=None,
                java="java", opt="O1", profile="native", prune="pruned",
                compile_timeout_s=60.0,
            )

    def test_compile_failed_status_preserved(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            program, builder, status, note = self._ensure(
                self._cell(), Path(tmp), "compile-failed"
            )
        self.assertIsNone(program)
        self.assertEqual(builder, "jvm-full-backend")
        self.assertEqual(status, "compile-failed")
        self.assertIn("boom", note)

    def test_compile_timeout_status_preserved(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            program, builder, status, _ = self._ensure(
                self._cell(), Path(tmp), "compile-timeout"
            )
        self.assertIsNone(program)
        self.assertEqual(status, "compile-timeout")

    def test_missing_prerequisite_status_preserved(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            program, builder, status, _ = self._ensure(
                self._cell(), Path(tmp), "missing-prerequisite"
            )
        self.assertIsNone(program)
        self.assertEqual(status, "missing-prerequisite")


class CompileWallNsTests(unittest.TestCase):
    def test_compile_cell_records_integer_wall_ns(self) -> None:
        cell = {"id": "tail-sum", "variant": "int64",
                "path": "tier1/tail-sum"}
        with tempfile.TemporaryDirectory() as tmp:
            rec = runner.compile_cell(
                cell, compiler="native-ghc", opt="O1",
                out_dir=Path(tmp), repo_root=ROOT,
                native_ghc=sys.executable, stage1=None, stage2_jar=None,
                java="java", artifact="pruned", profile="native",
                timeout_s=60.0,
            )
        self.assertIn("wall_ns", rec)
        self.assertIsInstance(rec["wall_ns"], int)
        self.assertNotIsInstance(rec["wall_ns"], bool)
        self.assertGreaterEqual(rec["wall_ns"], 0)


class DriverStartupCleanupTests(unittest.TestCase):
    def _driver(self, tmp: str) -> FullBackendDriver:
        build_root = Path(tmp) / "build"
        (build_root / "jvm" / "compiler").mkdir(parents=True)
        return FullBackendDriver(
            java=sys.executable, build_root=build_root
        )

    def test_driver_start_cleans_up_popen_on_ready_eof(self) -> None:
        # EOF after launch is a run failure, never a refusal.
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch("subprocess.Popen") as popen_cls:
                proc = popen_cls.return_value
                proc.stdout.readline.return_value = ""
                proc.pid = 1 << 30
                driver = self._driver(tmp)
                with self.assertRaises(CompileFailed):
                    driver.start()
                self.assertIsNone(driver._proc)
                proc.wait.assert_called()

    def test_driver_start_cleans_up_popen_on_ready_timeout(self) -> None:
        # A silent driver surfaces TimeoutExpired (compile-timeout).
        with tempfile.TemporaryDirectory() as tmp:
            with (
                mock.patch("subprocess.Popen") as popen_cls,
                mock.patch.object(
                    FullBackendDriver, "_readline",
                    side_effect=subprocess.TimeoutExpired(
                        "FullBackendDriver", 300.0
                    ),
                ),
            ):
                proc = popen_cls.return_value
                proc.pid = 1 << 30
                proc.wait.side_effect = subprocess.TimeoutExpired("jvm", 30)
                driver = self._driver(tmp)
                with self.assertRaises(subprocess.TimeoutExpired):
                    driver.start()
                self.assertIsNone(driver._proc)
                proc.wait.assert_called()
                self.assertTrue(proc.kill.called or proc.terminate.called)

    def test_driver_start_real_pipe_timeout_does_not_hang(self) -> None:
        # A daemon reader blocked in a real pipe's readline() must not
        # deadlock stop(): the child is terminated and reaped before any
        # pipe is closed, so startup timeout raises promptly.
        import time

        real_popen = subprocess.Popen
        spawned: list = []

        def _spawn(*args, **kwargs):
            proc = real_popen(
                [sys.executable, "-c", "import time; time.sleep(30)"],
                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL, text=True, bufsize=1,
                start_new_session=True,
            )
            spawned.append(proc)
            return proc

        with tempfile.TemporaryDirectory() as tmp:
            driver = self._driver(tmp)
            with mock.patch("subprocess.Popen", side_effect=_spawn):
                start = time.monotonic()
                with self.assertRaises(subprocess.TimeoutExpired):
                    driver.start(timeout=0.15)
                elapsed = time.monotonic() - start
            self.assertLess(
                elapsed, 2.0,
                f"startup timeout must not hang on stdout.close "
                f"({elapsed:.2f}s)",
            )
        self.assertIsNone(driver._proc)
        self.assertEqual(len(spawned), 1)
        self.assertIsNotNone(
            spawned[0].poll(), "timed-out child must be dead after stop()"
        )


class DeterministicJarTests(unittest.TestCase):
    def _package(self, tmp: Path, name: str) -> Path:
        raw = tmp / "raw.jar"
        with zipfile.ZipFile(raw, "w") as jar:
            jar.writestr("hs/Main.class", b"APP")
            jar.writestr("hs/Main.link.json", b"{}")
        rts = tmp / "rts.jar"
        with zipfile.ZipFile(rts, "w") as jar:
            jar.writestr("ghcjvm/rts/JarMain.class", b"RTS")
        bc = tmp / "bc.jar"
        with zipfile.ZipFile(bc, "w") as jar:
            jar.writestr("org/bc/X.class", b"BC")
        native_json = tmp / "native.json"
        native_json.write_text('{"schema":1}', encoding="utf-8")
        dylib = tmp / "libposixsignal.dylib"
        dylib.write_bytes(b"DYLIB")
        out = tmp / name
        package_self_contained_jar(
            raw, out, rts_jar=rts, bc_jar=bc,
            native_json=native_json, posi_dylib=dylib,
        )
        return out

    def test_package_self_contained_jar_is_byte_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            first = self._package(tmp_path, "first.jar")
            second = self._package(tmp_path, "second.jar")

            def digest(path: Path) -> str:
                return hashlib.sha256(path.read_bytes()).hexdigest()

            self.assertEqual(digest(first), digest(second))
            with zipfile.ZipFile(second) as jar:
                for info in jar.infolist():
                    self.assertEqual(
                        info.date_time, (1980, 1, 1, 0, 0, 0),
                        info.filename,
                    )


class ProvenanceTests(unittest.TestCase):
    def test_source_repo_resolution_without_hardcoded_path(self) -> None:
        source = Path(compile_adapters.__file__).read_text(encoding="utf-8")
        self.assertNotIn("/Users/", source)
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.dict(
                os.environ, {"GHCJVM_SOURCE_REPO": tmp}
            ):
                self.assertEqual(
                    compile_adapters._resolve_source_repo(), Path(tmp)
                )
        prov = full_backend_provenance()
        self.assertEqual(
            set(prov), {"repo_root", "source_repo", "build_root"}
        )
        for value in prov.values():
            self.assertTrue(Path(value).is_absolute(), value)
        self.assertTrue(Path(prov["repo_root"]).is_dir())
        self.assertEqual(Path(prov["repo_root"]), compile_adapters.REPO_ROOT)

    def test_source_repo_worktree_git_file_fallback(self) -> None:
        # A worktree checkout without its own .build falls back to the
        # main checkout recorded in its .git file when that main
        # checkout has a .build directory.
        with tempfile.TemporaryDirectory() as tmp:
            fake_main = Path(tmp) / "main"
            (fake_main / ".build").mkdir(parents=True)
            (fake_main / ".git" / "worktrees" / "wt").mkdir(parents=True)
            wt = Path(tmp) / "wt"
            wt.mkdir()
            (wt / ".git").write_text(
                f"gitdir: {fake_main}/.git/worktrees/wt\n",
                encoding="utf-8",
            )
            env = dict(os.environ)
            env.pop("GHCJVM_SOURCE_REPO", None)
            with (
                mock.patch.dict(os.environ, env, clear=True),
                mock.patch.object(
                    compile_adapters, "REPO_ROOT", wt
                ),
            ):
                self.assertEqual(
                    compile_adapters._resolve_source_repo(), fake_main
                )


if __name__ == "__main__":
    unittest.main()
