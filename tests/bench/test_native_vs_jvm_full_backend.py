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
        self.assertIn("-Dghcjvm.reexec.granted=1", argv)
        self.assertIn("--enable-native-access=ALL-UNNAMED", argv)
        self.assertIn("-Dghcjvm.allowUserFfi=true", argv)
        self.assertIn("-Xmx1g", argv)
        self.assertIn("-jar", argv)

    def test_pure_profile_keeps_ffi_false(self) -> None:
        argv = runner.jvm_runtime_argv("java", Path("/tmp/p.jar"), "pure")
        self.assertIn("-Dghcjvm.allowUserFfi=false", argv)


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
    def test_driver_start_cleans_up_popen_on_ready_eof(self) -> None:
        with mock.patch("subprocess.Popen") as popen_cls:
            proc = popen_cls.return_value
            proc.stdout.readline.return_value = ""
            proc.pid = 1 << 30
            driver = FullBackendDriver(java="java")
            with self.assertRaises(CompileRefused):
                driver.start()
            self.assertIsNone(driver._proc)
            proc.wait.assert_called()

    def test_driver_start_cleans_up_popen_on_ready_timeout(self) -> None:
        with (
            mock.patch("subprocess.Popen") as popen_cls,
            mock.patch.object(
                FullBackendDriver, "_readline",
                side_effect=CompileRefused(
                    "batch driver read timed out"
                ),
            ),
        ):
            proc = popen_cls.return_value
            proc.pid = 1 << 30
            proc.wait.side_effect = subprocess.TimeoutExpired("jvm", 30)
            driver = FullBackendDriver(java="java")
            with self.assertRaises(CompileRefused):
                driver.start()
            self.assertIsNone(driver._proc)
            proc.wait.assert_called()
            self.assertTrue(proc.kill.called or proc.terminate.called)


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


if __name__ == "__main__":
    unittest.main()
