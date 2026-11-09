# SPDX-License-Identifier: Apache-2.0
"""Full Java backend: adapter routing, runtime flags, and packaging."""
from __future__ import annotations

import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HARNESS = ROOT / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from compile_adapters import (  # noqa: E402
    COMPILERS,
    FULL_BACKEND_ENTRY_JSON,
    FULL_BACKEND_MANIFEST,
    CompileRefused,
    build_command,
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


if __name__ == "__main__":
    unittest.main()
