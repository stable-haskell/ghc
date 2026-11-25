# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend runner guards (Track F, INV-TEST-003).

Positive (+): identical source hashes pair; byte-identical stdout with
metrics on both sides records BOTH native_ms and target_ms from the
SAME canonical program; honest compiler refusals (exit 3) become
``unsupported-canonical-gap`` with no timings recorded.

Negative (-): mismatched or missing source hashes raise fail-closed
(ValueError, never a ratio); differing stdout never pairs; the runner
refuses to write ``perf-history.json`` or any ``*-summary.json``.
"""
from __future__ import annotations

import argparse
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb


FAKE_STDOUT = "1 42\n2 43\nchecksum 99\n"
FAKE_SAMPLES = [1000000, 2000000, 3000000]  # ns -> mean 2.0 ms


def _args(**over: object) -> argparse.Namespace:
    base: dict[str, object] = {
        "ghc": "ghc", "dotnet": "dotnet", "wasmtime": "wasmtime",
        "clang": "clang", "compiler": "canonical-multibackend-compile",
        "libdir": "fake-libdir",
        "timeout": 60, "iterations": 3, "warmup": 1, "seed": 1,
    }
    base.update(over)
    return argparse.Namespace(**base)  # type: ignore[arg-type]


class SourcePairingGuardTests(unittest.TestCase):
    def test_identical_hashes_pair(self) -> None:
        cmb.check_source_pairing("abc123", "abc123")

    def test_mismatched_hashes_raise_fail_closed(self) -> None:
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("abc123", "def456")

    def test_missing_native_hash_raises(self) -> None:
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("", "def456")
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(None, "def456")  # type: ignore[arg-type]

    def test_missing_target_hash_raises(self) -> None:
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("abc123", "")
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("abc123", None)  # type: ignore[arg-type]


class MetricsAndArgvTests(unittest.TestCase):
    def test_parse_metrics_sidecar_means_ns_to_ms(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            sidecar = Path(tmp) / "m.txt"
            sidecar.write_text(
                "benchmark fib\nwarmup 1\niterations 3\nseed_base 1\n"
                "sample 0 seed=1 result=42 wall_ns=1000000\n"
                "sample 1 seed=2 result=43 wall_ns=2000000\n"
                "sample 2 seed=3 result=44 wall_ns=3000000\n",
                encoding="utf-8")
            self.assertEqual(cmb.parse_metrics_sidecar(sidecar),
                             [1.0, 2.0, 3.0])

    def test_parse_metrics_sidecar_ignores_non_sample_lines(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            sidecar = Path(tmp) / "m.txt"
            sidecar.write_text("benchmark fib\nnote hi\n",
                               encoding="utf-8")
            self.assertEqual(cmb.parse_metrics_sidecar(sidecar), [])

    def test_build_argv_deterministic_and_sorted(self) -> None:
        first = cmb.build_argv({"n": 26, "b": 1}, 3, 1, 1)
        second = cmb.build_argv({"b": 1, "n": 26}, 3, 1, 1)
        self.assertEqual(first, second)
        self.assertIn("--iterations=3", first)
        self.assertIn("--warmup=1", first)
        self.assertIn("--seed=1", first)
        self.assertIn("--n=26", first)

    def test_target_exec_uses_compiled_artifact(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            dll = work / "target.dll"
            dll.write_bytes(b"fake-dll")
            cmd = cmb.target_exec_command(
                "clr", dll, _args(dotnet="/x/dotnet"), ["--seed=1"], work)
            self.assertEqual(cmd[0], "/x/dotnet")
            self.assertIn(str(dll), cmd)
            wasm = work / "target.wasm"
            wasm.write_bytes(b"fake-wasm")
            cmd = cmb.target_exec_command(
                "wasmgc", wasm, _args(wasmtime="/x/wasmtime"),
                ["--seed=1"], work)
            self.assertIn(str(wasm), cmd)
            self.assertNotIn("live-", " ".join(cmd))
            self.assertNotIn("mini", " ".join(cmd))


class ProtectedOutputTests(unittest.TestCase):
    def _main_exit(self, out_name: str) -> int:
        argv = ["run_canonical_multibackend.py",
                "--compiler", "false",
                "--out", out_name]
        old = sys.argv
        sys.argv = argv
        try:
            return cmb.main()
        finally:
            sys.argv = old

    def test_refuses_perf_history(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = str(Path(tmp) / "perf-history.json")
            self.assertEqual(self._main_exit(target), 2)
            self.assertFalse(Path(target).exists())

    def test_refuses_existing_summary_shape(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = str(Path(tmp) / "wasmgc-wasmtime47-bench-summary.json")
            self.assertEqual(self._main_exit(target), 2)
            self.assertFalse(Path(target).exists())


class RunCellHonestyTests(unittest.TestCase):
    def _cell(self, source: Path) -> dict:
        return {"benchmark": "fib", "variant": "default", "tier": "tier1",
                "source": str(source), "parameters": {"n": 26}}

    @staticmethod
    def _sh_quote(text: str) -> str:
        assert "'" not in text, "fixture text must avoid single quotes"
        return "'" + text.replace("\n", "\\n") + "'"

    def _write_fake_exe(self, path: Path, stdout_text: str,
                        samples: list[int]) -> None:
        """Fake program: honors --metrics-out=PATH, prints fixed stdout."""
        sidecar = "\\n".join(
            f"sample {i} seed=1 result=42 wall_ns={ns}"
            for i, ns in enumerate(samples))
        path.write_text(
            "#!/bin/sh\n"
            "for a in \"$@\"; do case \"$a\" in --metrics-out=*)\n"
            f"  printf '{sidecar}\\n' > \"${{a#--metrics-out=}}\";"
            " break;; esac; done\n"
            f"printf {self._sh_quote(stdout_text)}\n",
            encoding="utf-8")
        path.chmod(0o755)

    def _fake_ghc(self, path: Path, template_exe: Path) -> None:
        """Fake ghc: `-o OUT` copies a prebuilt exe template (exit 0)."""
        path.write_text(
            "#!/bin/sh\n"
            "OUT=''; while [ $# -gt 0 ]; do case \"$1\" in -o) OUT=\"$2\";"
            " shift 2;; *) shift;; esac; done\n"
            f"cp {self._sh_quote(str(template_exe))} \"$OUT\"\n"
            "chmod 755 \"$OUT\"\n",
            encoding="utf-8")
        path.chmod(0o755)

    def _fake_target_tool(self, path: Path, stdout_text: str,
                          samples: list[int]) -> None:
        self._write_fake_exe(path, stdout_text, samples)

    def test_unsupported_gap_records_no_timings(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            source = work / "Main.hs"
            source.write_text("module Main where\nmain = putStrLn \"hi\"\n",
                              encoding="utf-8")
            ghc = work / "fake-ghc"
            native_template = work / "native-template"
            self._write_fake_exe(native_template, FAKE_STDOUT, FAKE_SAMPLES)
            self._fake_ghc(ghc, native_template)
            compiler = work / "fake-compiler"
            compiler.write_text(
                "#!/bin/sh\n"
                "echo 'CANONICAL_COMPILE_UNSUPPORTED stage=emit-target"
                " reason=foreign calls are unsupported'\n"
                "exit 3\n", encoding="utf-8")
            compiler.chmod(0o755)
            got = cmb.run_cell(self._cell(source), "clr",
                               _args(ghc=str(ghc),
                                     compiler=str(compiler)),
                               work, work, work / "cells")
            self.assertEqual(got["status"],
                             cmb.STATUS_GAP)
            self.assertNotIn("native_ms", got)
            self.assertNotIn("target_ms", got)
            self.assertNotIn("ratio_target_over_native", got)
            self.assertIsNone(got["target_source_sha256"])

    def test_paired_cell_uses_same_source_both_timings(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            source = work / "Main.hs"
            source.write_text("module Main where\nmain = putStrLn \"hi\"\n",
                              encoding="utf-8")
            ghc = work / "fake-ghc"
            native_template = work / "native-template"
            self._write_fake_exe(native_template, FAKE_STDOUT, FAKE_SAMPLES)
            self._fake_ghc(ghc, native_template)
            compiler = work / "fake-compiler"
            compiler.write_text(
                "#!/bin/sh\n"
                "ART=''; while [ $# -gt 0 ]; do case \"$1\" in --out)"
                " ART=\"$2\"; shift 2;; *) shift;; esac; done\n"
                "printf 'fake-dll' > \"$ART\"\n"
                "echo 'CANONICAL_COMPILE_OK target=clr modules=2"
                " out=\"$ART\" bytes=8'\n", encoding="utf-8")
            compiler.chmod(0o755)
            dotnet = work / "fake-dotnet"
            self._fake_target_tool(dotnet, FAKE_STDOUT, FAKE_SAMPLES)
            got = cmb.run_cell(self._cell(source), "clr",
                               _args(ghc=str(ghc), compiler=str(compiler),
                                     dotnet=str(dotnet)),
                               work, work, work / "cells")
            self.assertEqual(got["status"], cmb.STATUS_PAIRED,
                             msg=str(got.get("note")))
            self.assertEqual(got["native_source_sha256"],
                             got["target_source_sha256"])
            self.assertAlmostEqual(got["native_ms"], 2.0)
            self.assertAlmostEqual(got["target_ms"], 2.0)
            self.assertAlmostEqual(got["ratio_target_over_native"], 1.0)

    def test_stdout_mismatch_never_pairs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            source = work / "Main.hs"
            source.write_text("module Main where\nmain = putStrLn \"hi\"\n",
                              encoding="utf-8")
            ghc = work / "fake-ghc"
            native_template = work / "native-template"
            self._write_fake_exe(native_template, FAKE_STDOUT, FAKE_SAMPLES)
            self._fake_ghc(ghc, native_template)
            compiler = work / "fake-compiler"
            compiler.write_text(
                "#!/bin/sh\n"
                "ART=''; while [ $# -gt 0 ]; do case \"$1\" in --out)"
                " ART=\"$2\"; shift 2;; *) shift;; esac; done\n"
                "printf 'fake-dll' > \"$ART\"\n"
                "echo 'CANONICAL_COMPILE_OK target=clr modules=2'\n",
                encoding="utf-8")
            compiler.chmod(0o755)
            dotnet = work / "fake-dotnet"
            self._fake_target_tool(dotnet, "DIFFERENT\n", FAKE_SAMPLES)
            got = cmb.run_cell(self._cell(source), "clr",
                               _args(ghc=str(ghc), compiler=str(compiler),
                                     dotnet=str(dotnet)),
                               work, work, work / "cells")
            self.assertEqual(got["status"], cmb.STATUS_MISMATCH)
            self.assertNotIn("native_ms", got)
            self.assertNotIn("target_ms", got)
            self.assertNotIn("ratio_target_over_native", got)


if __name__ == "__main__":
    unittest.main()
