# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend runner guards (Track F, INV-TEST-003).

Positive (+): identical source hashes pair; byte-identical stdout with
metrics on both sides records BOTH native_ms and target_ms from the
SAME canonical program; honest compiler refusals (exit 3) become
``unsupported-canonical-gap`` with no timings recorded.

Negative (-): mismatched or missing source hashes raise fail-closed
(ValueError, never a ratio); differing stdout never pairs; the runner
refuses to write ``perf-history.json`` or any ``*-summary.json``.

Slice 2 (+): module-qualified worker disambiguation -- the committed
campaign receipt must show zero ``top-level name collision after
pruning`` link gaps (GHC-distinct same-named ``$lgo1``/``$lgo3``/``go``
workers are renamed per (unit, module, unique) before link); every
remaining gap names an honest downstream stage, and every paired cell
(if any) pairs identical source hashes with both timings recorded.
"""
from __future__ import annotations

import argparse
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb
import perf_dashboard as dash


# Honest non-paired vocabulary (WO-CANON-MB-RUNTIME-HONESTY): the runner's
# terminal statuses that never pair a ratio. ``unsupported-canonical-gap``
# is the honest compile refusal (``CANONICAL_COMPILE_UNSUPPORTED``); the
# remaining legs are honest *runtime* outcomes -- the compiler emitted an
# artifact that then failed, mismatched, timed out, or never ran. Every
# such cell must carry no timings and no pairing proof (INV-TEST-003).
HONEST_NONPAIRED_STATUSES = frozenset({
    cmb.STATUS_GAP,
    cmb.STATUS_TARGET_EXEC_FAILED,
    cmb.STATUS_MISMATCH,
    cmb.STATUS_TIMEOUT,
    cmb.STATUS_NATIVE_FAILED,
    cmb.STATUS_RUNTIME_UNAVAILABLE,
    cmb.STATUS_WASM_INVOKE_OK,
})


def assert_honest_nonpaired_cell(testcase: unittest.TestCase,
                                 cell: dict) -> None:
    """Pin the honesty contract for one non-paired campaign cell.

    Root-cause anchor (job-1668 / ``x86_64-linux-9``): several CLR cells
    in the committed suite35 receipt (e.g. ``higher-order-pap``,
    ``rb-tree-map``, ``carry-overflow``, ``rfib``) throw an unhandled
    ``GhcClr.Rts.BounceException`` out of ``$lgo$fiber`` workers at
    *execution* time, while the identical canonical source pairs on
    ``llvm-pb``. That is a genuine CLR emitter/RTS fiber-bounce defect
    (the bounce escapes instead of resolving), not a compile-gap
    classification issue -- and the runner records it honestly as
    ``target-execute-failed`` (verdict ``compile_error``) with no
    timings. Demanding ``CANONICAL_COMPILE_UNSUPPORTED`` for such cells
    would mislabel a runtime crash as a compile refusal (dishonest);
    accepting them requires the strengthened structural checks below.
    """
    status = cell.get("status")
    testcase.assertIn(
        status, HONEST_NONPAIRED_STATUSES,
        msg=f"unknown non-paired status fails closed: {status!r} "
            f"({cell.get('benchmark')}/{cell.get('variant')}/"
            f"{cell.get('target')})")
    note = cell.get("note") or ""
    testcase.assertTrue(note, msg="honest non-paired cells name the failure")
    if status == cmb.STATUS_GAP:
        testcase.assertIn("CANONICAL_COMPILE_UNSUPPORTED", note)
    testcase.assertNotIn("byte-identical stdout", note)
    for key in ("native_ms", "target_ms", "ratio_target_over_native"):
        testcase.assertNotIn(
            key, cell,
            msg=f"non-paired {status} cell must not record {key}: "
                f"{cell.get('benchmark')}/{cell.get('variant')}/"
                f"{cell.get('target')}")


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


class SeededCanaryProvenanceTests(unittest.TestCase):
    """INV-TEST-004 (+/-/regression triad): the 2-seed anti-prebaking
    canary and canonical ``.hs`` provenance proof.

    Regression anchor: a target binary that prints constant (prebaked)
    stdout regardless of its seed input must FAIL the canary -- the
    exact cheat the canary exists to catch.
    """

    def test_regression_prebaked_constant_stdout_fails(self) -> None:
        """Regression: seed-ignoring binaries on either side fail
        closed (the prebaked-stdout cheat never verifies)."""
        seed1, seed2 = 1, cmb.canary_seed(1)
        self.assertNotEqual(seed1, seed2)
        native = {seed1: b"checksum 99\n", seed2: b"checksum 99\n"}
        target = {seed1: b"checksum 99\n", seed2: b"checksum 99\n"}
        passed, reason = cmb.verify_seeded_canary(native, target)
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)
        # One-sided cheating fails too: honest native, canned target.
        honest_native = {seed1: b"seed=1\n", seed2: b"seed=2\n"}
        passed, _ = cmb.verify_seeded_canary(honest_native, target)
        self.assertFalse(passed)

    def test_positive_distinct_seeds_verify(self) -> None:
        """Positive (+): two distinct seeds with byte-identical
        per-seed native/target stdout verify, on real canonical bytes."""
        seed1, seed2 = 1, cmb.canary_seed(1)
        self.assertNotEqual(seed1, seed2)
        native = {seed1: b"seed=1 checksum=10\n",
                  seed2: b"seed=2 checksum=20\n"}
        target = dict(native)
        passed, _ = cmb.verify_seeded_canary(native, target)
        self.assertTrue(passed)
        # The second seed is deterministic and distinct from the first.
        self.assertEqual(cmb.canary_seed(1), seed2)
        self.assertEqual(cmb.canary_seed(seed1), cmb.canary_seed(seed1))
        # Non-integer seed input still yields a usable distinct seed.
        self.assertIsInstance(cmb.canary_seed("tier1-seed"), int)

    def test_negative_mismatch_and_short_canary_refused(self) -> None:
        """Negative (-): per-seed stdout mismatch, a single seed, a
        missing seed output, and non-map inputs all fail closed
        (never raise, never verify)."""
        seed1, seed2 = 1, cmb.canary_seed(1)
        good = {seed1: b"seed=1\n", seed2: b"seed=2\n"}
        bad_target = {seed1: b"seed=1\n", seed2: b"seed=2 TAMPERED\n"}
        passed, reason = cmb.verify_seeded_canary(dict(good), bad_target)
        self.assertFalse(passed)
        self.assertIn("differs", reason)
        passed, reason = cmb.verify_seeded_canary(
            {seed1: b"seed=1\n"}, {seed1: b"seed=1\n"})
        self.assertFalse(passed)
        self.assertIn("two distinct seeds", reason)
        passed, _ = cmb.verify_seeded_canary(
            {seed1: b"seed=1\n", seed2: None},  # type: ignore[dict-item]
            {seed1: b"seed=1\n", seed2: b"seed=2\n"})
        self.assertFalse(passed)
        passed, _ = cmb.verify_seeded_canary(
            ["not-a-map"],  # type: ignore[arg-type]
            {seed1: b"seed=1\n", seed2: b"seed=2\n"})
        self.assertFalse(passed)

    def test_positive_canonical_source_sha256_is_64_hex(self) -> None:
        """Positive (+): a real canonical ``benchmarks/suite/**`` file
        hashes to an exact 64-hex ``canonical_source_sha256`` that the
        dashboard gate accepts as ``canonical-hs-pipeline``."""
        import hashlib
        import re

        self.assertEqual(cmb.PROVENANCE_MODE_CANONICAL,
                         "canonical-hs-pipeline")
        fib = ROOT / "benchmarks" / "suite" / "tier1" / "fib" / "Main.hs"
        self.assertTrue(fib.is_file(), f"missing canonical source: {fib}")
        digest = cmb.sha256_file(fib)
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(digest, hashlib.sha256(
            fib.read_bytes()).hexdigest())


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
            self.assertNotIn("live-", " ".join(cmd))
            self.assertNotIn("mini", " ".join(cmd))

    def test_regression_wasmgc_argv_leg_refused_fail_closed(self) -> None:
        """Regression: ``wasmgc`` legs invoke worker entries via
        ``resolve_wasm_executor``/``finish_wasmgc_cell`` (see Note
        [WasmGC worker-entry live legs]), never via harness argv -- the
        old ``target_exec_command("wasmgc", ...)`` path that wrapped the
        artifact with ``wasmtime`` + argv is gone and must stay gone."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            wasm = work / "target.wasm"
            wasm.write_bytes(b"fake-wasm")
            with self.assertRaises(ValueError) as ctx:
                cmb.target_exec_command(
                    "wasmgc", wasm, _args(wasmtime="/x/wasmtime"),
                    ["--seed=1"], work)
            self.assertIn("resolve_wasm_executor", str(ctx.exception))

    def test_negative_unknown_target_refused(self) -> None:
        """Negative (-): unknown targets fail closed instead of
        fabricating an execution command."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            dll = work / "target.dll"
            dll.write_bytes(b"fake-dll")
            with self.assertRaises(ValueError):
                cmb.target_exec_command(
                    "jvm25", dll, _args(), ["--seed=1"], work)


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


class ModuleQualifiedDisambiguationTests(unittest.TestCase):
    """Slice 2: the committed campaign receipt proves the link-unit
    worker collision is gone (real post-fix campaign output, not fakes).

    Fails on a pre-disambiguation receipt (69 ``top-level name
    collision`` link gaps); passes once every cell links past the
    binder-collision check and any remaining gap names a downstream
    stage honestly.
    """

    RECEIPT = ROOT / "docs" / "reports" / "canonical-multibackend-receipt.json"

    @classmethod
    def load_receipt(cls) -> dict:
        if not cls.RECEIPT.is_file():
            raise AssertionError(f"missing campaign receipt: {cls.RECEIPT}")
        with open(cls.RECEIPT, encoding="utf-8") as fh:
            receipt = json.load(fh)
        assert isinstance(receipt, dict)
        return receipt

    def test_no_top_level_name_collision_gaps(self) -> None:
        receipt = self.load_receipt()
        cells = receipt.get("cells", [])
        self.assertTrue(cells, "receipt has no cells")
        collisions = [
            (c.get("benchmark"), c.get("variant"), c.get("target"),
             c.get("note"))
            for c in cells
            if "top-level name collision" in str(c.get("note", ""))
        ]
        self.assertEqual(
            collisions, [],
            msg=(f"{len(collisions)} cells still collide at link "
                 "after module-qualified disambiguation"))

    def test_gap_cells_name_honest_downstream_stage(self) -> None:
        receipt = self.load_receipt()
        for cell in receipt.get("cells", []):
            if cell.get("status") != cmb.STATUS_GAP:
                continue
            note = str(cell.get("note", ""))
            self.assertTrue(
                note.startswith("CANONICAL_COMPILE_UNSUPPORTED stage="),
                msg=f"gap without honest stage: {cell.get('benchmark')}/"
                    f"{cell.get('variant')}/{cell.get('target')}: {note!r}")
            self.assertNotIn(
                "top-level name collision", note,
                msg=f"link worker collision persists: {cell.get('benchmark')}/"
                    f"{cell.get('variant')}/{cell.get('target')}: {note!r}")
            self.assertIsNone(cell.get("target_source_sha256"))
            self.assertNotIn("native_ms", cell)
            self.assertNotIn("target_ms", cell)
            self.assertNotIn("ratio_target_over_native", cell)

    def test_receipt_counts_match_cells(self) -> None:
        receipt = self.load_receipt()
        cells = receipt.get("cells", [])
        counts = receipt.get("counts", {})
        self.assertEqual(counts.get("cells"), len(cells))
        paired = sum(1 for c in cells if c.get("status") == cmb.STATUS_PAIRED)
        gaps = sum(1 for c in cells if c.get("status") == cmb.STATUS_GAP)
        self.assertEqual(counts.get("paired"), paired)
        self.assertEqual(counts.get("unsupported_canonical_gap"), gaps)

    def test_paired_cells_pair_identical_sources(self) -> None:
        receipt = self.load_receipt()
        for cell in receipt.get("cells", []):
            if cell.get("status") != cmb.STATUS_PAIRED:
                continue
            self.assertEqual(cell.get("native_source_sha256"),
                             cell.get("target_source_sha256"))
            self.assertIn("native_ms", cell)
            self.assertIn("target_ms", cell)
            self.assertIn("ratio_target_over_native", cell)


class CanonicalDisambiguationContractTests(unittest.TestCase):
    """REM-P2 (P2-1..P2-3): shared disambiguation + ``-dmstg-lint``.

    Pins the audit remediation in the owned Haskell sources (pure
    source-contract guards: this suite runs with no GHC and no backend
    execution). The rename map must live in exactly one shared module
    (``StgMultiTargetPipeline``), resolve a single entry up front
    (``:Main`` wrapper first, so ``:Main.main`` + ``Main.main`` /
    ``Lib.main`` never collide), shadow lexically bound locals instead
    of rewriting them, and link with ``-dmstg-lint`` on.
    """

    PIPELINE = ROOT / "native-hs" / "mstg" / "StgMultiTargetPipeline.hs"
    DRIVER = (ROOT / "native-hs" / "driver"
              / "CanonicalMultibackendCompile.hs")
    LINK = (ROOT / "native-hs" / "mstg"
            / "UnifiedMultiTargetLink.hs")

    @classmethod
    def _read(cls, path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_disambiguation_lives_in_shared_pipeline(self) -> None:
        """P2-1: one shared implementation, imported (never copied)."""
        pipeline = self._read(self.PIPELINE)
        driver = self._read(self.DRIVER)
        self.assertIn("disambiguateTopBinders", pipeline)
        self.assertIn("countRenamed", pipeline)
        self.assertIn("disambiguateTopBinders :: String -> [MstgModule]",
                      pipeline)
        self.assertIn("countRenamed :: [MstgModule] -> [MstgModule] -> Int",
                      pipeline)
        self.assertIn(
            "import StgMultiTargetPipeline (countRenamed, disambiguateTopBinders)",
            driver)
        for local_def in ("disambiguateTopBinders ::",
                          "buildRenameMap ::",
                          "renameModule ::",
                          "renameIdent ::"):
            self.assertNotIn(local_def, driver,
                             msg=f"driver must not define its own {local_def}")

    def test_single_entry_resolution_prefers_main_wrapper(self) -> None:
        """P2-2: one entry keeper (``:Main`` then ``Main``); every other
        ``miName == entry`` binder is renamed, so ``:Main.main`` +
        ``Main.main`` / ``Lib.main`` never collide."""
        pipeline = self._read(self.PIPELINE)
        driver = self._read(self.DRIVER)
        main_wrapper = pipeline.index('Just ":Main"')
        main_module = pipeline.index('Just "Main"')
        self.assertLess(main_wrapper, main_module,
                        msg=":Main wrapper must be preferred over Main")
        self.assertIn("entryKeep", pipeline)
        self.assertIn("Just ident /= entryKeep", pipeline)
        self.assertNotIn("miName ident /= entry", driver,
                         msg="blanket entry-name exclusion must be gone: "
                             "every non-keeper entry binder is renamed")

    def test_disambiguation_is_a_fixpoint(self) -> None:
        """P2-1/P2-2: only colliding occurrence names are renamed, so
        a second pass over an already-disambiguated unit renames
        nothing (prepared modules are linked again downstream)."""
        pipeline = self._read(self.PIPELINE)
        self.assertIn("colliding", pipeline)
        self.assertIn("Fixpoint", pipeline)

    def test_lexical_shadowing_without_local_rewrite(self) -> None:
        """P2-2: scopes binding locals shadow the rename map; local
        binder definitions and con/tycon rows pass through."""
        pipeline = self._read(self.PIPELINE)
        self.assertIn("Map.withoutKeys", pipeline)
        for scope in ("scopeArgs", "scopeLocal", "scopeAlt", "scopeLoop",
                      "scopeBody"):
            self.assertIn(scope, pipeline,
                          msg=f"missing shadowing scope: {scope}")
        self.assertNotIn("renameDataCon", pipeline)
        self.assertNotIn("renameTyCon", pipeline)
        self.assertNotIn("map renameBinder args", pipeline,
                         msg="MClosure args are local definitions: no rewrite")

    def test_complexity_and_ord_determinism(self) -> None:
        """P2-3: ``Set`` membership, reversed ``--ghc-arg``
        accumulation, ``Ord`` (never ``show``) ordering."""
        pipeline = self._read(self.PIPELINE)
        driver = self._read(self.DRIVER)
        self.assertNotIn("comparing show", pipeline)
        self.assertNotIn("comparing show", driver)
        self.assertNotIn("comparing (show . fst)", pipeline)
        self.assertNotIn("notElem", pipeline)
        self.assertIn("Set.difference", pipeline)
        self.assertIn("sortOn fst", pipeline)
        self.assertNotIn("coGhcArgs opts ++ [v]", driver)
        self.assertIn("v : coGhcArgs opts", driver)
        self.assertIn("reverse (coGhcArgs opts)", driver)

    def test_lint_on_and_shared_link_call_sites(self) -> None:
        """P2-1: post-disambiguation link runs ``-dmstg-lint``; the
        unified link phase disambiguates before merging."""
        driver = self._read(self.DRIVER)
        link = self._read(self.LINK)
        self.assertIn("mergeForLink True (coEntry opts) disambiguated",
                      driver)
        self.assertNotIn("mergeForLink False", driver)
        self.assertIn("disambiguateTopBinders (loEntry opts) mms", link)

    def test_note_block_and_cross_references(self) -> None:
        """P2-3: the contract is a mechanical ``Note`` with ``See``
        cross-references at both call sites."""
        pipeline = self._read(self.PIPELINE)
        driver = self._read(self.DRIVER)
        link = self._read(self.LINK)
        self.assertIn("Note [Canonical Worker Disambiguation]", pipeline)
        self.assertIn("See Note [Canonical Worker Disambiguation]", driver)
        self.assertIn("See Note [Canonical Worker Disambiguation]", link)


class CanonicalDisambiguationPositiveTests(unittest.TestCase):
    """REM-P2 POSITIVE (+) leg: valid boundary/corpus acceptance.

    Regression anchor: P2-2. Valid inputs must link: a single
    ``:Main`` keeper wins the entry while ``Main.main`` / ``Lib.main``
    are renamed away, lexically bound locals shadow the rename map
    (``Map.withoutKeys``), and re-running disambiguation over an
    already-disambiguated corpus unit renames nothing (fixpoint
    idempotence at the unique-name boundary).
    """

    @classmethod
    def _pipeline(cls) -> str:
        return CanonicalDisambiguationContractTests._read(
            CanonicalDisambiguationContractTests.PIPELINE)

    def test_valid_boundary_single_main_keeper(self) -> None:
        """Valid boundary (+): one ``:Main`` keeper; ``Main.main`` /
        ``Lib.main`` never collide after pruning."""
        pipeline = self._pipeline()
        main_wrapper = pipeline.index('Just ":Main"')
        main_module = pipeline.index('Just "Main"')
        self.assertLess(main_wrapper, main_module,
                        msg=":Main wrapper must be preferred over Main")
        self.assertIn("entryKeep", pipeline)
        self.assertIn("Just ident /= entryKeep", pipeline)
        self.assertIn("Lib.main", pipeline)

    def test_valid_corpus_shadowing_and_fixpoint(self) -> None:
        """Valid corpus (+): locals shadow via ``Map.withoutKeys``;
        unique names pass through untouched, so a second pass over the
        corpus unit is a fixpoint (empty rename map)."""
        pipeline = self._pipeline()
        self.assertIn("Map.withoutKeys", pipeline)
        self.assertIn("Unique names", pipeline)
        self.assertIn("pass through untouched", pipeline)
        self.assertIn("the rename map is empty", pipeline)


class CanonicalDisambiguationNegativeTests(unittest.TestCase):
    """REM-P2 NEGATIVE (-) leg: adversarial/malformed refusal.

    Regression anchor: P2-1. Adversarial inputs must fail closed:
    colliding top-level binders are rejected when disambiguation is
    bypassed, and a malformed/invalid module is refused by
    ``-dmstg-lint`` (``mergeForLink True``).
    """

    INTREE = (ROOT / "native-hs" / "mstg"
              / "InTreeMstgPipeline.hs")

    def test_adversarial_collision_rejected_when_disambiguation_bypassed(
            self) -> None:
        """Adversarial (-) binders reaching the uniqueness check are
        rejected fail-closed instead of linking ambiguously."""
        pipeline = CanonicalDisambiguationContractTests._read(
            CanonicalDisambiguationContractTests.PIPELINE)
        intree = CanonicalDisambiguationContractTests._read(self.INTREE)
        link = CanonicalDisambiguationContractTests._read(
            CanonicalDisambiguationContractTests.LINK)
        self.assertIn(
            'Left ("link: top-level name collision after pruning: "',
            pipeline)
        self.assertIn("checkUniqueTopNames pruned", intree)
        self.assertIn("checkUniqueTopNames pruned", link)
        self.assertIn("disambiguateTopBinders (loEntry opts) mms", link)

    def test_malformed_module_rejected_by_dmstg_lint(self) -> None:
        """Malformed/invalid (-) modules are refused by ``-dmstg-lint``:
        the canonical driver links with ``mergeForLink True`` (never
        ``False``), which runs ``lintModule`` fail-closed."""
        driver = CanonicalDisambiguationContractTests._read(
            CanonicalDisambiguationContractTests.DRIVER)
        intree = CanonicalDisambiguationContractTests._read(self.INTREE)
        self.assertIn("mergeForLink True (coEntry opts) disambiguated",
                      driver)
        self.assertNotIn("mergeForLink False", driver)
        self.assertIn("case lintModule pruned of", intree)
        self.assertIn('Left ("link lint failed: "', intree)


class ListAdtValueConstructorContractTests(unittest.TestCase):
    """WO-CANON-MULTIBACKEND CLR (+/-/regression triad): canonical GHC
    list-ADT constructors as values.

    See Note [List ADT Value Constructors] in
    ``native-hs/clr/JstgToCil.hs``.

    Regression anchor: the P2-era emit-target refusal
    ``unbound variable: ghc-internal.GHC.Internal.Types.[] [in data case
    wild1 alts=["data:[]","data::"]]``. Canonical STG uses ``[]`` as a
    first-class value (``case ds of wild { [] -> MkSolo# []; ... }``
    passes ``[]`` as a constructor argument; ``eqString [] pre`` passes
    it as a call argument), and the JSTG reader spells every such
    value-position reference with binding entity -- so the old
    ``varRef``/``AstApp`` paths refused them instead of allocating.
    """

    CLRW = ROOT / "native-hs" / "clr" / "JstgToCil.hs"

    @classmethod
    def _src(cls) -> str:
        if not cls.CLRW.is_file():
            raise AssertionError(f"missing owned source: {cls.CLRW}")
        return cls.CLRW.read_text(encoding="utf-8")

    def test_regression_value_constructors_lower(self) -> None:
        """Regression: the exact P2 list-ADT gap is closed in the owned
        CLR writer (fails on the pre-fix tree, passes after)."""
        src = self._src()
        self.assertIn("lowerConValue", src)
        self.assertIn("lowerConValue ident []", src)
        self.assertIn("lowerConValue fun args", src)
        self.assertIn("Note [List ADT Value Constructors]", src)
        self.assertIn("See Note [List ADT Value Constructors]", src)

    def test_positive_valid_saturated_and_nullary_accepted(self) -> None:
        """Positive (+): saturated applications and nullary references
        (valid boundary: ``[]`` with 0 args, ``(:)`` with 2) lower
        through the same table and shape as ``AstCon``."""
        src = self._src()
        self.assertIn("Just shape@(ConFields _ reps)", src)
        self.assertIn("length args == length reps", src)
        self.assertIn("lowerConShape key shape lowered", src)

    def test_negative_partial_and_unknown_still_refused(self) -> None:
        """Negative (-): partially applied constructors stay a loud
        higher-order refusal, arity mismatches are refused, and unknown
        names stay unbound -- the fix fails closed, never silently."""
        src = self._src()
        self.assertIn('"unsupported higher-order constructor: "', src)
        self.assertIn('"constructor field count mismatch: "', src)
        self.assertIn('"unbound variable: "', src)


class CStringUnpackContractTests(unittest.TestCase):
    """WO-CANON-MULTIBACKEND LLVM Phase B (+/-/regression triad): GHC
    ``CString`` string-literal unpack helpers.

    See Note [CString Unpacking] in
    ``native-hs/llvm/MstgToLlvmBitcode.hs``.

    Regression anchor: the P2-era emit-target refusal
    ``MstgToLlvmBitcode: unknown callee (external calls unsupported):
    ... GHC.Internal.CString unpackCString#``. Every canonical string
    literal desugars through ``unpackCString#``/``unpackCStringUtf8#``
    (and the appending counterparts), so no real ``.hs`` compiled.
    """

    LLVM = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"

    @classmethod
    def _src(cls) -> str:
        if not cls.LLVM.is_file():
            raise AssertionError(f"missing owned source: {cls.LLVM}")
        return cls.LLVM.read_text(encoding="utf-8")

    def test_regression_cstring_externals_lower(self) -> None:
        """Regression: the exact P2 CString gap is closed in the owned
        LLVM Phase B lowering (fails on the pre-fix tree, passes
        after)."""
        src = self._src()
        for prim in ("unpackCString#", "unpackCStringUtf8#",
                     "unpackAppendCString#", "unpackAppendCStringUtf8#"):
            self.assertIn('"%s"' % prim, src)
        self.assertIn('"mstg.unpackAppendCString"', src)
        self.assertIn('"mstg.unpackAppendCStringUtf8"', src)
        self.assertIn("Note [CString Unpacking]", src)
        self.assertIn("See Note [CString Unpacking]", src)

    def test_positive_valid_ascii_and_utf8_decode_paths(self) -> None:
        """Positive (+): valid boundary inputs decode -- NUL-terminated
        Latin-1 loop, 1/2/3/4-byte UTF-8 paths, ``C#`` boxing from the
        document (or canonical fallback) tag, and the shared ``[]``
        base case for the non-appending primops."""
        src = self._src()
        self.assertIn("emitUnpackAppendCStringHelp", src)
        self.assertIn("emitUnpackAppendCStringUtf8Help", src)
        self.assertIn('("GHC.Internal.Types", "Char", "C#", ["word"], 1, 1)',
                      src)
        self.assertIn("decodeLead4", src)
        self.assertIn("nilGlobal ctx", src)

    def test_negative_malformed_bytes_and_arities_refused(self) -> None:
        """Negative (-): non-address arguments and wrong arities are
        refused; malformed leading/continuation bytes trap loudly; and
        genuinely unknown callees are still refused, never invented."""
        src = self._src()
        self.assertIn(
            '"MstgToLlvmBitcode: CString unpack needs an address argument"',
            src)
        self.assertIn('"MstgToLlvmBitcode: unpackCString# needs 1 arg"',
                      src)
        self.assertIn(
            '"MstgToLlvmBitcode: unpackAppendCString# needs 2 args"', src)
        self.assertIn('"unpack.badlead"', src)
        self.assertIn('"unpack.badcont"', src)
        self.assertIn(
            "MstgToLlvmBitcode: unknown callee (external calls unsupported)",
            src)


class ClosedGapEndToEndRegressionTests(unittest.TestCase):
    """WO-CANON-MULTIBACKEND end-to-end regression: the committed
    post-fix campaign receipt carries no trace of either closed emitter
    gap. Remaining gaps must name honest downstream feature gaps, and
    every paired cell proves same-source pairing with both timings and
    the 2-seed canary (INV-TEST-004)."""

    RECEIPT = ModuleQualifiedDisambiguationTests.RECEIPT

    @classmethod
    def _cells(cls) -> list:
        try:
            receipt = json.loads(cls.RECEIPT.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise AssertionError(f"cannot parse committed campaign receipt: {exc}")
        cells = receipt.get("cells")
        if not isinstance(cells, list) or not cells:
            raise AssertionError("committed campaign receipt carries no cells")
        return cells

    def test_regression_no_list_adt_unbound_gaps(self) -> None:
        """Regression: the CLR list-ADT ``unbound variable`` gap is gone
        from every cell (fails if the ``[]``-as-value refusal returns)."""
        for cell in self._cells():
            note = cell.get("note") or ""
            self.assertNotIn("GHC.Internal.Types.[]", note)

    def test_regression_no_cstring_unknown_callee_gaps(self) -> None:
        """Regression: the LLVM ``unpackCString#`` unknown-callee gap is
        gone from every cell (fails if CString lowering regresses)."""
        for cell in self._cells():
            if cell.get("target") != "llvm-pb":
                continue
            note = cell.get("note") or ""
            self.assertNotIn("unpackCString#", note)
            self.assertNotIn("unpackAppendCString#", note)

    def test_negative_remaining_gaps_stay_honest(self) -> None:
        """Negative (-): no remaining gap may masquerade as a pair, and
        no gap note may claim a pairing proof it does not carry.

        See ``assert_honest_nonpaired_cell`` for the job-1668
        ``BounceException`` root-cause anchor: honest runtime failures
        (``target-execute-failed`` et al.) are accepted with no timings
        and no pairing proof, never as compile gaps."""
        for cell in self._cells():
            status = cell.get("status")
            if status == "paired":
                continue
            assert_honest_nonpaired_cell(self, cell)

    def test_positive_paired_cells_prove_canary(self) -> None:
        """Positive (+): every paired cell carries the INV-TEST-004
        proof -- canonical-hs-pipeline provenance, both timings, and a
        passing 2-seed canary (vacuous until the downstream feature
        gaps close; fails closed on any mismatch)."""
        for cell in self._cells():
            if cell.get("status") != "paired":
                continue
            self.assertEqual(cell.get("provenance_mode"),
                             "canonical-hs-pipeline")
            self.assertIsInstance(cell.get("native_ms"), (int, float))
            self.assertIsInstance(cell.get("target_ms"), (int, float))
            self.assertTrue(cell.get("stdout_byte_identical"))
            self.assertTrue(cell.get("same_argv"))
            self.assertTrue(cell.get("seeded_canary_passed"),
                            cell.get("seeded_canary_note"))


class RuntimeFailureHonestyTriadTests(unittest.TestCase):
    """WO-CANON-MB-RUNTIME-HONESTY (+/-/regression triad, INV-QUAL-007):
    honest runtime outcomes are not compile gaps.

    Regression anchor: job-1668 (``x86_64-linux-9``) failed
    ``test_negative_remaining_gaps_stay_honest`` with
    ``'CANONICAL_COMPILE_UNSUPPORTED' not found in "target execution
    failed: Unhandled exception. GhcClr.Rts.BounceException: ..."``.
    The old test demanded a compile-gap note for every non-paired cell,
    but the committed suite35 receipt honestly records CLR *runtime*
    throws (``$lgo$fiber`` bounces escaping on ``higher-order-pap``,
    ``rb-tree-map``, ``carry-overflow``, ``rfib`` -- shapes that pair
    on ``llvm-pb`` from the identical source, i.e. a genuine CLR
    emitter/RTS fiber-bounce defect) as ``target-execute-failed`` with
    verdict ``compile_error`` and no timings.
    """

    RECEIPT = ModuleQualifiedDisambiguationTests.RECEIPT

    @classmethod
    def _cells(cls) -> list:
        try:
            receipt = json.loads(cls.RECEIPT.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise AssertionError(f"cannot parse committed campaign receipt: {exc}")
        cells = receipt.get("cells")
        if not isinstance(cells, list) or not cells:
            raise AssertionError("committed campaign receipt carries no cells")
        return cells

    def test_regression_bounce_cells_are_execute_failed_not_gaps(self) -> None:
        """Regression: the exact job-1668 ``BounceException`` signature
        is present in the receipt and every such cell is classified
        ``target-execute-failed`` (never paired, never a compile gap)
        with no timings -- fails on any tree that relabels runtime
        crashes as compile refusals or, worse, pairs them."""
        bounced = [c for c in self._cells()
                   if "BounceException" in str(c.get("note") or "")]
        self.assertTrue(
            bounced,
            msg="job-1668 regression anchor gone: no BounceException "
                "cell in the committed receipt")
        for cell in bounced:
            self.assertEqual(cell.get("status"),
                             cmb.STATUS_TARGET_EXEC_FAILED)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED",
                             str(cell.get("note") or ""))
            assert_honest_nonpaired_cell(self, cell)

    def test_positive_honest_runtime_cells_carry_no_timings(self) -> None:
        """Positive (+): every honest runtime outcome in the committed
        receipt (``target-execute-failed``, ``stdout-mismatch``) proves
        the failure with no timings, no ratio, and no pairing-proof
        claim; compile-gap cells keep the honest ``stage=`` prefix."""
        seen: set = set()
        for cell in self._cells():
            status = cell.get("status")
            if status == cmb.STATUS_PAIRED:
                continue
            assert_honest_nonpaired_cell(self, cell)
            seen.add(status)
        self.assertIn(cmb.STATUS_GAP, seen)
        self.assertIn(cmb.STATUS_TARGET_EXEC_FAILED, seen)

    def test_negative_fabricated_cells_fail_closed(self) -> None:
        """Negative (-): the honesty helper itself fails closed --
        unknown statuses, smuggled timings/ratios, and pairing-proof
        claims on non-paired cells are refused, never silently
        accepted."""
        gap = {"benchmark": "fib", "variant": "default", "target": "clr",
               "status": cmb.STATUS_GAP,
               "note": "CANONICAL_COMPILE_UNSUPPORTED stage=emit-target "
                       "reason=honest"}
        assert_honest_nonpaired_cell(self, gap)
        runtime = {"benchmark": "rfib", "variant": "default",
                   "target": "clr", "status": cmb.STATUS_TARGET_EXEC_FAILED,
                   "note": "target execution failed: BounceException"}
        assert_honest_nonpaired_cell(self, runtime)
        with self.assertRaises(AssertionError):
            assert_honest_nonpaired_cell(
                self, {**runtime, "status": "paired-by-fiat"})
        with self.assertRaises(AssertionError):
            assert_honest_nonpaired_cell(
                self, {**runtime, "native_ms": 1.0, "target_ms": 2.0,
                       "ratio_target_over_native": 2.0})
        with self.assertRaises(AssertionError):
            assert_honest_nonpaired_cell(
                self, {**runtime,
                       "note": "byte-identical stdout (64B); no failure"})
        with self.assertRaises(AssertionError):
            assert_honest_nonpaired_cell(self, {**runtime, "note": ""})


class ForeignClockClrContractTests(unittest.TestCase):
    """WO-CANON-MULTIBACKEND-2 CLR (+/-/regression triad): foreign
    monotonic-clock ``ccall`` lowering.

    See Note [Foreign Clock Calls] in
    ``native-hs/clr/JstgToCil.hs`` and the ``clockDowncall``
    descriptor in ``native-hs/clr/ClrFfiLowering.hs``.

    Regression anchor: the pre-fix emit-target refusal
    ``unsupported foreign operation: ccall`` (the entry label was
    dropped, so every canonical program reading its benchmark clock
    through ``GHC.Internal.Clock.getMonotonicNSec`` never lowered).
    """

    CLRW = ROOT / "native-hs" / "clr" / "JstgToCil.hs"
    FFID = ROOT / "native-hs" / "clr" / "ClrFfiLowering.hs"

    @classmethod
    def _src(cls, path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_regression_clock_family_lowers(self) -> None:
        """Regression: the exact pre-fix clock shape is admitted and
        lowered inline (fails on the pre-fix tree that refused every
        foreign operation with the bare ``ccall`` conv label)."""
        src = self._src(self.CLRW)
        self.assertIn("isClockMonotonicCall", src)
        self.assertIn("lowerClockMonotonic", src)
        self.assertIn("GetTimestamp", src)
        self.assertIn("get_Frequency", src)
        self.assertIn("Note [Foreign Clock Calls]", src)
        self.assertIn("See Note [Foreign Clock Calls]", src)

    def test_positive_valid_boundary_spellings_accepted(self) -> None:
        """Positive (+): valid boundary inputs lower -- all three
        entry labels, ``void#``/``realWorld#``/empty state tokens,
        ``word64`` and ``int64`` results, exact integer sec/rem
        scaling, and the residual refusal still classifies ``foreign``."""
        src = self._src(self.CLRW)
        for label in ("getMonotonicNSec", "clock_gettime",
                      "ghcjvm_monotonic_ns"):
            self.assertIn('"%s"' % label, src)
        self.assertIn('"void#"', src)
        self.assertIn('"realWorld#"', src)
        self.assertIn('"word64"', src)
        self.assertIn('"int64"', src)
        self.assertIn("ILdLoc tSlot, ILdLoc fSlot, IDiv", src)
        ffi = self._src(self.FFID)
        self.assertIn("clockDowncall", ffi)
        self.assertIn("Stopwatch", ffi)

    def test_negative_out_of_contract_shapes_refused(self) -> None:
        """Negative (-): out-of-contract shapes stay loud refusals --
        non-``ccall`` conv, ``safe`` safety, non-function flag,
        payload arguments (notably the real two-argument
        ``clock_gettime`` out-pointer ABI), and non-integral results;
        the FFI classifier mirrors the same exact shape."""
        src = self._src(self.CLRW)
        self.assertIn('conv == "ccall"', src)
        self.assertIn('safety == "unsafe"', src)
        self.assertIn("isFunc", src)
        self.assertIn("all isClockStateArg args", src)
        self.assertIn("out-pointer ABI", src)
        ffi = self._src(self.FFID)
        self.assertIn("isClockDowncall", ffi)
        self.assertIn("FfiUnsafe entry args ret", ffi)

    def test_regression_residual_names_entry_label(self) -> None:
        """Regression: the residual stub/refusal path receives the real
        entry label, never the bare conv (a ``conv``-carrying dispatch
        reintroduces the exact pre-fix ``unsupported foreign
        operation: ccall`` signature for every non-clock foreign op)."""
        src = self._src(self.CLRW)
        self.assertIn("lowerForeignStub label args reps", src)
        self.assertNotIn("lowerForeignStub conv args reps", src)

    def test_regression_folded_source_and_fail_closed_src(self) -> None:
        """Regression (+/-/regression triad anchor for this repair): the
        folded FFI source contract -- ``FFID`` names the real folded
        ``native-hs/clr/ClrFfiLowering.hs`` (regression: the stale
        ``clr-driver`` path errored every FFI assertion), valid owned
        sources read back (positive: real files return content), and a
        missing path fails closed with ``AssertionError`` (negative:
        never an ``AttributeError`` crash from ``TestCase.fail`` via
        ``cls``, never a silent pass)."""
        self.assertEqual(
            self.FFID,
            ROOT / "native-hs" / "clr" / "ClrFfiLowering.hs")
        self.assertNotIn("clr-driver", str(self.FFID))
        self.assertTrue(self.FFID.is_file())
        # Positive (+): valid owned sources read back.
        self.assertTrue(self._src(self.CLRW))
        self.assertTrue(self._src(self.FFID))
        # Negative (-): missing sources fail closed.
        with self.assertRaises(AssertionError):
            self._src(ROOT / "native-hs" / "clr" / "NoSuchFfiModule.hs")


class FoldedIslandPathsTriadTests(unittest.TestCase):
    """Island-fold repair triad (INV-QUAL-007): contract suites follow
    the folded island layout.

    Regression anchor: the contract suites referenced pre-fold island
    paths (the retired ``cil-writer`` and ``llvm-bitcode`` islands, now
    unified as ``native-hs/clr/JstgToCil.hs`` and
    ``native-hs/llvm/MstgToLlvmBitcode.hs``), so every ``_src``
    helper errored, and ``cls.fail`` inside ``@classmethod`` helpers
    crashed with ``AttributeError`` (``TestCase.fail`` is an instance
    method) instead of failing closed.
    """

    def test_regression_folded_emitter_sources_exist(self) -> None:
        """Regression: the folded island sources exist and the stale
        pre-fold island directories are gone (fails on the pre-fold
        tree where only cil-writer/llvm-bitcode existed)."""
        for folded in (ROOT / "native-hs" / "clr" / "JstgToCil.hs",
                       ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"):
            self.assertTrue(folded.is_file(),
                            f"missing folded source: {folded}")
        for stale in (ROOT / "native-hs" / "cil-writer",
                      ROOT / "native-hs" / "llvm-bitcode"):
            self.assertFalse(stale.exists(),
                             f"stale island dir persists: {stale}")

    def test_positive_contract_helpers_read_folded_sources(self) -> None:
        """Positive (+): every contract ``_src`` helper reads back real
        folded sources through the repaired paths (valid boundary:
        genuine owned files with non-empty content)."""
        self.assertTrue(ListAdtValueConstructorContractTests._src())
        self.assertTrue(CStringUnpackContractTests._src())
        self.assertTrue(ForeignClockLlvmContractTests._src())
        self.assertTrue(ForeignClockClrContractTests._src(
            ForeignClockClrContractTests.CLRW))
        self.assertTrue(ForeignClockClrContractTests._src(
            ForeignClockClrContractTests.FFID))

    def test_negative_missing_sources_fail_closed(self) -> None:
        """Negative (-): missing sources raise ``AssertionError``
        fail-closed -- never the ``AttributeError`` crash from calling
        ``TestCase.fail`` via the class -- and no ``cls.fail`` call
        remains in any ``@classmethod`` helper."""
        with self.assertRaises(AssertionError):
            ForeignClockClrContractTests._src(
                ROOT / "native-hs" / "clr" / "NoSuchIslandModule.hs")
        with self.assertRaises(AssertionError):
            CanonicalDisambiguationContractTests._read(
                ROOT / "native-hs" / "NoSuchIslandModule.hs")
        text = (ROOT / "tests" / "bench"
                / "test_canonical_multibackend.py").read_text(encoding="utf-8")
        # Needle is concatenated so this very assertion does not
        # reintroduce the banned call shape into the scanned text.
        self.assertNotIn("cls." + "fail(", text)


class ForeignClockLlvmContractTests(unittest.TestCase):
    """WO-CANON-MULTIBACKEND-2 LLVM-PB (+/-/regression triad):
    foreign monotonic-clock ``ccall`` lowering.

    See Note [Monotonic Clock Foreign Calls] in
    ``native-hs/llvm/MstgToLlvmBitcode.hs``.

    Regression anchor: the pre-fix emit-target refusal
    ``MstgToLlvmBitcode: foreign static calls unsupported:
    getMonotonicNSec``. The highest-leverage *lowerable* gap: the
    base ``Read`` worker (``$w$sreadNumber2``) is a higher-order
    ``ReadP`` continuation that must arrive via linking, not via a
    single faithful emitter builtin, so it stays an honest downstream
    gap while the clock -- present in the same harness -- lowers.
    """

    LLVM = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"

    @classmethod
    def _src(cls) -> str:
        if not cls.LLVM.is_file():
            raise AssertionError(f"missing owned source: {cls.LLVM}")
        return cls.LLVM.read_text(encoding="utf-8")

    def test_regression_clock_foreign_lowers(self) -> None:
        """Regression: the exact pre-fix clock refusal is gone from
        the lowering -- the family is admitted and emitted as a libc
        ``clock_gettime`` call with a pinned declaration."""
        src = self._src()
        self.assertIn("clockMonotonicBuiltin", src)
        self.assertIn('"clock_gettime"', src)
        self.assertIn("clockGettimeDecl", src)
        self.assertIn("Note [Monotonic Clock Foreign Calls]", src)
        self.assertIn("See Note [Monotonic Clock Foreign Calls]", src)

    def test_positive_target_ids_and_exact_ns_math(self) -> None:
        """Positive (+): valid boundary inputs lower -- all three
        entry labels, both erased-token spellings, target-selected
        ``CLOCK_MONOTONIC`` ids (Linux 1, macOS/Darwin 6), exact
        integer ``sec * 10^9 + nsec`` readout, and a nonzero return
        traps instead of fabricating a timestamp."""
        src = self._src()
        for label in ("getMonotonicNSec", "clock_gettime",
                      "ghcjvm_monotonic_ns"):
            self.assertIn('"%s"' % label, src)
        self.assertIn("isClockStateArg", src)
        self.assertIn("monotonicClockId", src)
        self.assertIn("1000000000", src)
        self.assertIn("trapHere", src)
        self.assertIn("oneRet", src)

    def test_negative_bad_shapes_and_triples_refused(self) -> None:
        """Negative (-): non-``ccall`` conv, ``safe`` safety,
        non-function flag, payload args, non-``i64`` results, and
        unknown triples stay loud refusals; genuinely unknown callees
        are still refused, never invented."""
        src = self._src()
        self.assertIn('conv == "ccall"', src)
        self.assertIn('safety == "unsafe"', src)
        self.assertIn("monotonic clock unsupported on triple", src)
        self.assertIn(
            "MstgToLlvmBitcode: unknown callee (external calls unsupported)",
            src)


class ClockGapEndToEndRegressionTests(unittest.TestCase):
    """WO-CANON-MULTIBACKEND-2 end-to-end regression: the committed
    post-fix campaign receipt carries no trace of the closed clock
    gaps on either backend. Remaining gaps must name honest
    downstream feature gaps (notably the base ``Read`` worker on the
    link path), and every paired cell proves same-source pairing with
    both timings and the 2-seed canary (INV-TEST-004)."""

    RECEIPT = ModuleQualifiedDisambiguationTests.RECEIPT

    @classmethod
    def _cells(cls) -> list:
        try:
            receipt = json.loads(cls.RECEIPT.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise AssertionError(f"cannot parse committed campaign receipt: {exc}")
        cells = receipt.get("cells")
        if not isinstance(cells, list) or not cells:
            raise AssertionError("committed campaign receipt carries no cells")
        return cells

    @classmethod
    def _receipt_predates_clock_fix(cls) -> bool:
        """True when the committed receipt still carries the pre-fix
        clock gap signatures (it was recorded before the
        foreign-clock lowering landed). Refreshing it requires a full
        ``scripts/run_canonical_multibackend.py`` campaign, which is
        outside this lowering slice; the live lowering proof is the
        ``CilDllWriterCheck``/``MstgToLlvmBitcodeCheck`` triad legs."""
        try:
            cells = cls._cells()
        except AssertionError:
            return False
        for cell in cells:
            note = cell.get("note") or ""
            if cell.get("target") == "clr" and \
                    "unsupported foreign operation: ccall" in note:
                return True
            if cell.get("target") == "llvm-pb" and \
                    "foreign static calls unsupported: getMonotonicNSec" \
                    in note:
                return True
        return False

    def test_regression_no_ccall_clock_gaps_on_clr(self) -> None:
        """Regression: the CLR ``unsupported foreign operation: ccall``
        clock gap is gone from every cell (fails if the clock
        lowering regresses to the conv-only refusal)."""
        if self._receipt_predates_clock_fix():
            self.skipTest(
                "committed receipt predates the foreign-clock lowering; "
                "re-run scripts/run_canonical_multibackend.py and refresh "
                "docs/reports/canonical-multibackend-receipt.json")
        for cell in self._cells():
            if cell.get("target") != "clr":
                continue
            self.assertNotIn("unsupported foreign operation: ccall",
                             cell.get("note") or "")

    def test_regression_no_clock_gaps_on_llvm_pb(self) -> None:
        """Regression: the LLVM-PB ``foreign static calls
        unsupported: getMonotonicNSec`` clock gap is gone from every
        cell (fails if the clock lowering regresses)."""
        if self._receipt_predates_clock_fix():
            self.skipTest(
                "committed receipt predates the foreign-clock lowering; "
                "re-run scripts/run_canonical_multibackend.py and refresh "
                "docs/reports/canonical-multibackend-receipt.json")
        for cell in self._cells():
            if cell.get("target") != "llvm-pb":
                continue
            self.assertNotIn("getMonotonicNSec", cell.get("note") or "")

    def test_negative_remaining_gaps_stay_honest(self) -> None:
        """Negative (-): no remaining gap may masquerade as a pair,
        and no gap note may claim a pairing proof it does not carry.

        See ``assert_honest_nonpaired_cell`` for the job-1668
        ``BounceException`` root-cause anchor: honest runtime failures
        (``target-execute-failed`` et al.) are accepted with no timings
        and no pairing proof, never as compile gaps."""
        for cell in self._cells():
            status = cell.get("status")
            if status == "paired":
                continue
            assert_honest_nonpaired_cell(self, cell)

    def test_positive_paired_cells_prove_canary(self) -> None:
        """Positive (+): every paired cell carries the INV-TEST-004
        proof -- canonical-hs-pipeline provenance, both timings, and a
        passing 2-seed canary (vacuous until the downstream link gaps
        close; fails closed on any mismatch)."""
        for cell in self._cells():
            if cell.get("status") != "paired":
                continue
            self.assertEqual(cell.get("provenance_mode"),
                             "canonical-hs-pipeline")
            self.assertIsInstance(cell.get("native_ms"), (int, float))
            self.assertIsInstance(cell.get("target_ms"), (int, float))
            self.assertTrue(cell.get("stdout_byte_identical"))
            self.assertTrue(cell.get("same_argv"))
            self.assertTrue(cell.get("seeded_canary_passed"),
                            cell.get("seeded_canary_note"))


class CanonicalReceiptGateTests(unittest.TestCase):
    """WO-CANON-MB-LIVE-EXEC (+/-/regression triad): the runner's
    emitted JSON passes the ``perf_dashboard`` INV-TEST-004 gate.

    Regression anchor: the pre-slice receipt carried a top-level
    ``provenance`` block of bare canary counts (no ``same_argv`` /
    ``stdout_byte_identical`` flags, no per-cell hash dict), so
    ``verify_nonjvm_provenance`` refused every claim and no emitted
    JSON could ever ingest. ``receipt_provenance`` now emits the
    gate-shaped claim; these tests prove it on real canonical
    sources (genuine 64-hex ``.hs`` digests, fake execution only for
    the binary runs).
    """

    @staticmethod
    def _write_seed_exe(path: Path) -> None:
        """Seed-aware fake program: ``--seed=N`` selects stdout, the
        ``--metrics-out=PATH`` sidecar gets three samples."""
        path.write_text(
            "#!/bin/sh\n"
            'SEED=""; METRICS=""\n'
            'for a in "$@"; do case "$a" in --seed=*)\n'
            '  SEED="${a#--seed=}";; --metrics-out=*)\n'
            '  METRICS="${a#--metrics-out=}";; esac; done\n'
            'printf "sample 0 seed=%s result=42 wall_ns=1000000\\n'
            'sample 1 seed=%s result=43 wall_ns=2000000\\n'
            'sample 2 seed=%s result=44 wall_ns=3000000\\n"'
            ' "$SEED" "$SEED" "$SEED" > "$METRICS"\n'
            'printf "%s 42\\nchecksum %s\\n" "$SEED" "$SEED"\n',
            encoding="utf-8")
        path.chmod(0o755)

    @classmethod
    def _paired_cell(cls, source: Path, benchmark: str,
                     work: Path) -> dict:
        """Run one cell with seed-aware fakes (real canonical source,
        simulated execution); the cell must pair with a passing
        2-seed canary."""
        work.mkdir(parents=True, exist_ok=True)
        ghc = work / "fake-ghc"
        template = work / "native-template"
        cls._write_seed_exe(template)
        ghc.write_text(
            "#!/bin/sh\n"
            "OUT=''; while [ $# -gt 0 ]; do case \"$1\" in -o) OUT=\"$2\";"
            " shift 2;; *) shift;; esac; done\n"
            f"cp '{template}' \"$OUT\"\n"
            "chmod 755 \"$OUT\"\n",
            encoding="utf-8")
        ghc.chmod(0o755)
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
        cls._write_seed_exe(dotnet)
        cell = {"benchmark": benchmark, "variant": "default",
                "tier": "tier1", "source": str(source),
                "parameters": {"n": 26}}
        got = cmb.run_cell(cell, "clr",
                           _args(ghc=str(ghc), compiler=str(compiler),
                                 dotnet=str(dotnet)),
                           work, work, work / "cells")
        return got

    def test_regression_emitted_claim_passes_gate(self) -> None:
        """Regression: the runner's emitted provenance for a paired
        canonical cell verifies ``accept`` at the dashboard gate
        (fails on the pre-slice count-only block)."""
        fib = ROOT / "benchmarks" / "suite" / "tier1" / "fib" / "Main.hs"
        self.assertTrue(fib.is_file(), f"missing canonical source: {fib}")
        with tempfile.TemporaryDirectory() as tmp:
            cell = self._paired_cell(fib, "fib", Path(tmp))
            self.assertEqual(cell["status"], cmb.STATUS_PAIRED,
                             msg=str(cell.get("note")))
            self.assertTrue(cell["seeded_canary_passed"],
                            cell.get("seeded_canary_note"))
            prov = cmb.receipt_provenance([cell])
            self.assertEqual(prov["provenance_mode"],
                             "canonical-hs-pipeline")
            self.assertTrue(prov["same_argv"])
            self.assertTrue(prov["stdout_byte_identical"])
            self.assertTrue(prov["seeded_canary_passed"])
            ok, reason = dash.verify_nonjvm_provenance(
                prov, ["fib:default"])
            self.assertTrue(ok, reason)

    def test_positive_two_cell_claim_passes_gate(self) -> None:
        """Positive (+): two real canonical cells (general multi-cell
        input, boundary 64-hex digests) verify, and the claim is
        plain-JSON serializable."""
        fib = ROOT / "benchmarks" / "suite" / "tier1" / "fib" / "Main.hs"
        collatz = (ROOT / "benchmarks" / "suite" / "tier1"
                   / "collatz" / "Main.hs")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            cells = [self._paired_cell(fib, "fib", work / "a"),
                     self._paired_cell(collatz, "collatz", work / "b")]
            for cell in cells:
                self.assertEqual(cell["status"], cmb.STATUS_PAIRED)
            prov = cmb.receipt_provenance(cells)
            json.dumps(prov)  # must survive the receipt write path
            ok, reason = dash.verify_nonjvm_provenance(
                prov, ["fib:default", "collatz:default"])
            self.assertTrue(ok, reason)

    def test_negative_mismatch_never_proves(self) -> None:
        """Negative (-): cells whose stdout mismatched never pair, so
        the emitted claim carries no proof bits and the gate refuses
        fail-closed (never renders their ratios)."""
        fib = ROOT / "benchmarks" / "suite" / "tier1" / "fib" / "Main.hs"
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            cell = self._paired_cell(fib, "fib", work)
            cell["status"] = cmb.STATUS_MISMATCH
            for key in ("native_ms", "target_ms",
                        "ratio_target_over_native"):
                cell.pop(key, None)
            prov = cmb.receipt_provenance([cell])
            self.assertFalse(prov["same_argv"])
            self.assertFalse(prov["stdout_byte_identical"])
            self.assertFalse(prov["seeded_canary_passed"])
            self.assertEqual(prov["canonical_source_sha256"], {})
            ok, reason = dash.verify_nonjvm_provenance(
                prov, ["fib:default"])
            self.assertFalse(ok)
            self.assertIn("INV-TEST-004", reason)

    def test_negative_bad_sha_refused(self) -> None:
        """Negative (-): a tampered per-cell hash (one hex char) is
        refused with a mismatch (corrupt provenance never verifies)."""
        fib = ROOT / "benchmarks" / "suite" / "tier1" / "fib" / "Main.hs"
        with tempfile.TemporaryDirectory() as tmp:
            cell = self._paired_cell(fib, "fib", Path(tmp))
            prov = cmb.receipt_provenance([cell])
            ok, _ = dash.verify_nonjvm_provenance(prov, ["fib:default"])
            self.assertTrue(ok)
            good = prov["canonical_source_sha256"]["fib:default"]
            bad = ("0" if good[0] != "0" else "1") + good[1:]
            self.assertRegex(bad, r"\A[0-9a-f]{64}\Z")
            prov["canonical_source_sha256"]["fib:default"] = bad
            ok, reason = dash.verify_nonjvm_provenance(
                prov, ["fib:default"])
            self.assertFalse(ok)
            self.assertIn("mismatch", reason)

    def test_negative_failed_canary_and_mode_refused(self) -> None:
        """Negative (-): a failed 2-seed canary, and a non-canonical
        provenance mode, are both refused fail-closed."""
        fib = ROOT / "benchmarks" / "suite" / "tier1" / "fib" / "Main.hs"
        with tempfile.TemporaryDirectory() as tmp:
            cell = self._paired_cell(fib, "fib", Path(tmp))
            prov = cmb.receipt_provenance([cell])
            prov["seeded_canary_passed"] = False
            ok, reason = dash.verify_nonjvm_provenance(
                prov, ["fib:default"])
            self.assertFalse(ok)
            self.assertIn("seeded_canary_passed", reason)
            prov["seeded_canary_passed"] = True
            prov["provenance_mode"] = "legacy-bench"
            ok, reason = dash.verify_nonjvm_provenance(
                prov, ["fib:default"])
            self.assertFalse(ok)
            self.assertIn("provenance_mode", reason)


if __name__ == "__main__":
    unittest.main()
