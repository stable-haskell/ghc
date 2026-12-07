# SPDX-License-Identifier: Apache-2.0
"""Phase-3 canonical multibackend wave ingest triad (INV-QUAL-007).

Covers ``scripts/run_canonical_multibackend.py`` (Phase-3 verdicts,
tier1..3 coverage) and ``scripts/ingest_wave_results.py`` (fail-closed
wave-verdict ingest) end to end:

regression: the exact prebaked-output cheat the 2-seed canary exists to
catch (seed-ignoring binaries on either side) never verifies; receipts
carrying synthetic-corpus fingerprints, unknown statuses, or smuggled
timings/ratios are refused; the runner exec path routes only real
compiled artifacts (no live/mini/kernel fallback).

positive (+): a REAL committed canonical ``.hs``
(``benchmarks/suite/tier1/fib/Main.hs``) compiles through the fake
toolchain, runs on two distinct seeds with byte-identical native/target
stdout, records both timings with ratio ``1.0``, and ingests to an
``ok`` wave verdict whose SHA matches the committed suite bytes; an
all-honest-gap receipt ingests to ``unsupported`` verdicts.

negative (-): tampered SHA-256, missing/failing canary, a
stdout-mismatch cell masquerading as paired, protected output names,
and empty/mis-schemed receipts are refused deterministically (exit 2,
no verdict file).
"""
from __future__ import annotations

import argparse
import copy
import json
import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ingest_wave_results as ingest
import run_canonical_multibackend as cmb


SEED_SCRIPT = """#!/bin/sh
SEED=''; OUT=''
for a in "$@"; do case "$a" in --seed=*) SEED="${a#--seed=}";; --metrics-out=*) OUT="${a#--metrics-out=}";; esac; done
printf 'sample 0 seed=1 result=42 wall_ns=1000000\\nsample 1 seed=2 result=43 wall_ns=2000000\\n' > "$OUT"
printf "result seed=%s\\n" "$SEED"
"""


def _write_exe(path: Path, body: str = SEED_SCRIPT) -> None:
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)


# WASI-faithful fake ``wasmtime`` runner for the wasmgc paired-CLI leg.
# The real WASI driver (``native-hs/wasmgc/WasmGcWasiDriver.hs``) accepts
# ``--metrics-out`` and skips it: target metrics travel as ``sample ...
# wall_ns=N`` lines on stderr, parsed by ``parse_metrics_text``. A fake
# that only writes the metrics-out file (like ``SEED_SCRIPT``) emulates
# nothing the real module does, so the leg must fail it closed.
WASI_SEED_SCRIPT = """#!/bin/sh
SEED=''
for a in "$@"; do case "$a" in --seed=*) SEED="${a#--seed=}";; esac; done
printf 'sample 0 seed=1 result=42 wall_ns=1000000\\nsample 1 seed=2 result=43 wall_ns=2000000\\n' >&2
printf "result seed=%s\\n" "$SEED"
"""

# Adversarial WASI stderr: unparseable sample lines (no ``wall_ns``).
CORRUPT_WASI_SCRIPT = """#!/bin/sh
SEED=''; for a in "$@"; do case "$a" in --seed=*) SEED="${a#--seed=}";; esac; done
printf 'sample BROKEN no-timing-here\\n' >&2
printf "result seed=%s\\n" "$SEED"
"""


def _fake_ghc(path: Path, template: Path) -> None:
    path.write_text(
        "#!/bin/sh\n"
        "OUT=''; while [ $# -gt 0 ]; do case \"$1\" in -o) OUT=\"$2\";"
        " shift 2;; *) shift;; esac; done\n"
        f"cp '{template}' \"$OUT\"\n"
        "chmod 755 \"$OUT\"\n",
        encoding="utf-8")
    path.chmod(0o755)


def _fake_ok_compiler(path: Path) -> None:
    path.write_text(
        "#!/bin/sh\n"
        "ART=''; while [ $# -gt 0 ]; do case \"$1\" in --out)"
        " ART=\"$2\"; shift 2;; *) shift;; esac; done\n"
        "printf 'fake-artifact' > \"$ART\"\n"
        "echo 'CANONICAL_COMPILE_OK target=fake modules=2'\n",
        encoding="utf-8")
    path.chmod(0o755)


def _fake_gap_compiler(path: Path) -> None:
    path.write_text(
        "#!/bin/sh\n"
        "echo 'CANONICAL_COMPILE_UNSUPPORTED stage=emit-target"
        " reason=unsupported foreign operation'\n"
        "exit 3\n",
        encoding="utf-8")
    path.chmod(0o755)


def _fake_clang(path: Path, template: Path) -> None:
    path.write_text(
        "#!/bin/sh\n"
        "OUT=''; while [ $# -gt 0 ]; do case \"$1\" in -o) OUT=\"$2\";"
        " shift 2;; *) shift;; esac; done\n"
        f"cp '{template}' \"$OUT\"\n"
        "chmod 755 \"$OUT\"\n",
        encoding="utf-8")
    path.chmod(0o755)


def _args(work: Path, compiler: Path, target: str, seed: int = 7,
          clang: str | None = None,
          runner_body: str | None = None) -> argparse.Namespace:
    runner = work / f"fake-{target}-runner"
    if runner_body is None and target == "wasmgc":
        runner_body = WASI_SEED_SCRIPT
    _write_exe(runner, runner_body or SEED_SCRIPT)
    return argparse.Namespace(
        ghc=str(work / "fake-ghc"), dotnet=str(runner),
        wasmtime=str(runner), clang=clang or "clang",
        compiler=str(compiler), libdir="fake-libdir", timeout=60,
        iterations=3, warmup=1, seed=seed)


def _run_real_fib(work: Path, target: str,
                  seed: int = 7,
                  runner_body: str | None = None) -> dict:
    """Run one cell on the REAL committed fib source via fakes."""
    source = ROOT / "benchmarks" / "suite" / "tier1" / "fib" / "Main.hs"
    assert source.is_file(), f"missing canonical source: {source}"
    template = work / "exe-template"
    _write_exe(template)
    _fake_ghc(work / "fake-ghc", template)
    compiler = work / "fake-compiler"
    _fake_ok_compiler(compiler)
    clang = None
    if target == "llvm-pb":
        clang_bin = work / "fake-clang"
        _fake_clang(clang_bin, template)
        clang = str(clang_bin)
    cell = {"benchmark": "fib", "variant": "default", "tier": "tier1",
            "source": str(source), "parameters": {"n": 26}}
    return cmb.run_cell(cell, target, _args(work, compiler, target,
                                            seed=seed, clang=clang,
                                            runner_body=runner_body),
                        work, work, work / "cells")


def _receipt(cells: list[dict]) -> dict:
    paired = sum(1 for c in cells if c.get("status") == cmb.STATUS_PAIRED)
    gaps = sum(1 for c in cells if c.get("status") == cmb.STATUS_GAP)
    return {
        "schema": "ghcjvm-canonical-multibackend-receipt-v1",
        "counts": {"cells": len(cells), "paired": paired,
                   "unsupported_canonical_gap": gaps},
        "provenance": cmb.receipt_provenance(cells),
        "cells": cells,
    }


def _ingest_main(tmp: Path, receipt: dict, name: str = "wave.json",
                 suite: Path | None = None,
                 manifest: Path | None = None) -> int:
    receipt_path = tmp / "receipt.json"
    receipt_path.write_text(json.dumps(receipt), encoding="utf-8")
    return ingest.main([
        "--receipt", str(receipt_path),
        "--out", str(tmp / name),
        "--suite", str(suite or (ROOT / "benchmarks" / "suite")),
        "--manifest", str(manifest or (ROOT / "benchmarks" / "suite"
                                       / "manifest.json")),
    ])


class RegressionNoSyntheticFallbackTests(unittest.TestCase):
    """regression leg: no synthetic-kernel path can reach a verdict."""

    def test_prebaked_constant_stdout_never_verifies(self) -> None:
        """Regression anchor: seed-ignoring binaries on either side fail
        the canary -- the prebaked-stdout cheat never produces ``ok``."""
        seed1, seed2 = 7, cmb.canary_seed(7)
        self.assertNotEqual(seed1, seed2)
        canned = {seed1: b"checksum 99\n", seed2: b"checksum 99\n"}
        passed, reason = cmb.verify_seeded_canary(dict(canned),
                                                  dict(canned))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)
        honest = {seed1: b"seed=7\n", seed2: b"seed=9\n"}
        passed, _ = cmb.verify_seeded_canary(dict(honest), dict(canned))
        self.assertFalse(passed)

    def test_tainted_receipt_refused_at_wave_boundary(self) -> None:
        """A receipt smuggling hand-emitted kernel fingerprints is
        refused fail-closed even if its cells claim to pair."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "clr")
            self.assertEqual(cell["status"], cmb.STATUS_PAIRED)
            cell["note"] = ("hand-emitted by ClrLiveKernelsTier3 "
                            "(synthetic corpus fallback)")
            cell["emitter"] = "ClrLiveKernelsTier3"
            rc = _ingest_main(tmp_path, _receipt([cell]))
            self.assertEqual(rc, 2)
            self.assertFalse((tmp_path / "wave.json").exists())

    def test_unknown_status_never_ok(self) -> None:
        """Unknown statuses fail closed at both layers: the runner maps
        them to ``compile_error`` (never ``ok``) and ingest refuses."""
        self.assertEqual(cmb.cell_verdict("paired-synthetic"), "compile_error")
        self.assertEqual(cmb.cell_verdict(None), "compile_error")
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "clr")
            cell["status"] = "paired-synthetic"
            cell.pop("verdict", None)
            doc, reason = ingest.ingest_receipt(
                _receipt([cell]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("unknown status", reason)

    def test_exec_path_routes_only_real_artifacts(self) -> None:
        """The runner exec path carries the compiled artifact to the
        real tool -- no live/mini/kernel/synthetic fallback token."""
        source = SCRIPTS / "run_canonical_multibackend.py"
        body = source.read_text(encoding="utf-8")
        exec_region = body[body.index("def target_exec_command"):]
        exec_region = exec_region[:exec_region.index("def first_line")]
        # Whole-word match: plain substrings false-positive on ordinary
        # prose (``mini`` in ``deterministic``), while real shim tokens
        # (``live-invoke``, ``mini-kernel``) tokenize as hyphenated
        # words and still trip the guard.
        words = set(re.findall(r"[a-z0-9]+(?:[-_][a-z0-9]+)*",
                               exec_region.lower()))
        live_like = sorted(w for w in words
                           if w.startswith("live-") or w.startswith("live_"))
        self.assertEqual(live_like, [],
                         msg=f"live-fallback tokens in exec path: {live_like}")
        for token in ("mini", "kernel", "synthetic",
                      "fallback", "standin", "stub-stdout", "canned"):
            self.assertNotIn(token, words,
                             msg=f"fallback token in exec path: {token}")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            dll = work / "target.dll"
            dll.write_bytes(b"fake-dll")
            cmd = cmb.target_exec_command(
                "clr", dll, _args(work, work / "c", "clr"), ["--seed=7"],
                work)
            self.assertIn(str(dll), cmd)
            joined = " ".join(cmd).lower()
            for token in ("live-", "mini", "kernel", "synthetic"):
                self.assertNotIn(token, joined)

    def test_stale_file_only_wasi_metrics_fails_closed(self) -> None:
        """Regression anchor for the wasmgc ``run`` metric failure: a
        wasmtime runner that only writes the ``--metrics-out`` file
        (silent stderr) never pairs. The real WASI driver accepts
        ``--metrics-out`` and skips it -- target metrics travel as
        ``sample ... wall_ns=`` lines on stderr -- so a file-only
        runner proves no target execution: the cell closes
        ``target-execute-failed`` with no ratio rather than pairing
        timings across incomparable programs (INV-TEST-003/004)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "wasmgc",
                                 runner_body=SEED_SCRIPT)
            self.assertEqual(cell["status"],
                             cmb.STATUS_TARGET_EXEC_FAILED)
            self.assertIn("empty metrics sample", cell.get("note", ""))
            self.assertNotIn("ratio_target_over_native", cell)
            self.assertNotIn("target_ms", cell)
            self.assertEqual(cell["verdict"], "compile_error")

    def test_verdict_mapping_is_total(self) -> None:
        """Every known runner status normalizes to exactly one of the
        Phase-3 verdicts; only ``paired`` is ``ok``."""
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_PAIRED), "ok")
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_GAP), "unsupported")
        for status in (cmb.STATUS_NATIVE_FAILED, cmb.STATUS_MISMATCH,
                       cmb.STATUS_TARGET_EXEC_FAILED, cmb.STATUS_TIMEOUT):
            self.assertEqual(cmb.cell_verdict(status), "compile_error")
        self.assertEqual(
            {cmb.VERDICT_OK, cmb.VERDICT_UNSUPPORTED,
             cmb.VERDICT_COMPILE_ERROR},
            {"ok", "unsupported", "compile_error"})


class PositiveLiveCanonicalTests(unittest.TestCase):
    """positive (+) leg: real canonical .hs end to end + ingest accept."""

    def test_live_canonical_fib_ingests_ok(self) -> None:
        """The REAL committed fib ``Main.hs`` pairs through run+canary
        and ingests to ``ok`` with the committed SHA and ratio 1.0."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "clr")
            self.assertEqual(cell["status"], cmb.STATUS_PAIRED,
                             msg=str(cell.get("note")))
            self.assertEqual(cell["verdict"], "ok")
            self.assertTrue(cell["seeded_canary_passed"],
                            msg=str(cell.get("seeded_canary_note")))
            committed = __import__("perf_dashboard").canonical_source_hashes()
            self.assertEqual(cell["canonical_source_sha256"],
                             committed["fib:default"])
            self.assertAlmostEqual(cell["ratio_target_over_native"], 1.0)
            rc = _ingest_main(tmp_path, _receipt([cell]))
            self.assertEqual(rc, 0)
            verdict = json.loads(
                (tmp_path / "wave.json").read_text(encoding="utf-8"))
            self.assertEqual(verdict["schema"],
                             ingest.VERDICT_SCHEMA)
            vcells = verdict["cells"]
            self.assertEqual(len(vcells), 1)
            self.assertEqual(vcells[0]["verdict"], "ok")
            self.assertAlmostEqual(
                vcells[0]["ratio_target_over_native"], 1.0)
            self.assertEqual(vcells[0]["canonical_source_sha256"],
                             committed["fib:default"])
            self.assertEqual(
                verdict["counts"]["verdict_counts"]["ok"], 1)

    def test_live_canonical_fib_llvm_link_path(self) -> None:
        """The clang link leg (``.bc`` -> exe) pairs on the real fib
        source with an identical canary proof."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "llvm-pb")
            self.assertEqual(cell["status"], cmb.STATUS_PAIRED,
                             msg=str(cell.get("note")))
            self.assertEqual(cell["verdict"], "ok")
            self.assertTrue(cell["seeded_canary_passed"])
            rc = _ingest_main(tmp_path, _receipt([cell]))
            self.assertEqual(rc, 0)
            verdict = json.loads(
                (tmp_path / "wave.json").read_text(encoding="utf-8"))
            self.assertEqual(verdict["cells"][0]["verdict"], "ok")

    def test_live_canonical_fib_wasmgc_run_path(self) -> None:
        """The wasmtime ``run`` leg pairs on the real fib source: the
        WASI module emits ``sample ... wall_ns=`` lines on stderr (the
        ``--metrics-out`` argv is accepted and skipped), both seeds run
        with the exact same argv, and the 2-seed canary proves the
        output is computed, not prebaked."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "wasmgc")
            self.assertEqual(cell["status"], cmb.STATUS_PAIRED,
                             msg=str(cell.get("note")))
            self.assertEqual(cell["verdict"], "ok")
            self.assertTrue(cell["same_argv"])
            self.assertTrue(cell["stdout_byte_identical"])
            self.assertTrue(cell["seeded_canary_passed"],
                            msg=str(cell.get("seeded_canary_note")))
            committed = __import__("perf_dashboard").canonical_source_hashes()
            self.assertEqual(cell["canonical_source_sha256"],
                             committed["fib:default"])
            self.assertAlmostEqual(cell["ratio_target_over_native"], 1.0)
            rc = _ingest_main(tmp_path, _receipt([cell]))
            self.assertEqual(rc, 0)
            verdict = json.loads(
                (tmp_path / "wave.json").read_text(encoding="utf-8"))
            self.assertEqual(verdict["cells"][0]["verdict"], "ok")
            self.assertAlmostEqual(
                verdict["cells"][0]["ratio_target_over_native"], 1.0)

    def test_all_gap_receipt_ingests_unsupported(self) -> None:
        """A receipt of honest gaps is a verified outcome: it ingests
        (exit 0) with ``unsupported`` verdicts and no ratios."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            source = (ROOT / "benchmarks" / "suite" / "tier1" / "fib"
                      / "Main.hs")
            template = tmp_path / "exe-template"
            _write_exe(template)
            _fake_ghc(tmp_path / "fake-ghc", template)
            compiler = tmp_path / "fake-compiler"
            _fake_gap_compiler(compiler)
            cell_in = {"benchmark": "fib", "variant": "default",
                       "tier": "tier1", "source": str(source),
                       "parameters": {"n": 26}}
            cell = cmb.run_cell(
                cell_in, "clr", _args(tmp_path, compiler, "clr"),
                tmp_path, tmp_path, tmp_path / "cells")
            self.assertEqual(cell["status"], cmb.STATUS_GAP)
            self.assertEqual(cell["verdict"], "unsupported")
            self.assertIsNone(cell["target_source_sha256"])
            self.assertNotIn("native_ms", cell)
            self.assertNotIn("ratio_target_over_native", cell)
            rc = _ingest_main(tmp_path, _receipt([cell]))
            self.assertEqual(rc, 0)
            verdict = json.loads(
                (tmp_path / "wave.json").read_text(encoding="utf-8"))
            self.assertEqual(verdict["cells"][0]["verdict"], "unsupported")
            self.assertNotIn("ratio_target_over_native", verdict["cells"][0])

    def test_tier3_cells_are_covered_by_default(self) -> None:
        """Phase-3 coverage: the default tiers are tier1..3 and tier3
        cells (incl. the FFI family) load from the committed suite."""
        self.assertEqual(tuple(cmb.DEFAULT_TIERS),
                         ("tier1", "tier2", "tier3"))
        cells = cmb.load_cells(ROOT / "benchmarks" / "suite",
                               list(cmb.DEFAULT_TIERS))
        by_tier: dict[str, list[str]] = {}
        for cell in cells:
            by_tier.setdefault(cell["tier"], []).append(
                f"{cell['benchmark']}:{cell['variant']}")
        for tier in ("tier1", "tier2", "tier3"):
            self.assertIn(tier, by_tier, msg=f"no cells for {tier}")
        self.assertTrue(
            any(b.startswith("ffi-downcall-upcall") for b in by_tier["tier3"]),
            msg="tier3 FFI family must be covered (honest gap or paired)")


class NegativeRefusalTests(unittest.TestCase):
    """negative (-) leg: corrupt claims refused deterministically."""

    def test_tampered_sha_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "clr")
            bad = copy.deepcopy(cell)
            digest = bad["canonical_source_sha256"]
            flipped = digest[:-1] + ("0" if digest[-1] != "0" else "1")
            bad["canonical_source_sha256"] = flipped
            bad["native_source_sha256"] = flipped
            bad["target_source_sha256"] = flipped
            doc, reason = ingest.ingest_receipt(
                _receipt([bad]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("INV-TEST-004", reason)
            self.assertEqual(_ingest_main(tmp_path, _receipt([bad])), 2)
            self.assertFalse((tmp_path / "wave.json").exists())

    def test_missing_or_failed_canary_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "clr")
            failed = copy.deepcopy(cell)
            failed["seeded_canary_passed"] = False
            doc, reason = ingest.ingest_receipt(
                _receipt([failed]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("canary", reason)
            missing = copy.deepcopy(cell)
            del missing["seeded_canary_passed"]
            doc, _ = ingest.ingest_receipt(
                _receipt([missing]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertEqual(_ingest_main(tmp_path, _receipt([failed])), 2)
            self.assertFalse((tmp_path / "wave.json").exists())

    def test_stdout_mismatch_masquerade_refused(self) -> None:
        """A paired claim without byte-identical stdout proof -- or a
        mismatch status smuggling a ratio -- is refused."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "clr")
            lying = copy.deepcopy(cell)
            lying["stdout_byte_identical"] = False
            doc, reason = ingest.ingest_receipt(
                _receipt([lying]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("byte-identical", reason)
            smuggled = copy.deepcopy(cell)
            smuggled["status"] = cmb.STATUS_MISMATCH
            smuggled.pop("verdict", None)
            doc, reason = ingest.ingest_receipt(
                _receipt([smuggled]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("ratio", reason)

    def test_wasmgc_corrupt_stderr_samples_refused(self) -> None:
        """A WASI leg whose stderr carries no parseable ``wall_ns``
        samples never pairs, and a ratio smuggled onto that cell is
        refused at the wave boundary."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "wasmgc",
                                 runner_body=CORRUPT_WASI_SCRIPT)
            self.assertEqual(cell["status"],
                             cmb.STATUS_TARGET_EXEC_FAILED)
            self.assertNotIn("ratio_target_over_native", cell)
            self.assertEqual(cell["verdict"], "compile_error")
            smuggled = copy.deepcopy(cell)
            smuggled["ratio_target_over_native"] = 1.0
            smuggled.pop("verdict", None)
            doc, reason = ingest.ingest_receipt(
                _receipt([smuggled]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("ratio", reason)

    def test_protected_outputs_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cell = _run_real_fib(tmp_path, "clr")
            for name in ("perf-history.json", "wasmgc-bench-summary.json",
                         "PERF-DASHBOARD.md"):
                rc = _ingest_main(tmp_path, _receipt([cell]), name=name)
                self.assertEqual(rc, 2, msg=name)
                self.assertFalse((tmp_path / name).exists())

    def test_empty_and_misschemed_receipts_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            self.assertEqual(
                _ingest_main(tmp_path, {"schema": ingest.RECEIPT_SCHEMA,
                                        "counts": {"cells": 0},
                                        "cells": []}), 2)
            self.assertEqual(
                _ingest_main(tmp_path, {"schema": "other-schema",
                                        "cells": [{"a": 1}]}), 2)
            self.assertFalse((tmp_path / "wave.json").exists())


if __name__ == "__main__":
    unittest.main()
