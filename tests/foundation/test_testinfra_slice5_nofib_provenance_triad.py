# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: Lane 108 nofib provenance.

Lane 108 audits ``scripts/run_nofib.py`` and
``scripts/ingest_wave_results.py`` for remaining ``accept-legacy`` /
unprovenanced-ingest fallbacks and hand-rolled ``.lhs`` unlitting, per
INV-TEST-004 (genuine same-source ``.hs`` provenance + 2-seed canary, fail
closed on unprovenanced receipts), while preserving every Lane 105
AOT/inner-timing field (``aot``, ``inner_ratio_jvm_native``,
``jvm_startup_ms``) untouched.

Audit outcome (locked by the legs below):

- ``ingest_wave_results.ingest_receipt`` is already fully fail-closed:
  no ``accept-legacy`` flag, no legacy/unprovenanced path. Tampered or
  divergent ``canonical_source_sha256``, missing/failing 2-seed canary,
  stdout-mismatch cells masquerading as paired, timings on non-paired
  cells, unknown statuses, synthetic-corpus fingerprints, and zero-cell
  receipts are all refused (``(None, reason)``, exit 2, no output file).
- ``run_nofib`` native ``.lhs`` compiles already prefer the real
  ``unlit`` via ``-pgmL`` (:mod:`test_nofib_unlit_companion_triad`); the
  remaining hand-rolled-only path was the JVM-side twin writer
  (``write_unlit_twins``), which unconditionally used ``unlit_lhs`` even
  when a real ``unlit`` sat on ``PATH``. It now prefers the real binary
  (validated: exit 0, UTF-8, line-count-preserving) and falls back to
  ``unlit_lhs`` only when no usable ``unlit`` exists, recording
  ``plan["lhs_unlit_method"]`` provenance per twin.
- The legacy ``inner_ratio`` spelling accepted by ``summarize_inner``
  (and the alongside ``record["inner_ratio"]``) is an intentional Lane
  105 backward-compatibility contract pinned by
  ``test_perf_aot_separation_triad.py`` — explicitly NOT in removal
  scope; Deliverable 2 preserves it untouched.

Regression legs: ``write_unlit_twins`` exposes the ``unlit_bin`` /
``methods`` surface (absent before the fix) and ignores an available
real ``unlit`` no longer; ``ingest_receipt`` refuses every
unprovenanced/legacy mutation; Lane 105 fields keep their exact
names/shapes.

Positive (``+``) legs: a canonical paired receipt ingests ``ok`` with
ratio + provenance; an honest gap-only receipt ingests (all
``unsupported``); a real ``unlit`` on ``PATH`` produces the twin
(``real-unlit``); with no ``unlit``, the hand-rolled fallback twin is
still line-count-preserving (``hand-rolled``).

Negative (``-``) legs: every unprovenanced/legacy receipt mutation is
refused fail-closed (no output file); a broken ``unlit`` (nonzero exit,
line-count drift, timeout, non-executable) falls back to the correct
hand-rolled twin without raising; protected output names and missing
receipts exit 2.
"""

from __future__ import annotations

import hashlib
import inspect
import json
import os
import stat
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_nofib as nofib  # noqa: E402
import ingest_wave_results as ingest  # noqa: E402

RECEIPT_SCHEMA = "ghcjvm-canonical-multibackend-receipt-v1"

LHS_PROBE = """\
Literate probe with docs.

> module Main where
>
> main :: IO ()
> main = putStrLn "unlit-ok"

Trailing body text.
"""


def _exe(path: Path, body: str) -> Path:
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


def _mk_suite(root: Path) -> tuple[Path, Path, str]:
    """Minimal canonical suite: manifest + ``tak/Main.hs`` + its SHA-256."""
    fam = root / "tak"
    fam.mkdir(parents=True, exist_ok=True)
    src = fam / "Main.hs"
    src.write_bytes(b"module Main where\nmain = print (tak 27 16 8)\n")
    (fam / "bench.json").write_text(json.dumps({"source": "Main.hs"}))
    manifest = root / "manifest.json"
    manifest.write_text(json.dumps({"families": [{"id": "tak", "path": "tak"}]}))
    return src, manifest, hashlib.sha256(src.read_bytes()).hexdigest()


def _paired_cell(src: Path, digest: str) -> dict:
    return {
        "status": "paired",
        "benchmark": "tak",
        "variant": "default",
        "target": "jvm",
        "source": str(src),
        "native_source_sha256": digest,
        "target_source_sha256": digest,
        "same_argv": True,
        "stdout_byte_identical": True,
        "seeded_canary_passed": True,
        "seeded_canary_seeds": [7, 8],
        "native_ms": 10.0,
        "target_ms": 20.0,
        "ratio_target_over_native": 2.0,
    }


def _receipt(cell: dict) -> dict:
    return {"schema": RECEIPT_SCHEMA, "cells": [cell], "counts": {"cells": 1}}


def _gap_cell(src: Path, digest: str) -> dict:
    return {
        "status": "unsupported-canonical-gap",
        "benchmark": "tak",
        "variant": "default",
        "target": "jvm",
        "source": str(src),
        "native_source_sha256": digest,
        "same_argv": True,
        "stdout_byte_identical": False,
        "seeded_canary_passed": False,
        "seeded_canary_seeds": [],
        "note": "CANONICAL_COMPILE_UNSUPPORTED stage=backend: no JVM mapping",
    }


class Slice5RegressionTriad(unittest.TestCase):
    """Regression: Lane 108 cleanup locked, Lane 105 fields untouched."""

    def test_regression_twin_writer_prefers_real_unlit(self) -> None:
        """``write_unlit_twins`` exposes ``unlit_bin``/``methods`` (new)."""
        sig = inspect.signature(nofib.write_unlit_twins)
        self.assertIn("unlit_bin", sig.parameters)
        self.assertIn("methods", sig.parameters)
        # Return shape is unchanged: ``{original Path: twin Path}``.
        with tempfile.TemporaryDirectory() as tmp:
            lhs = Path(tmp) / "Main.lhs"
            lhs.write_text(LHS_PROBE, encoding="utf-8")
            twins = nofib.write_unlit_twins([lhs], unlit_bin="")
            self.assertEqual(set(twins), {lhs})
            self.assertTrue(all(isinstance(v, Path) for v in twins.values()))

    def test_regression_broken_unlit_never_blocks_staging(self) -> None:
        """Before: hand-rolled-only. Now: broken ``unlit`` still stages."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            lhs = tmpdir / "Main.lhs"
            lhs.write_text(LHS_PROBE, encoding="utf-8")
            bad = _exe(tmpdir / "unlit", "#!/bin/sh\nexit 3\n")
            methods: dict = {}
            twins = nofib.write_unlit_twins([lhs], unlit_bin=str(bad),
                                            methods=methods)
            self.assertEqual(twins[lhs].read_text(encoding="utf-8"),
                             nofib.unlit_lhs(LHS_PROBE))
            self.assertEqual(methods, {"Main.lhs": "hand-rolled"})

    def test_regression_lane105_fields_preserved(self) -> None:
        """Lane 105 AOT/inner-timing contract is byte-identical in shape."""
        # Canonical spelling ingests.
        summary = nofib.summarize_inner([
            {"ok": True, "inner_ratio_jvm_native": 2.0},
            {"ok": True, "inner_ratio_jvm_native": 8.0},
        ])
        self.assertEqual(summary["benchmarks"], 2)
        # Legacy spelling is INTENTIONALLY preserved (Deliverable 2):
        # older payloads predate the canonical key (Lane 105 triad pins it).
        legacy = nofib.summarize_inner([{"ok": True, "inner_ratio": 4.0}])
        self.assertEqual(legacy["benchmarks"], 1)
        self.assertAlmostEqual(legacy["inner_geomean_ratio"], 4.0)
        # AOT telemetry block keys are untouched.
        block = nofib.build_suite_aot_block(None, 12.5, 100.0, "full")
        self.assertEqual(
            sorted(block),
            ["aot_cache_bytes", "aot_cache_hit", "aot_mode", "aot_train_ms"],
        )
        self.assertEqual(block["aot_mode"], "full")
        # Per-record wiring still emits every Lane 105 field name.
        source = inspect.getsource(nofib.run_benchmark)
        for field in ("inner_ratio_jvm_native", "jvm_startup_ms",
                      "native_startup_ms", "jvm_aot", "inner_ratio"):
            self.assertIn(field, source)

    def test_regression_refusal_writes_no_output(self) -> None:
        """A refused receipt leaves no output file behind (fail-closed)."""
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "verdict.json"
            rc = ingest.main(["--receipt", str(Path(tmp) / "missing.json"),
                              "--out", str(out),
                              "--suite", str(Path(tmp)),
                              "--manifest", str(Path(tmp) / "m.json")])
            self.assertEqual(rc, 2)
            self.assertFalse(out.exists())


class Slice5PositiveTriad(unittest.TestCase):
    """Positive: canonical provenance ingests; real unlit is preferred."""

    def test_positive_canonical_paired_receipt_ingests_ok(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            src, manifest, digest = _mk_suite(tmpdir)
            doc, reason = ingest.ingest_receipt(
                _receipt(_paired_cell(src, digest)), tmpdir, manifest)
            self.assertIsNotNone(doc)
            assert doc is not None
            cell = doc["cells"][0]
            self.assertEqual(cell["verdict"], "ok")
            self.assertEqual(cell["native_ms"], 10.0)
            self.assertEqual(cell["target_ms"], 20.0)
            self.assertEqual(cell["ratio_target_over_native"], 2.0)
            self.assertEqual(
                doc["provenance"]["provenance_mode"], "canonical-hs-pipeline")
            self.assertEqual(
                doc["provenance"]["canonical_source_sha256"],
                {"tak:default": digest})
            self.assertIn("1 ok", reason)
            # End-to-end through ``main`` writes the verdict file.
            receipt_path = tmpdir / "receipt.json"
            receipt_path.write_text(
                json.dumps(_receipt(_paired_cell(src, digest))))
            out = tmpdir / "verdict.json"
            self.assertEqual(ingest.main([
                "--receipt", str(receipt_path), "--out", str(out),
                "--suite", str(tmpdir), "--manifest", str(manifest)]), 0)
            written = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(written["cells"][0]["verdict"], "ok")

    def test_positive_honest_gap_only_receipt_ingests(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            src, manifest, digest = _mk_suite(tmpdir)
            doc, reason = ingest.ingest_receipt(
                _receipt(_gap_cell(src, digest)), tmpdir, manifest)
            self.assertIsNotNone(doc)
            assert doc is not None
            self.assertEqual(doc["cells"][0]["verdict"], "unsupported")
            self.assertEqual(doc["counts"]["verdict_counts"]["unsupported"], 1)
            self.assertIn("1 unsupported", reason)

    def test_positive_real_unlit_produces_twin(self) -> None:
        """An available real ``unlit`` is authoritative (``real-unlit``)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            lhs = tmpdir / "Main.lhs"
            lhs.write_text(LHS_PROBE, encoding="utf-8")
            fake = _exe(tmpdir / "unlit", "#!/bin/sh\ncat\n")
            methods: dict = {}
            twins = nofib.write_unlit_twins(
                [lhs], unlit_bin=str(fake), methods=methods)
            # ``cat`` echoes stdin: binary output used verbatim, so the
            # twin differs from the hand-rolled unlitting (which blanks
            # the doc/body lines) — proof the binary was preferred.
            self.assertEqual(twins[lhs].read_text(encoding="utf-8"), LHS_PROBE)
            self.assertNotEqual(twins[lhs].read_text(encoding="utf-8"),
                                nofib.unlit_lhs(LHS_PROBE))
            self.assertEqual(methods, {"Main.lhs": "real-unlit"})

    def test_positive_no_unlit_falls_back_hand_rolled(self) -> None:
        """No ``unlit``: hand-rolled twin, line-count-preserving."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            lhs = tmpdir / "Main.lhs"
            lhs.write_text(LHS_PROBE, encoding="utf-8")
            methods: dict = {}
            twins = nofib.write_unlit_twins(
                [lhs], unlit_bin="", methods=methods)
            twin_text = twins[lhs].read_text(encoding="utf-8")
            self.assertEqual(twin_text, nofib.unlit_lhs(LHS_PROBE))
            self.assertEqual(len(twin_text.splitlines()),
                             len(LHS_PROBE.splitlines()))
            self.assertIn('main = putStrLn "unlit-ok"', twin_text)
            self.assertEqual(methods, {"Main.lhs": "hand-rolled"})


class Slice5NegativeTriad(unittest.TestCase):
    """Negative: unprovenanced/legacy payloads refused; bad unlit refused."""

    def _refused(self, receipt: object, tmpdir: Path, manifest: Path,
                 needle: str = "INV-TEST-004") -> None:
        doc, reason = ingest.ingest_receipt(receipt, tmpdir, manifest)
        self.assertIsNone(doc)
        self.assertIn(needle, reason)

    def test_negative_unprovenanced_variants_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            src, manifest, digest = _mk_suite(tmpdir)
            good = _paired_cell(src, digest)

            def mutated(**overrides: object) -> dict:
                cell = dict(good)
                cell.update(overrides)
                return _receipt(cell)

            # Tampered canonical hash.
            self._refused(mutated(target_source_sha256="0" * 64),
                          tmpdir, manifest)
            # Native/target divergence (different sources compiled).
            self._refused(mutated(native_source_sha256=digest,
                                  target_source_sha256="f" * 64),
                          tmpdir, manifest)
            # Missing 2-seed canary.
            self._refused(mutated(seeded_canary_passed=False),
                          tmpdir, manifest)
            self._refused(mutated(seeded_canary_seeds=[7, 7]),
                          tmpdir, manifest)
            # Stdout-mismatch masquerading as paired.
            self._refused(mutated(stdout_byte_identical=False),
                          tmpdir, manifest)
            self._refused(mutated(native_stdout_sha256="a" * 64,
                                   target_stdout_sha256="b" * 64),
                          tmpdir, manifest)
            # Timings/ratio on non-paired cells.
            gap = _gap_cell(src, digest)
            gap_with_timing = dict(gap, target_ms=5.0)
            self._refused(_receipt(gap_with_timing), tmpdir, manifest)
            failed = dict(good, status="target-execute-failed")
            self._refused(_receipt(failed), tmpdir, manifest)
            # Gap without the honest compiler-refusal note.
            gap_no_note = dict(gap)
            del gap_no_note["note"]
            self._refused(_receipt(gap_no_note), tmpdir, manifest)
            # Unknown status, zero cells, count mismatch, wrong schema.
            self._refused(mutated(status="paired-ish"), tmpdir, manifest)
            self._refused({"schema": RECEIPT_SCHEMA, "cells": [],
                           "counts": {"cells": 0}}, tmpdir, manifest)
            self._refused({"schema": RECEIPT_SCHEMA, "cells": [good],
                           "counts": {"cells": 2}}, tmpdir, manifest)
            self._refused({"schema": "other-schema", "cells": [good],
                           "counts": {"cells": 1}}, tmpdir, manifest)
            self._refused(["not", "a", "dict"], tmpdir, manifest)
            # Synthetic-corpus fingerprint anywhere refuses the receipt.
            synthetic = mutated(note="emitted by LiveKernels harness")
            self._refused(_receipt(synthetic), tmpdir, manifest)
            # Source file that no longer matches the committed suite hash.
            src.write_bytes(b"module Main where\nmain = print 0 -- tampered\n")
            self._refused(_receipt(good), tmpdir, manifest)

    def test_negative_broken_unlit_falls_back_safely(self) -> None:
        """Unusable ``unlit`` binaries never raise, never stage garbage."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            lhs = tmpdir / "Main.lhs"
            lhs.write_text(LHS_PROBE, encoding="utf-8")
            expected = nofib.unlit_lhs(LHS_PROBE)
            drift = _exe(tmpdir / "drift-unlit",
                         "#!/bin/sh\nprintf 'only-one-line\\n'\n")
            hang = _exe(tmpdir / "hang-unlit", "#!/bin/sh\nsleep 30\n")
            cases = {
                "nonzero-exit": str(_exe(tmpdir / "bad-unlit",
                                         "#!/bin/sh\nexit 3\n")),
                "line-count-drift": str(drift),
                "non-executable": str(tmpdir / "no-such-unlit"),
                "directory": str(tmpdir),
            }
            for name, binary in cases.items():
                with self.subTest(binary=name):
                    methods: dict = {}
                    twins = nofib.write_unlit_twins(
                        [lhs], unlit_bin=binary, methods=methods)
                    self.assertEqual(
                        twins[lhs].read_text(encoding="utf-8"), expected)
                    self.assertEqual(methods, {"Main.lhs": "hand-rolled"})
            # Slow binary: bounded timeout degrades to the fallback.
            self.assertIsNone(nofib._run_real_unlit(str(hang), LHS_PROBE,
                                                    timeout=0.5))

    def test_negative_protected_output_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            src, manifest, digest = _mk_suite(tmpdir)
            receipt_path = tmpdir / "receipt.json"
            receipt_path.write_text(
                json.dumps(_receipt(_paired_cell(src, digest))))
            for protected in ("perf-history.json", "wave-summary.json",
                              "PERF-DASHBOARD.md"):
                with self.subTest(out=protected):
                    out = tmpdir / protected
                    rc = ingest.main([
                        "--receipt", str(receipt_path), "--out", str(out),
                        "--suite", str(tmpdir),
                        "--manifest", str(manifest)])
                    self.assertEqual(rc, 2)
                    self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
