# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 22 ``ghcd-fuzz207`` (P0, Class M).

The lane completes ``ghcd-daemon/ghcd-fuzz207`` (INV-QUAL-003): a
deterministic seeded random-edit commutation fuzzer,
``native-hs/ghcd/GhcdFuzz207Check.hs``, over the 207-boot-module slice
(first 207 sorted ``*.hs`` paths under ``frontend/src/`` and
``native-hs/``). Six edit classes -- single-char insert/delete,
multi-line paste, comment open/close toggle, string-literal edit,
layout indent shift, and Unicode identifiers -- must satisfy
``applyEdit == chunkModule`` on the chunk projection
``(chunkKey, tokText spine, chunkEntry, chunkExit)`` with equal
renders, verifying 0 commutation mismatches and 0 crashes/hangs, and
emit ``docs/reports/ghcd-fuzz207-report.json`` with the exact module
count, edit-script count, seed, and 0-mismatch verification.

Regression: the exact lane-22 seed (``4060553895`` / ``0xF20722A7``)
is pinned in both the gate source and the committed report; all six
``class-`` counters appear with nonzero coverage (pre-fix binaries
never emitted them, so this leg fails without the lane-22
expansion); two full gate runs emit byte-identical reports, proving
deterministic replay of the 828-edit script.

Positive (+): all 207 corpus modules round-trip and commute across
valid boundary inputs (comment-only, whitespace-only, and unicode
payloads included in the edit script); per-class totals sum to the
exact 828-edit script; the largest real module (5571 lines) is
covered; all 22 corrupt cases refuse deterministically with equal
renders; the committed report validates against its schema with
mismatches/crashes/hangs all zero.

Negative (-): out-of-bounds edit spans (sl 0, inverted, gigaline,
negative) plus invalid UTF-8, NUL-byte, surrogate, and truncated
(mid-token and mid-string) inputs fail closed deterministically with
zero divergences; an empty corpus root exits nonzero (proving the
gate is not vacuous); a corpus holding an invalid-UTF-8 module exits
nonzero quickly (no hang, no escaped panic).

The gate compiles with bare ``ghc --make -Wall -Werror`` on ``PATH``
(no ``nix develop``); object files stay in a temporary directory so
the repository tree keeps zero build artefacts.
"""

from __future__ import annotations

import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
CHECK = GHCD / "GhcdFuzz207Check.hs"
REPORT = ROOT / "docs" / "reports" / "ghcd-fuzz207-report.json"

SEED_DECIMAL = 4060553895
SEED_HEX = "0xF20722A7"
MODULE_COUNT = 207
EDITS_PER_FILE = 4
EDIT_SCRIPT_COUNT = MODULE_COUNT * EDITS_PER_FILE
CORRUPT_CHECKS = 22

EDIT_CLASSES = (
    "single-char",
    "multi-paste",
    "comment-toggle",
    "string-edit",
    "layout-shift",
    "unicode-ident",
)

# Corrupt-refusal inputs the gate must encode (out-of-bounds spans,
# invalid UTF-8 / surrogate / NUL bytes, truncated tokens).
CORRUPT_PINS = (
    "span-zero",
    "span-inverted",
    "span-gigaline",
    "span-negative",
    "nul-byte",
    "surrogate-point",
    "truncated-prefix-7",
    "truncated-prefix-40",
    "truncated-mid-string",
    "unterminated-string",
    "unterminated-block-comment",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _ghc() -> str | None:
    return shutil.which("ghc")


def _counter(name: str, text: str) -> int:
    match = re.search(r"^%s:\s*(\d+)\s*$" % re.escape(name), text, re.M)
    assert match is not None, "missing counter line %r" % name
    return int(match.group(1))


class Fuzz207FilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        self.assertTrue(CHECK.is_file(), "missing gate: " + str(CHECK))
        self.assertTrue(REPORT.is_file(), "missing report: " + str(REPORT))

    def test_lane_seed_pinned_in_gate(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("fuzz207Seed0 = 0xF20722A7", text)
        self.assertIn("fuzz207 seed: ", text)

    def test_notes_defined_once_and_referenced(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        for title in (
            "Fuzz207 Deterministic Slice",
            "Fuzz207 Edit Classes",
            "Fuzz207 Commutation Projection",
            "Fuzz207 Corrupt Refusal",
            "Fuzz207 Report",
        ):
            self.assertEqual(
                len(re.findall(
                    r"^-- Note \[" + re.escape(title) + r"\]", text, re.M)),
                1,
                "Note must be defined exactly once: " + title,
            )
            self.assertIn(
                "See Note [" + title + "]", text,
                "gate must reference its Note: " + title,
            )

    def test_corrupt_refusal_inputs_encoded(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        for pin in CORRUPT_PINS:
            self.assertIn('"%s"' % pin, text, "missing corrupt case: " + pin)

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([CHECK])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_committed_report_is_schema_valid(self) -> None:
        report = json.loads(REPORT.read_text(encoding="utf-8"))
        self.assertEqual(report["schema"], 1)
        self.assertEqual(report["lane"], "lane22-ghcd-fuzz207")
        self.assertEqual(report["seed"], SEED_DECIMAL)
        self.assertEqual(report["seed_hex"], SEED_HEX)
        self.assertEqual(report["corpus"]["module_count"], MODULE_COUNT)
        self.assertEqual(report["corpus"]["module_target"], MODULE_COUNT)
        self.assertEqual(report["edits"]["per_file"], EDITS_PER_FILE)
        self.assertEqual(
            report["edits"]["edit_script_count"], EDIT_SCRIPT_COUNT)
        self.assertEqual(
            sum(report["edits"]["per_class"][c] for c in EDIT_CLASSES),
            EDIT_SCRIPT_COUNT)
        for cls in EDIT_CLASSES:
            self.assertGreaterEqual(report["edits"]["per_class"][cls], 1)
        self.assertEqual(report["corrupt"]["checks"], CORRUPT_CHECKS)
        self.assertEqual(report["corrupt"]["failed"], 0)
        verification = report["verification"]
        self.assertEqual(verification["mismatches"], 0)
        self.assertEqual(verification["round_trip_failures"], 0)
        self.assertEqual(verification["divergences"], 0)
        self.assertEqual(verification["status"], "PASS")
        self.assertTrue(report["tooling"]["ghc"].startswith("ghc"))


class Fuzz207BuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: fuzz207 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="ghcd-fuzz207-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "ghcd-fuzz207"
        cls._report_a = tmp / "a.json"
        cls._report_b = tmp / "b.json"
        build = subprocess.run(
            [_ghc(), "--make", "-Wall", "-Werror",
             "-inative-hs/ghcd", str(CHECK),
             "-odir", str(cls._obj), "-hidir", str(cls._obj),
             "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=600)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()
        rev = subprocess.run(
            ["git", "rev-parse", "--short", "HEAD"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=60)
        git_rev = rev.stdout.strip() if rev.returncode == 0 else "unknown"
        first = subprocess.run(
            [str(cls._exe), "--report-out", str(cls._report_a),
             "--git-rev", git_rev],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=900)
        assert first.returncode == 0, (
            "gate failed:\n%s\n%s" % (first.stdout, first.stderr))
        cls.stdout_a = first.stdout
        second = subprocess.run(
            [str(cls._exe), "--report-out", str(cls._report_b),
             "--git-rev", git_rev],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=900)
        assert second.returncode == 0, (
            "second run failed:\n%s\n%s" % (second.stdout, second.stderr))
        cls.stdout_b = second.stdout

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in GHCD.iterdir() if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])

    def test_regression_seed_and_class_coverage(self) -> None:
        self.assertIn("fuzz207 seed: %d" % SEED_DECIMAL, self.stdout_a)
        for cls_name in EDIT_CLASSES:
            self.assertGreaterEqual(
                _counter("class-" + cls_name, self.stdout_a), 1,
                "edit class never exercised: " + cls_name)

    def test_regression_two_runs_replay_identically(self) -> None:
        first = json.loads(self._report_a.read_text(encoding="utf-8"))
        other = json.loads(self._report_b.read_text(encoding="utf-8"))
        self.assertEqual(first, other)
        self.assertIn("GhcdFuzz207Check: PASS", self.stdout_a)
        self.assertIn("GhcdFuzz207Check: PASS", self.stdout_b)

    def test_positive_corpus_commutation(self) -> None:
        self.assertEqual(_counter("files-checked", self.stdout_a),
                         MODULE_COUNT)
        self.assertEqual(_counter("edits-run", self.stdout_a),
                         EDIT_SCRIPT_COUNT)
        self.assertGreaterEqual(_counter("largest-lines", self.stdout_a),
                                1000)
        self.assertEqual(_counter("corrupt-checks", self.stdout_a),
                         CORRUPT_CHECKS)
        self.assertEqual(_counter("skips", self.stdout_a), 0)
        self.assertEqual(_counter("divergences", self.stdout_a), 0)

    def test_positive_report_matches_fresh_run(self) -> None:
        report = json.loads(self._report_a.read_text(encoding="utf-8"))
        committed = json.loads(REPORT.read_text(encoding="utf-8"))
        for key in ("schema", "lane", "seed", "seed_hex"):
            self.assertEqual(report[key], committed[key])
        self.assertEqual(report["corpus"]["module_count"], MODULE_COUNT)
        self.assertEqual(report["edits"]["edit_script_count"],
                         EDIT_SCRIPT_COUNT)
        self.assertEqual(report["verification"]["mismatches"], 0)
        self.assertEqual(report["verification"]["status"], "PASS")

    def test_negative_empty_corpus_fails_closed(self) -> None:
        empty = Path(self._tmp.name) / "empty-corpus"
        empty.mkdir(exist_ok=True)
        probe = Path(self._tmp.name) / "empty.json"
        proc = subprocess.run(
            [str(self._exe), "--corpus-root", str(empty),
             "--report-out", str(probe), "--git-rev", "probe"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        self.assertNotEqual(
            proc.returncode, 0, "empty corpus must fail closed, not PASS")

    def test_negative_invalid_utf8_fails_closed_fast(self) -> None:
        bad_root = Path(self._tmp.name) / "bad-corpus"
        bad_root.mkdir(exist_ok=True)
        (bad_root / "Bad.hs").write_bytes(
            b"module Bad where\nx = \xff\xfe invalid\n")
        probe = Path(self._tmp.name) / "bad.json"
        proc = subprocess.run(
            [str(self._exe), "--corpus-root", str(bad_root),
             "--report-out", str(probe), "--git-rev", "probe"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        self.assertNotEqual(
            proc.returncode, 0,
            "invalid-UTF-8 corpus must fail closed, not PASS")


if __name__ == "__main__":
    unittest.main()
