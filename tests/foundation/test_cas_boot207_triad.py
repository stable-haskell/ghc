# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 14 ``cas-boot207`` (P0 unblocker, Class M).

The lane qualifies ``DeclSCC`` partitioning and ``CoreSemHasher``-style
content addressing over the 207-boot-module real-``.hs`` corpus:
``native-hs/mstg/CasBoot207.hs`` (library: total lexer, module
graph, Tarjan SCCs, Kahn layers, canonical ``H_sem``/``H_mstg``
hashing; folded from ``native-hs/core-sem-cas/`` under
Batch 22 Slot 1B) plus ``native-hs/mstg/CasBoot207Check.hs`` (gate)
emits ``docs/reports/cas-boot207-qualification.json`` with exact module
count, SCC count, zero-cycle verification, and wall-time metrics.

Regression: the golden ``H_sem`` fixture pins its exact hash
(``b8c381ba0bcf345e``) in both the Haskell gate and this test, the
2-cycle partition pins its exact rendering (``CycA+CycB``), and two
full gate runs emit byte-identical module hashes and corpus digest.

Positive (+): all 207 corpus modules parse, partition exactly once,
and layer-validly order with zero ``.hs-boot`` files, zero ``SOURCE``
imports, and zero ambiguous names; comment-only and whitespace-only
variants share every ``H_sem``; four alpha-rename kinds share keys
while four semantic edits move them; the normal form is a fixed point
on all 207; boundary shapes (empty module, self-loop, diamond depth 3)
behave; leaf ``H_mstg`` matches its formula and the full map
recomputes identically.

Negative (-): empty, headerless, unclosed-comment, unclosed-string,
and NUL-byte sources fail closed; eight corrupt hash shapes (empty,
truncated, long, non-hex, uppercase, ``0x``-prefixed, newline) refuse
while the pinned golden still parses; 2-cycle and self-loop graphs are
reported as cyclic (never silently linearized); a duplicated module
name stays ambiguous with no fabricated edge.

The gate compiles with bare ``ghc --make -Wall -Werror`` on ``PATH``
(no ``nix develop``); object files stay in a temporary directory so the
repository tree keeps zero build artefacts.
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
CASEM = ROOT / "native-hs" / "mstg"
LIB = CASEM / "CasBoot207.hs"
CHECK = CASEM / "CasBoot207Check.hs"
REPORT = ROOT / "docs" / "reports" / "cas-boot207-qualification.json"

GOLDEN_HSEM = "b8c381ba0bcf345e"
GOLDEN_CYCLE = "CycA+CycB"

REQUIRED_LEGS = (
    "golden-hsem-exact",
    "golden-alpha-same-key",
    "golden-cycle-partition",
    "corpus-two-pass-identical",
    "corpus-parses-clean",
    "corpus-count-207",
    "partition-total",
    "layers-valid",
    "zero-boot-nontrivial",
    "comment-invariant-207",
    "whitespace-invariant-207",
    "alpha-rename-invariant",
    "semantic-edits-move-hash",
    "normalform-idempotent-207",
    "boundary-empty-self-diamond",
    "hmstg-leaf-and-recompute",
    "refuse-malformed-5",
    "refuse-corrupt-hashes",
    "cycles-reported-not-linearized",
    "dup-module-ambiguous",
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


def _fnv1a64_hex(text: str) -> str:
    """Independent FNV-1a/64 oracle (stdlib only) for cross-checks."""
    state = 14695981039346656037
    for byte in text.encode("utf-8"):
        state = ((state ^ byte) * 1099511628211) % (1 << 64)
    return "%016x" % state


def _ghc() -> str | None:
    return shutil.which("ghc")


def _is_hash_hex(value: object) -> bool:
    return (
        isinstance(value, str)
        and len(value) == 16
        and re.fullmatch(r"[0-9a-f]{16}", value) is not None
    )


class FnOracleSelfTest(unittest.TestCase):
    def test_python_fn_oracle_matches_spec_vectors(self) -> None:
        """The test-side FNV oracle is honest: empty digest is canonical."""
        self.assertEqual(_fnv1a64_hex(""), "cbf29ce484222325")


class Boot207FilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        for path in (LIB, CHECK):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))
        self.assertTrue(REPORT.is_file(), "missing report: " + str(REPORT))

    def test_note_defined_once_and_referenced(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"Note \[Cas Boot207 Qualification\]", lib)),
            1,
            "Note must be defined exactly once",
        )
        check = CHECK.read_text(encoding="utf-8")
        self.assertIn(
            "See Note [Cas Boot207 Qualification]", check,
            "gate must reference the library Note",
        )

    def test_library_stays_pure_and_cli_shaped(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        for token in ("System.Process", "System.Environment", "getEnv",
                      "readFile", "writeFile"):
            self.assertNotIn(token, lib, "library must stay pure: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("--corpus-root", "--report-out", "--git-rev"):
            self.assertIn(token, check, "gate CLI surface missing: " + token)
        for token in ("getenv", "getEnv", "System.Process"):
            self.assertNotIn(token, check, "gate takes argv only: " + token)

    def test_goldens_pinned_in_gate(self) -> None:
        check = CHECK.read_text(encoding="utf-8")
        self.assertIn('goldenHsem = "%s"' % GOLDEN_HSEM, check)
        self.assertIn('goldenCycleRender = "%s"' % GOLDEN_CYCLE, check)

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([LIB, CHECK])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_committed_report_is_schema_valid(self) -> None:
        report = json.loads(REPORT.read_text(encoding="utf-8"))
        self.assertEqual(report["schema"], 1)
        self.assertEqual(report["lane"], "lane14-cas-boot207")
        self.assertEqual(report["corpus"]["module_count"], 207)
        self.assertEqual(report["legs"]["failed"], 0)
        self.assertEqual(
            report["legs"]["passed"], report["legs"]["total"])
        self.assertGreaterEqual(report["legs"]["total"], 20)


class Boot207BuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: boot207 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="cas-boot207-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "cas-boot207-check"
        cls._report_a = tmp / "a.json"
        cls._report_b = tmp / "b.json"
        build = subprocess.run(
            [_ghc(), "--make", "-Wall", "-Werror",
             "-inative-hs/mstg", str(CHECK),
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
            [str(cls._exe), "--corpus-root", "native-hs",
             "--report-out", str(cls._report_a), "--git-rev", git_rev],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert first.returncode == 0, (
            "gate failed:\n%s\n%s" % (first.stdout, first.stderr))
        cls.stdout_a = first.stdout
        second = subprocess.run(
            [str(cls._exe), "--corpus-root", "native-hs",
             "--report-out", str(cls._report_b), "--git-rev", git_rev],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert second.returncode == 0, (
            "second run failed:\n%s\n%s" % (second.stdout, second.stderr))
        cls.stdout_b = second.stdout

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        # Scoped to the two runner sources: the unified mstg/ home also
        # legitimately carries other builds' artefacts (e.g. JvmClosureLower
        # objects), which are not this gate's business.
        leftovers = [
            p for name in ("CasBoot207", "CasBoot207Check")
            for suffix in (".o", ".hi")
            for p in [CASEM / (name + suffix)]
            if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_all_legs_green_with_final_tally(self) -> None:
        for leg in REQUIRED_LEGS:
            self.assertIn("ok - " + leg, self.stdout_a,
                          "missing leg marker: " + leg)
        match = re.search(r"cas-boot207: (\d+)/(\d+) legs green",
                          self.stdout_a)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertGreaterEqual(int(match.group(1)), 20)

    def _load_a(self) -> dict:
        return json.loads(self._report_a.read_text(encoding="utf-8"))

    def test_report_shape_and_zero_boot(self) -> None:
        report = self._load_a()
        self.assertEqual(report["hash_alg"], "fnv1a64-canonical-v1")
        self.assertEqual(report["abi_tag"], "mstg-3.0/cas-boot207/v1")
        self.assertTrue(report["ghc"].startswith("ghc"))
        corpus = report["corpus"]
        self.assertEqual(corpus["root"], "native-hs")
        self.assertEqual(corpus["module_count"], 207)
        zero = report["zero_boot"]
        self.assertEqual(zero["hs_boot_files"], [])
        self.assertEqual(zero["source_imports"], [])
        self.assertEqual(zero["ambiguous_imports"], [])
        self.assertTrue(zero["all_partitioned"])
        self.assertTrue(zero["layers_valid"])
        self.assertGreater(zero["external_count"], 0)
        self.assertGreater(zero["intra_slice_edges"], 0)
        det = report["determinism"]
        self.assertTrue(det["two_pass_equal"])
        self.assertTrue(det["hmstg_recompute_equal"])
        inv = report["invariance"]
        self.assertEqual(inv["comment_equal"], 207)
        self.assertEqual(inv["whitespace_equal"], 207)
        self.assertEqual(inv["alpha_equal"], inv["alpha_total"])
        self.assertEqual(inv["semantic_differ"], inv["semantic_total"])
        self.assertEqual(inv["normalform_idempotent"], 207)
        timing = report["timing_ms"]
        for key in ("discover", "parse", "graph", "hash", "total"):
            self.assertIn(key, timing)
            self.assertGreaterEqual(timing[key], 0)
        self.assertLess(timing["total"], 120000)
        legs = report["legs"]
        self.assertEqual(legs["failed"], 0)
        self.assertEqual(legs["passed"], legs["total"])

    def test_modules_cover_slice_exactly_once(self) -> None:
        report = self._load_a()
        modules = report["modules"]
        self.assertEqual(len(modules), 207)
        paths = [entry["path"] for entry in modules]
        self.assertEqual(sorted(paths), paths)
        self.assertEqual(len(set(paths)), 207)
        for entry in modules:
            self.assertTrue(_is_hash_hex(entry["hsem"]))
            self.assertTrue(_is_hash_hex(entry["hmstg"]))
        layers = report["scc"]["layers"]
        flat = [path for layer in layers for scc in layer for path in scc]
        self.assertEqual(sorted(flat), paths)
        self.assertEqual(report["scc"]["max_depth"], len(layers))

    def test_corpus_digest_recomputes_from_paths(self) -> None:
        report = self._load_a()
        paths = [entry["path"] for entry in report["modules"]]
        self.assertEqual(report["corpus"]["digest"], _fnv1a64_hex("\n".join(paths)))

    def test_two_runs_emit_identical_hashes(self) -> None:
        first = self._load_a()
        other = json.loads(self._report_b.read_text(encoding="utf-8"))
        self.assertEqual(first["corpus"]["digest"], other["corpus"]["digest"])
        self.assertEqual(first["modules"], other["modules"])
        self.assertIn("cas-boot207: ", self.stdout_b)


if __name__ == "__main__":
    unittest.main()
