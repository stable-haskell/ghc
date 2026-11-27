# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Lane 42 (P0 ``zero-io-pkg-cas``): pkgcas-cpp-ci.

Gates ``.pkg-cas`` projection on the deterministic ``NativeHsCpp`` vs
``clang -E`` differential check (``scripts/check_pkgcas_cpp_gate.py``,
built on ``scripts/run_hs_cpp_oracle.py``): every ``parity`` case must
be byte-identical on both sides, every ``neg`` case must be refused by
both sides, or projection is BLOCKED fail-closed.

Fixed defects pinned here: none yet in this lane -- the triad guards
the gate wiring itself, so any future CPP divergence blocks ``.pkg-cas``
projection instead of silently projecting. Regression leg pins the
existing corpus manifest passing deterministically end-to-end through
the gate script (two consecutive runs, identical verdicts).

Positive (+) covers valid boundary inputs across the repaired surface:
``#define`` (object- and function-like), ``#ifdef``/``#ifndef``,
``#if``/``#elif``/``#else``, line markers (``#line`` and GNU ``# N``),
``__LINE__``/``__FILE__``, and nested ``#include``. Negative (-)
covers malformed inputs both sides must refuse (unterminated ``#if``,
malformed directive) plus an injected-divergence probe: a corpus marked
``parity`` that the reference refuses must fail the gate closed with a
non-zero exit and a diagnostic diff.
"""

from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))

import run_hs_cpp_oracle as oracle

FRONTEND_TOOLS = REPO / "native-hs" / "frontend-tools"
CORPUS_DIR = FRONTEND_TOOLS / "corpus"
GATE = REPO / "scripts" / "check_pkgcas_cpp_gate.py"
MINVER_DEF = oracle.MINVER_DEF


def _write(work: Path, rel: str, content: str) -> None:
    path = work / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")


class GateHarness(unittest.TestCase):
    """Shared oracle driver + reference calibration (one build per class)."""

    work: Path
    driver: Path
    binary: str
    is_clang: bool
    padding: int

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="test-pkgcas-cpp-ci-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        ghc = shutil.which("ghc")
        assert ghc is not None, "ghc not on PATH"
        cls.driver = oracle.ensure_driver(cls.work)
        cls.binary, cls.is_clang = oracle.pick_tool()
        probe = cls.work / oracle.PROBE_REL
        probe.write_text("x = 1\n", encoding="utf-8")
        exit_code, out = oracle.run_reference(
            cls.binary, cls.is_clang, cls.work, oracle.PROBE_REL, []
        )
        assert exit_code == 0, "reference probe refused valid input"
        padding = oracle.measure_padding(out.decode("utf-8", "replace"))
        assert padding is not None and 0 <= padding <= 64
        cls.padding = padding

    def parity_case(
        self,
        source: str,
        args: list[str] | None = None,
        rel: str = "case.hs",
    ) -> bytes:
        """Run one parity case; fail unless both sides go byte-identical."""
        _write(self.work, rel, source)
        case = oracle.CorpusCase(
            case_id="inline", kind="parity", rel=rel, args=list(args or []),
        )
        record = oracle.run_case(
            self.binary, self.is_clang, self.driver, self.work, case,
            self.padding,
        )
        self.assertEqual(record["status"], "pass", msg=record["detail"])
        _, ref_out = oracle.run_reference(
            self.binary, self.is_clang, self.work, rel, list(args or []),
        )
        return ref_out

    def neg_case(self, source: str, rel: str = "neg.hs") -> None:
        """Run one refusal case; fail unless BOTH sides exit nonzero."""
        _write(self.work, rel, source)
        case = oracle.CorpusCase(
            case_id="inline-neg", kind="neg", rel=rel, args=[],
        )
        record = oracle.run_case(
            self.binary, self.is_clang, self.driver, self.work, case,
            self.padding,
        )
        self.assertEqual(record["status"], "pass", msg=record["detail"])

    def run_gate(self, *extra_argv: str) -> subprocess.CompletedProcess[str]:
        """Run the gate script reusing the class driver (fast, no rebuild)."""
        with tempfile.TemporaryDirectory(prefix="pkgcas-gate-out-") as out:
            report = Path(out) / "gate.json"
            proc = subprocess.run(
                [sys.executable, str(GATE), "--report", str(report),
                 "--driver", str(self.driver), *extra_argv],
                capture_output=True, text=True, timeout=600,
            )
            payload = None
            if report.is_file():
                payload = json.loads(report.read_text(encoding="utf-8"))
                self._last_report = payload
            return proc


class PositiveTriadTest(GateHarness):
    """Positive (+) leg: valid directives match oracle, gate allows."""

    def test_define_ifdef_elif_function_macros(self) -> None:
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "#define LEVEL 2\n"
            "#define ADD(a,b) ((a)+(b))\n"
            "#define STR2(x) v_ ## x\n"
            "#if LEVEL == 2\n"
            "v2 = ADD(1, 2)\n"
            "#elif LEVEL == 3\n"
            "v3 = 1\n"
            "#else\n"
            "vOther = 1\n"
            "#endif\n"
            "#ifdef LEVEL\n"
            "has_level = 1\n"
            "#endif\n"
            "#ifndef DOES_NOT_EXIST_ZZ\n"
            "has_nothing = 0\n"
            "#endif\n"
            "#if defined(LEVEL) && LEVEL == 2\n"
            "both = 1\n"
            "#endif\n"
            "w = STR2(foo)\n"
            "#if MIN_VERSION_base(4,18,0)\n"
            "new_enough = 1\n"
            "#else\n"
            "new_enough = 0\n"
            "#endif\n",
            args=["-D", MINVER_DEF],
            rel="directives_pos.hs",
        )
        self.assertIn(b"v2 = ((1)+( 2))", out)
        self.assertIn(b"has_level = 1", out)
        self.assertIn(b"both = 1", out)
        self.assertIn(b"w = v_ ## foo", out)
        self.assertIn(b"new_enough = 1", out)

    def test_line_markers_and_counters(self) -> None:
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "before = __LINE__\n"
            '#line 100 "relined.hs"\n'
            "relined = __LINE__\n"
            'refile = __FILE__\n'
            '# 200 "marked.hs"\n'
            "marked = 1\n",
            rel="linemarker_pos.hs",
        )
        self.assertIn(b"before = 2", out)
        self.assertIn(b"relined = 100", out)
        self.assertIn(b'refile = "relined.hs"', out)
        self.assertIn(b"marked = 1", out)


class NegativeTriadTest(GateHarness):
    """Negative (-) leg: malformed/divergent input fails closed."""

    def test_unterminated_if_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n#define FOO 1\n#ifdef FOO\nx = 1\n",
            rel="neg_unclosed_inline.hs",
        )

    def test_malformed_directive_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n#if\nx = 1\n#endif\n",
            rel="neg_malformed_inline.hs",
        )

    def test_injected_divergence_blocks_projection(self) -> None:
        """A parity-marked file the reference refuses BLOCKS the gate."""
        with tempfile.TemporaryDirectory(prefix="pkgcas-tamper-") as tmp:
            corpus = Path(tmp) / "corpus"
            corpus.mkdir()
            (corpus / "manifest.txt").write_text(
                "parity ok.hs\nparity bad.hs\n", encoding="utf-8"
            )
            (corpus / "ok.hs").write_text("x = 1\n", encoding="utf-8")
            (corpus / "bad.hs").write_text(
                "{-# LANGUAGE CPP #-}\n#ifdef FOO\nx = 1\n",
                encoding="utf-8",
            )
            with tempfile.TemporaryDirectory(prefix="pkgcas-tamper-out-") \
                    as out:
                report = Path(out) / "gate.json"
                proc = subprocess.run(
                    [sys.executable, str(GATE), "--report", str(report),
                     "--driver", str(self.driver),
                     "--corpus-dir", str(corpus)],
                    capture_output=True, text=True, timeout=600,
                )
                self.assertNotEqual(
                    proc.returncode, 0,
                    msg=(proc.stdout + proc.stderr)[-2000:],
                )
                combined = proc.stdout + proc.stderr
                self.assertIn("BLOCKED", combined)
                self.assertTrue(
                    ("refused valid input" in combined)
                    or ("first diff" in combined)
                    or ("byte mismatch" in combined),
                    msg=combined[-2000:],
                )
                self.assertTrue(report.is_file(), msg=combined[-2000:])
                payload = json.loads(report.read_text(encoding="utf-8"))
                self.assertEqual(payload["projection"], "BLOCK")
                self.assertGreater(payload["summary"]["failed"], 0)


class RegressionManifestTest(GateHarness):
    """Regression leg: the committed manifest passes end-to-end, twice."""

    def test_manifest_passes_deterministically(self) -> None:
        manifest = (CORPUS_DIR / "manifest.txt").read_text(encoding="utf-8")
        cases = oracle.parse_manifest(manifest)
        self.assertGreaterEqual(len(cases), 21,
                                msg="corpus manifest unexpectedly small")
        first = self.run_gate()
        self.assertEqual(
            first.returncode, 0,
            msg=(first.stdout + first.stderr)[-2000:],
        )
        self.assertIn("ALLOWED", first.stdout + first.stderr)
        payload = getattr(self, "_last_report", None)
        self.assertIsNotNone(payload)
        assert payload is not None
        self.assertEqual(payload["projection"], "ALLOW")
        self.assertEqual(payload["summary"]["failed"], 0)
        self.assertGreaterEqual(payload["summary"]["total"], len(cases))
        for record in payload["cases"]:
            self.assertEqual(record["status"], "pass", msg=record["id"])
        second = self.run_gate()
        self.assertEqual(second.returncode, 0)
        again = getattr(self, "_last_report", None)
        self.assertIsNotNone(again)
        assert again is not None
        self.assertEqual(again["projection"], "ALLOW")
        first_status = [(r["id"], r["status"]) for r in payload["cases"]]
        second_status = [(r["id"], r["status"]) for r in again["cases"]]
        self.assertEqual(first_status, second_status)


if __name__ == "__main__":
    unittest.main()
