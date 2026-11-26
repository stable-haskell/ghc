# SPDX-License-Identifier: Apache-2.0
"""Differential oracle for the in-process Haskell CPP stage (Track #4).

INV-QUAL-002: the external third-party verifier is the real system
``clang -E -undef -traditional`` (``cpp`` fallback); ``NativeHsCpp`` +
``NativeUnlit`` run in-process inside one compiled driver. Parity cases
require byte-identical stdout; refusal cases require BOTH sides to
exit nonzero (malformed directives and unclosed ``#if`` blocks fail
closed, never silently accepted).

INV-QUAL-007 triad for the ``joinDir`` ``./``-prefix defect (the
reference tool shows ``# 1 "./include/leaf.h" 1`` for nested
quote-includes; a ``stripDots`` helper wrongly deleted that prefix):
regression pins the exact nested-include marker, positive cases cover
valid boundary/real-corpus inputs across the repaired path, negative
cases cover malformed/illegal inputs that must refuse on both sides.
"""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))

import run_hs_cpp_oracle as oracle

MINVER_DEF = oracle.MINVER_DEF
REQUIRED_FEATURE_IDS = (
    "feat-datakinds",
    "feat-blockcomment",
    "feat-birdtrack",
    "feat-neg-malformed-directive",
    "feat-neg-unclosed-if",
)

SPACING_REGRESSION_SRC = """{-# LANGUAGE CPP #-}
#define ADD(a,b) ((a)+(b))
r1 = ADD(1, 2)
"""

DOT_PREFIX_REGRESSION_TOP = """{-# LANGUAGE CPP #-}
#include "sub/mid.h"
top = 1
"""

DOT_PREFIX_REGRESSION_MID = """#include "leaf.h"
mid = 1
"""

DOT_PREFIX_REGRESSION_LEAF = """leaf = 1
"""


def _write(work: Path, rel: str, content: str) -> None:
    path = work / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")


class OracleHarness(unittest.TestCase):
    """Shared driver build + calibration (one per test class)."""

    work: Path
    driver: Path
    binary: str
    is_clang: bool
    padding: int

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="test-hs-cpp-oracle-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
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
        lhs: bool = False,
        rel: str = "case.hs",
    ) -> bytes:
        """Run one parity case; fail unless both succeed byte-identical."""
        _write(self.work, rel, source)
        case = oracle.CorpusCase(
            case_id="inline",
            kind="parity",
            rel=rel,
            args=list(args or []),
            lhs=lhs,
            display="case.unlit.hs" if lhs else "",
        )
        record = oracle.run_case(
            self.binary, self.is_clang, self.driver, self.work, case,
            self.padding,
        )
        self.assertEqual(record["status"], "pass", msg=record["detail"])
        ref_exit, ref_out = self._reference_outputs(case)
        return ref_out

    def _reference_outputs(
        self, case: oracle.CorpusCase
    ) -> tuple[int, bytes]:
        ref_rel = case.rel
        if case.lhs:
            unlitted = oracle.reference_unlit(
                (self.work / case.rel).read_text(encoding="utf-8")
            )
            ref_rel = case.effective_display()
            (self.work / ref_rel).write_text(unlitted, encoding="utf-8")
        return oracle.run_reference(
            self.binary, self.is_clang, self.work, ref_rel, case.args
        )

    def neg_case(self, source: str, rel: str = "neg.hs") -> None:
        """Run one refusal case; fail unless BOTH sides exit nonzero."""
        _write(self.work, rel, source)
        case = oracle.CorpusCase(
            case_id="inline-neg", kind="neg", rel=rel, args=[]
        )
        record = oracle.run_case(
            self.binary, self.is_clang, self.driver, self.work, case,
            self.padding,
        )
        self.assertEqual(record["status"], "pass", msg=record["detail"])

class SpacingRegressionTest(OracleHarness):
    """Regression leg: traditional verbatim-argument spacing."""

    def test_add_spacing_pins_verbatim_space(self) -> None:
        out = self.parity_case(SPACING_REGRESSION_SRC, rel="spacing_reg.hs")
        self.assertIn(b"((1)+( 2))", out)


class DotPrefixRegressionTest(OracleHarness):
    """Regression leg: nested quote-include keeps the ``./`` prefix."""

    def test_nested_include_marker_is_verbatim(self) -> None:
        _write(self.work, "sub/mid.h", DOT_PREFIX_REGRESSION_MID)
        _write(self.work, "sub/leaf.h", DOT_PREFIX_REGRESSION_LEAF)
        out = self.parity_case(
            DOT_PREFIX_REGRESSION_TOP, rel="dot_prefix_top.hs"
        )
        self.assertIn(b'# 1 "./sub/leaf.h" 1', out)


class PositiveTriadTest(OracleHarness):
    """Positive (+) leg: valid boundary/real-corpus inputs, byte-identical."""

    def test_empty_body_and_zero_param_macro(self) -> None:
        self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "#define EMPTY\n"
            "#define ZERO() 0\n"
            "a = EMPTY\n"
            "b = ZERO()\n",
            rel="empty_zero.hs",
        )

    def test_nested_conditionals_with_defined(self) -> None:
        self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "#define LEVEL 2\n"
            "#if defined(LEVEL)\n"
            "#if LEVEL == 2\n"
            "hit = 1\n"
            "#elif LEVEL == 3\n"
            "miss = 1\n"
            "#else\n"
            "other = 1\n"
            "#endif\n"
            "#endif\n",
            rel="nested_cond.hs",
        )

    def test_block_comment_and_unboxed_tuple(self) -> None:
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "{-# LANGUAGE MagicHash #-}\n"
            "#define ID(x) [x]\n"
            "/* ID must not expand inside this comment */\n"
            "w = ID/*c*/(1)\n"
            "tup = (# 1, 2 #)\n"
            "prim x# = x#\n"
            "s = \"/* not a comment */\"\n",
            rel="comment_tuple.hs",
        )
        self.assertIn(b"tup = (# 1, 2 #)", out)
        self.assertNotIn(b"ID must not expand", out)
        self.assertIn(b's = "/* not a comment */"', out)

    def test_datakinds_primes_module(self) -> None:
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "{-# LANGUAGE DataKinds #-}\n"
            "{-# LANGUAGE KindSignatures #-}\n"
            "module FeatCheck where\n"
            "#if MIN_VERSION_base(4,18,0)\n"
            "newEnough = True\n"
            "#else\n"
            "oldEnough = False\n"
            "#endif\n"
            "data Nat = Z | S Nat\n"
            "primes = sieve [2 ..]\n"
            "  where\n"
            "    sieve (p : xs) = p : sieve [x | x <- xs, x `rem` p /= 0]\n"
            "    sieve [] = []\n",
            args=["-D", MINVER_DEF],
            rel="datakinds_check.hs",
        )
        self.assertIn(b"newEnough = True", out)

    def test_birdtrack_lhs_preserves_lines(self) -> None:
        lhs = (
            "> {-# LANGUAGE CPP #-}\n"
            "> module BirdCheck where\n"
            "Commentary naming FOO vanishes.\n"
            "> #define FOO 42\n"
            "> foo = FOO\n"
            "> #ifdef FOO\n"
            "> hasFoo = 1\n"
            "> #endif\n"
        )
        out = self.parity_case(lhs, lhs=True, rel="bird_check.lhs")
        self.assertIn(b"foo = 42", out)
        self.assertIn(b"hasFoo = 1", out)
        unlitted = oracle.reference_unlit(lhs)
        self.assertEqual(len(unlitted.split("\n")), len(lhs.split("\n")))


class NegativeTriadTest(OracleHarness):
    """Negative (-) leg: malformed inputs refuse on both sides."""

    def test_malformed_directive_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n#define\nx = 1\n",
            rel="neg_malformed.hs",
        )

    def test_unclosed_if_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n#define FOO 1\n#ifdef FOO\nx = 1\n",
            rel="neg_unclosed.hs",
        )

    def test_unterminated_comment_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n/* never closed\nx = 1\n",
            rel="neg_comment.hs",
        )

    def test_division_by_zero_in_if_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n#if 1 / 0\nx = 1\n#endif\n",
            rel="neg_divzero.hs",
        )


class LiveOracleTest(unittest.TestCase):
    """End-to-end: the shipped harness passes and writes a valid report."""

    def test_full_oracle_green_and_report(self) -> None:
        with tempfile.TemporaryDirectory(prefix="hs-cpp-oracle-live-") as tmp:
            report = Path(tmp) / "hs-cpp-oracle.json"
            proc = subprocess.run(
                [
                    sys.executable,
                    str(REPO / "scripts" / "run_hs_cpp_oracle.py"),
                    "--report",
                    str(report),
                ],
                capture_output=True,
                text=True,
                timeout=600,
            )
            self.assertEqual(
                proc.returncode, 0,
                msg=proc.stdout[-2000:] + proc.stderr[-2000:],
            )
            payload = json.loads(report.read_text(encoding="utf-8"))
        summary = payload["summary"]
        self.assertEqual(summary["failed"], 0, msg=json.dumps(payload)[:2000])
        self.assertGreaterEqual(summary["total"], 24)
        self.assertEqual(summary["passed"], summary["total"])
        self.assertIn(payload["tool"], ("clang", "cpp"))
        self.assertTrue(0 <= payload["padding"] <= 64)
        ids = [case["id"] for case in payload["cases"]]
        for required in list(REQUIRED_FEATURE_IDS) + ["include.hs", "spacing.hs"]:
            self.assertIn(required, ids)
        for case in payload["cases"]:
            self.assertEqual(case["status"], "pass", msg=case["id"])
            self.assertIn(case["kind"], ("parity", "neg"))


if __name__ == "__main__":
    unittest.main()
