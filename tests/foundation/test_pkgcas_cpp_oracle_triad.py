# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Lane 16 (P0 unblocker ``pkgcas-cpp-oracle``).

Differential oracle: the in-process ``NativeHsCpp`` preprocessor
(``native-hs/frontend-tools/``) versus the real external reference tool
(``clang -E -undef -traditional``, ``cpp`` fallback). Parity cases
require byte-identical stdout on both sides; refusal cases require BOTH
sides to exit nonzero (fail closed, never silently accepted).

Two genuine ``NativeHsCpp`` defects found by this oracle ship in the
same lane with their regression pins below:

* resync markers: after a run of 9+ collapsible-blank output lines the
  reference tool collapses to one blank (none after a marker) plus a
  ``# N "file"`` resync; the native side passed the run through 1:1
  (``corpus/condelif.hs`` failed 20/21 before the fix);
* ``#elif`` taken-tracking: a false ``#elif`` recorded its branch taken,
  so a later true ``#elif`` never evaluated and its content vanished
  (``#if 0`` / ``#elif 0`` / ``#elif 1`` dropped the ``#elif 1``
  branch entirely).

Regression leg pins the historic traditional-spacing collapse
(``ADD(1, 2)`` -> ``((1)+( 2))``) plus both Lane 16 defects. Positive
(+) covers valid boundary/real-corpus inputs across the repaired paths
(``MIN_VERSION_*`` macros, ``#if``/``#elif``/``#ifdef``/``#ifndef``,
token pasting, stringification, ``#line`` directives, nested
``#include``, and zero-``/tmp`` in-memory execution). Negative (-)
covers malformed inputs both sides must refuse, including the four
mandated fail-closed probes: cyclic ``#include``, ``#error``,
unterminated ``#if``, and division-by-zero in ``#if``.
"""

from __future__ import annotations

import json
import os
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
NATIVE_HS_CPP = FRONTEND_TOOLS / "NativeHsCpp.hs"
REPORT_PATH = REPO / "docs" / "reports" / "native-hs-cpp-oracle.json"

MINVER_DEF = oracle.MINVER_DEF

# The native side must stay free of temp-file and process-spawning
# surface: include search reads files in place, everything else is
# in-memory string processing. Checked structurally (positive leg) and
# enforced by running the oracle under an unwritable TMPDIR.
FORBIDDEN_IMPORTS = (
    "System.Process",
    "System.Cmd",
    "System.IO.Temp",
    "System.Posix.Temp",
    "System.Directory.getTemporaryDirectory",
    "createTemp",
    "withTemp",
)

# Regression pin 1 (historic): traditional verbatim argument spacing.
SPACING_REGRESSION_SRC = """{-# LANGUAGE CPP #-}
#define ADD(a,b) ((a)+(b))
r1 = ADD(1, 2)
"""

# Regression pin 2 (Lane 16 resync defect): a 10-line skipped run must
# collapse to one blank plus a `# 13` resync, byte-identical.
RESYNC_REGRESSION_SRC = """{-# LANGUAGE CPP #-}
top = 1
#if 0
dead0 = 0
dead1 = 0
dead2 = 0
dead3 = 0
dead4 = 0
dead5 = 0
dead6 = 0
dead7 = 0
#endif
bot = 1
"""

# Regression pin 3 (Lane 16 elif-taken defect): a false `#elif` must not
# mark the group taken; the later true `#elif 1` branch must emit.
ELIF_REGRESSION_SRC = """{-# LANGUAGE CPP #-}
#if 0
a = 1
#elif 0
b = 2
#elif 1
c = 3
#else
d = 4
#endif
"""


def _write(work: Path, rel: str, content: str) -> None:
    path = work / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")


class OracleHarness(unittest.TestCase):
    """Shared driver build + reference calibration (one per test class)."""

    work: Path
    driver: Path
    checker: Path
    binary: str
    is_clang: bool
    padding: int

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="test-pkgcas-cpp-")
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
        # The shipped checker must compile clean under the strict
        # upstreamable warning set (INV-QUAL-004).
        cls.checker = cls.work / "HsCppCheck-strict"
        build = subprocess.run(
            [
                ghc, "-O1", "-Wall", "-Werror", "-Wcompat",
                "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                "-Widentities", "-Wredundant-constraints",
                "-Wmissing-export-lists",
                "--make", str(FRONTEND_TOOLS / "HsCppCheck.hs"),
                "-i" + str(FRONTEND_TOOLS), "-o", str(cls.checker),
            ],
            capture_output=True, text=True, timeout=600,
        )
        assert build.returncode == 0, \
            "HsCppCheck -Wall -Werror build failed:\n" + build.stderr[-3000:]

    def parity_case(
        self,
        source: str,
        args: list[str] | None = None,
        rel: str = "case.hs",
    ) -> bytes:
        """Run one parity case; fail unless both succeed byte-identical."""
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


class SpacingRegressionTest(OracleHarness):
    """Regression leg, pin 1: traditional verbatim argument spacing."""

    def test_add_spacing_pins_verbatim_space(self) -> None:
        out = self.parity_case(SPACING_REGRESSION_SRC, rel="spacing_reg.hs")
        self.assertIn(b"((1)+( 2))", out)


class ResyncRegressionTest(OracleHarness):
    """Regression leg, pin 2 (Lane 16): long-skip resync markers."""

    def test_long_skip_collapses_with_resync(self) -> None:
        out = self.parity_case(
            RESYNC_REGRESSION_SRC, rel="resync_reg.hs",
        )
        self.assertIn(b'# 13 "resync_reg.hs"', out)
        self.assertIn(b"bot = 1", out)


class ElifTakenRegressionTest(OracleHarness):
    """Regression leg, pin 3 (Lane 16): false elif takes nothing."""

    def test_false_elif_does_not_block_later_elif(self) -> None:
        out = self.parity_case(ELIF_REGRESSION_SRC, rel="elif_reg.hs")
        self.assertIn(b"c = 3", out)
        self.assertNotIn(b"a = 1", out)
        self.assertNotIn(b"b = 2", out)
        self.assertNotIn(b"d = 4", out)


class PositiveTriadTest(OracleHarness):
    """Positive (+) leg: valid boundary/real-corpus inputs, byte-identical."""

    def test_min_version_macros(self) -> None:
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "module MinVer where\n"
            "#if MIN_VERSION_base(4,18,0)\n"
            "new_enough = 1\n"
            "#else\n"
            "new_enough = 0\n"
            "#endif\n"
            "#if MIN_VERSION_base(4,20,0)\n"
            "too_new = 1\n"
            "#else\n"
            "not_yet = 1\n"
            "#endif\n"
            "#if MIN_VERSION_base(0,0,0)\n"
            "zero_true = 1\n"
            "#else\n"
            "zero_false = 0\n"
            "#endif\n"
            "version_sum = MIN_VERSION_base(4,18,0)\n",
            args=["-D", MINVER_DEF],
            rel="minver_pos.hs",
        )
        self.assertIn(b"new_enough = 1", out)
        # Any nonzero expansion is truthy; only (0,0,0) selects #else.
        self.assertIn(b"too_new = 1", out)
        self.assertIn(b"zero_false = 0", out)

    def test_if_elif_ifdef_ifndef_battery(self) -> None:
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "#define LEVEL 2\n"
            "#if LEVEL == 2\n"
            "v2 = 1\n"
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
            "#endif\n",
            rel="cond_battery.hs",
        )
        self.assertIn(b"v2 = 1", out)
        self.assertIn(b"has_level = 1", out)
        self.assertIn(b"both = 1", out)

    def test_token_pasting_and_stringification_verbatim(self) -> None:
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "#define PASTE(a,b) a ## b\n"
            "#define STR(x) #x\n"
            "r1 = PASTE(foo,bar)\n"
            "r2 = STR(hello)\n",
            rel="paste_pos.hs",
        )
        # Traditional mode pastes/stringizes nothing: both stay verbatim.
        self.assertIn(b"r1 = foo ## bar", out)
        self.assertIn(b"r2 = #hello", out)

    def test_line_directives_and_counters(self) -> None:
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            "before = __LINE__\n"
            "#line 100 \"relined.hs\"\n"
            "relined = __LINE__\n"
            "refile = __FILE__\n"
            "# 200 \"marked.hs\"\n"
            "marked = 1\n",
            rel="linemarker_pos.hs",
        )
        self.assertIn(b"before = 2", out)
        self.assertIn(b"relined = 100", out)
        self.assertIn(b'refile = "relined.hs"', out)
        self.assertIn(b"marked = 1", out)

    def test_nested_include_with_pragma_once(self) -> None:
        _write(self.work, "pos_leaf.h", "leaf_val = 1\n")
        _write(
            self.work, "pos_mid.h",
            '#include "pos_leaf.h"\nmid_val = 1\n',
        )
        _write(
            self.work, "pos_once.h", "#pragma once\nonce_val = 1\n",
        )
        out = self.parity_case(
            "{-# LANGUAGE CPP #-}\n"
            '#include "pos_mid.h"\n'
            '#include "pos_once.h"\n'
            '#include "pos_once.h"\n'
            '#import "pos_mid.h"\n'
            "after_includes = 1\n",
            rel="nested_pos.hs",
        )
        self.assertIn(b"leaf_val = 1", out)
        self.assertIn(b"mid_val = 1", out)
        self.assertIn(b"after_includes = 1", out)

    def test_zero_tmp_in_memory(self) -> None:
        """Native preprocessing needs no temp files and no subprocesses."""
        src = NATIVE_HS_CPP.read_text(encoding="utf-8")
        for forbidden in FORBIDDEN_IMPORTS:
            self.assertNotIn(forbidden, src)
        scratch = self.work / "notmp-corpus"
        if scratch.exists():
            shutil.rmtree(scratch)
        shutil.copytree(CORPUS_DIR, scratch)
        workdir = self.work / "notmp-work"
        proc = subprocess.run(
            [str(self.checker), str(scratch), str(workdir)],
            capture_output=True, text=True, timeout=600,
            env={**os.environ, "TMPDIR": "/nonexistent-tmpdir-zz"},
        )
        self.assertEqual(
            proc.returncode, 0,
            msg=(proc.stdout + proc.stderr)[-2000:],
        )
        self.assertIn("0 failed", proc.stdout + proc.stderr)


class NegativeTriadTest(OracleHarness):
    """Negative (-) leg: malformed inputs both sides must refuse."""

    def test_cyclic_include_refused(self) -> None:
        _write(self.work, "cyc_a.h", '#include "cyc_b.h"\na = 1\n')
        _write(self.work, "cyc_b.h", '#include "cyc_a.h"\nb = 1\n')
        self.neg_case(
            '{-# LANGUAGE CPP #-}\n#include "cyc_a.h"\nx = 1\n',
            rel="neg_cycle_inline.hs",
        )

    def test_error_directive_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n#error deliberate refusal probe\nx = 1\n",
            rel="neg_error_inline.hs",
        )

    def test_unterminated_if_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n#define FOO 1\n#ifdef FOO\nx = 1\n",
            rel="neg_unclosed_inline.hs",
        )

    def test_division_by_zero_in_if_refused(self) -> None:
        self.neg_case(
            "{-# LANGUAGE CPP #-}\n#if 1 / 0\nx = 1\n#else\nx = 0\n#endif\n",
            rel="neg_divzero_inline.hs",
        )

    def test_missing_include_refused(self) -> None:
        self.neg_case(
            '{-# LANGUAGE CPP #-}\n#include "does-not-exist-zz.h"\nx = 1\n',
            rel="neg_missing_inline.hs",
        )


class LiveOracleTest(unittest.TestCase):
    """End-to-end: the shipped checker passes and the report is green."""

    def test_full_oracle_green_and_report(self) -> None:
        with tempfile.TemporaryDirectory(prefix="pkgcas-cpp-live-") as tmp:
            work = Path(tmp) / "work"
            # Build a fresh strict binary here for a self-contained live
            # leg (the class-scoped checkers belong to other test classes).
            ghc = shutil.which("ghc")
            self.assertIsNotNone(ghc, "ghc not on PATH")
            checker = Path(tmp) / "HsCppCheck-live"
            build = subprocess.run(
                [
                    ghc, "-O1", "-Wall", "-Werror", "-Wcompat",
                    "-Wincomplete-uni-patterns",
                    "-Wincomplete-record-updates", "-Widentities",
                    "-Wredundant-constraints", "-Wmissing-export-lists",
                    "--make", str(FRONTEND_TOOLS / "HsCppCheck.hs"),
                    "-i" + str(FRONTEND_TOOLS), "-o", str(checker),
                ],
                capture_output=True, text=True, timeout=600,
            )
            self.assertEqual(
                build.returncode, 0,
                msg=build.stderr[-3000:],
            )
            proc = subprocess.run(
                [str(checker), str(CORPUS_DIR), str(work)],
                capture_output=True, text=True, timeout=600,
            )
            self.assertEqual(
                proc.returncode, 0,
                msg=(proc.stdout + proc.stderr)[-2000:],
            )
            self.assertIn("0 failed", proc.stdout)
        self.assertTrue(REPORT_PATH.is_file(), msg=str(REPORT_PATH))
        payload = json.loads(REPORT_PATH.read_text(encoding="utf-8"))
        summary = payload["summary"]
        self.assertEqual(summary["failed"], 0, msg=json.dumps(payload)[:2000])
        self.assertEqual(payload["mismatch_count"], 0)
        self.assertEqual(payload["parity_rate"], 1.0)
        self.assertGreaterEqual(summary["total"], 21)
        self.assertEqual(summary["passed"], summary["total"])
        self.assertIn(payload["tool"], ("clang", "cpp"))
        self.assertTrue(0 <= payload["padding"] <= 64)
        ids = [case["id"] for case in payload["cases"]]
        for required in (
            "paste.hs", "linemarker.hs", "condelif.hs", "basic.hs",
            "neg-cycle.hs", "neg-error-directive.hs",
            "neg-unterminated-if.hs", "neg-divzero-if.hs",
        ):
            self.assertIn(required, ids)
        for case in payload["cases"]:
            self.assertEqual(case["status"], "pass", msg=case["id"])
        modules = [m["module"] for m in payload["real_modules"]]
        self.assertGreaterEqual(len(modules), 5)
        for module in payload["real_modules"]:
            self.assertEqual(module["status"], "pass", msg=module["module"])


if __name__ == "__main__":
    unittest.main()
