#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: adapter drops ``-static`` / ``-fPIC`` (w289-p02).

Live Pixel job-1857/1859 rows ``th:T10697_source`` / ``T15815`` /
``T15843`` (``config.ghc_th_way_flags="-static"``) and ``th:T25252``
(``-fPIC``) died rc=2 ``unsupported compiler flag ...; not dropped or
translated`` although the oracle passes them. Both are exact GHC
``NoArg`` native-linkage selectors (``Session.hs`` ``"static"`` /
``"fPIC"``) with no JVM lane: bytecode is position-independent by
construction and JAR packaging bundles RTS classes unconditionally,
so the adapter now drops the two exact spellings cleanly (never
forwarded, never refused). The ``T25252`` ``.c`` companion still
refuses on its own C lane. Neighbours stay fail-closed.

Triad map:
* regression: the two live argv shapes refuse rc=2 pre-fix;
* positive (+): exact drops preserve order/repeats of survivors on
  ``-c`` and link profiles, and a ``cached_javac``-built Java probe
  applying the same exact-match drop agrees token for token;
* negative (-): ``-fpic`` / ``-fno-PIC`` / ``-dynamic`` / ``=`` payloads
  / ``-fasm`` keep refusing (no polarity or namespace escape).
"""
from __future__ import annotations

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
sys.path.insert(0, str(Path(__file__).resolve().parent))

import ghc_testsuite_compiler_adapter as adapter
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac

JAVA_PROBE = """
public final class DropProbe {
    public static void main(String[] args) {
        java.util.List<String> kept = new java.util.ArrayList<>();
        for (String a : args) {
            if (!a.equals("-static") && !a.equals("-fPIC")) kept.add(a);
        }
        System.out.println(String.join(" ", kept));
    }
}
"""


class RegressionTest(unittest.TestCase):
    def test_regression_live_th_way_static_refused_pre_fix(self):
        argv = ["--make", "-v0", "-static", "-o", "prog", "T10697_source.hs"]
        self.assertEqual(adapter.compile_arguments(argv),
                         ["-O0", "-v0", "-o", "prog", "T10697_source.hs"])

    def test_regression_fpic_refused_pre_fix(self):
        self.assertEqual(adapter.compile_arguments(["-c", "M.hs", "-fPIC"]),
                         ["-O0", "-c", "M.hs"])


class PositiveTest(unittest.TestCase):
    def test_positive_exact_drops_preserve_order_and_repeats(self):
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-static", "-O1", "-fPIC", "-static", "-v0"]),
            ["-c", "M.hs", "-O1", "-v0"])
        self.assertEqual(
            adapter.compile_arguments(["M.hs", "-o", "prog", "-static", "-fPIC"]),
            ["-O0", "M.hs", "-o", "prog"])

    def test_positive_java_probe_agrees_via_cached_javac(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "DropProbe.java"
            src.write_text(JAVA_PROBE, encoding="utf-8")
            classes = cached_javac([src])
            java = str(Path(resolve_javac()).with_name("java"))
            argv = ["-c", "M.hs", "-static", "-fPIC", "-v0"]
            proc = subprocess.run([java, "-cp", str(classes), "DropProbe", *argv],
                                  capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), "-c M.hs -v0")
        self.assertEqual(adapter.compile_arguments(argv), ["-O0", *proc.stdout.split()])


class NegativeTest(unittest.TestCase):
    def test_negative_neighbours_keep_refusing(self):
        for flag in ("-fpic", "-fno-PIC", "-dynamic", "-static=yes",
                     "-fPIC=1", "-fasm", "-pie"):
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-c", "M.hs", flag])

    def test_negative_no_banned_slow_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
