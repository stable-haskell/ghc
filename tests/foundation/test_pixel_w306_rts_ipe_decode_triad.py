# SPDX-License-Identifier: Apache-2.0
"""Pixel W306 JVM RTS IPE lookup + stack-decode triad (INV-QUAL-007).

Owned Java check: ``ghcjvm.rts.IpeStackDecodeW306Check`` over the built RTS.
Upstream anchors: ``rts/ipe/T24005``, ``rts/decodeMyStack``,
``libraries/ghc-heap/tests/stack_underflow``, ``T21622``.

Defects fixed in ``IpeOps.lookup`` hit path (miss legs unchanged): (1) a
read-only hit buffer escaped as a raw FFM ``IllegalArgumentException`` from
the first store — outside ``WhereFromOps.lookupAndFill``'s catch set; now a
pre-write gate refuses with ``IllegalStateException`` (misses still return
``false`` unvalidated). (2) A record overlapping a lifted StablePtr cell
refused only inside ``installPointerCells``, after word writes clobbered the
lifted bytes; now a pre-write full-range overlap gate refuses with the
buffer byte-identical and the carrier loadable.

Triad: regression = gate-excision syntheses fail predicates and the check
goes red over a pre-fix overlay; positive (+) = normal/disjoint-lifted hits,
facade underflow/bottom walk, exact 58/59 bitmap words; negative (-) =
read-only hit, exact/partial lifted overlaps, mid-frame fault unsullied.
"""

from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402

IPEOPS = ROOT / "jvm/rts/src/ghcjvm/rts/IpeOps.java"
CHECK_SRC = ROOT / "jvm/rts/test/ghcjvm/rts/IpeStackDecodeW306Check.java"
RTS = ROOT / ".build/jvm/rts"
JAVA = str(Path(resolve_javac()).with_name("java"))
ENV = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
RO_GATE = "if (out.segment().isReadOnly())"
LIFT_GATE = "refuseLiftedOverlap(out, base, end);"


def _predicate(source: str) -> bool:
    return RO_GATE in source and LIFT_GATE in source and "refuseOutReadOnly" in source


def _pre_fix(source: str) -> str:
    """Excise both pre-write gates, replaying the pre-fix hit path."""
    replay = source
    for gate in (
        "    if (out.segment().isReadOnly()) {\n"
        "      // See Note [IPE Lookup Cold-Refusal Outlining].\n"
        "      throw refuseOutReadOnly();\n"
        "    }\n",
        "    refuseLiftedOverlap(out, base, end);\n",
    ):
        if gate not in replay:
            raise AssertionError("gate span changed; update synthesis replay")
        replay = replay.replace(gate, "", 1)
    if _predicate(replay):
        raise AssertionError("synthesis replay still passes predicate")
    return replay


def _run(classpath: str) -> subprocess.CompletedProcess:
    cmd = [JAVA, "-Xmx1g", "-Xverify:all", "-cp", classpath, "ghcjvm.rts.IpeStackDecodeW306Check"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=600, env=ENV)


class PixelW306RtsIpeDecodeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not RTS.is_dir():
            raise unittest.SkipTest("missing RTS build (run make rts-build-fast)")
        cls.src = IPEOPS.read_text(encoding="utf-8")
        cls.check_classes = cached_javac([CHECK_SRC], classpath=[RTS])

    def test_regression_predicates(self):
        self.assertFalse(_predicate(_pre_fix(self.src)))
        self.assertTrue(_predicate(self.src))
        # Gates run before the first word write on the hit path.
        self.assertLess(self.src.index(RO_GATE), self.src.index("writeHitImage(out, base, end"))
        self.assertLess(self.src.index(LIFT_GATE), self.src.index("writeHitImage(out, base, end"))

    def test_regression_runtime_red_over_overlay(self):
        with tempfile.TemporaryDirectory(prefix="w306-") as tmp:
            overlay = Path(tmp) / "ghcjvm/rts"
            overlay.mkdir(parents=True)
            (overlay / "IpeOps.java").write_text(_pre_fix(self.src), encoding="utf-8")
            overlay_classes = cached_javac([overlay / "IpeOps.java"], classpath=[RTS])
            red = _run(os.pathsep.join([str(self.check_classes), str(overlay_classes), str(RTS)]))
        self.assertNotEqual(red.returncode, 0, red.stdout + red.stderr)
        self.assertIn("neg-readonly-hit-refuses", red.stdout + red.stderr)

    def test_positive_legs(self):
        proc = _run(os.pathsep.join([str(self.check_classes), str(RTS)]))
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for leg in ("ok pos-hit", "ok neg-readonly-miss-false",
                    "ok pos-lifted-adjacent-hit", "ok pos-lifted-adjacent-intact",
                    "ok pos-decode-advance-underflow", "ok pos-decode-advance-bottom",
                    "ok pos-decode-small58", "ok pos-decode-large59",
                    "IpeStackDecodeW306Check:"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout)

    def test_negative_legs(self):
        proc = _run(os.pathsep.join([str(self.check_classes), str(RTS)]))
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for leg in ("ok neg-readonly-hit-refuses", "ok neg-readonly-names-cause",
                    "ok neg-lifted-exact-refuses", "ok neg-lifted-exact-buffer-identical",
                    "ok neg-lifted-partial-head-buffer-identical",
                    "ok neg-lifted-partial-tail-buffer-identical",
                    "ok neg-lifted-exact-lifted-intact",
                    "ok neg-decode-mid-frame-advance",
                    "ok neg-decode-fault-banks-unsullied", "ok neg-decode-negative-offset"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout)

    def test_hygiene(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        names = ["IpeOps", "IpeRegistry", "StackDecodeBitmapPool",
                 "StackDecodeCursor", "StackDecodeFacade",
                 "StackDecodeSmallBitmap", "StackDecodeWalk"]
        allowed = {"jvm/rts/src/ghcjvm/rts/%s.java" % n for n in names}
        allowed |= {"jvm/rts/test/ghcjvm/rts/IpeStackDecodeW306Check.java",
                    "tests/foundation/test_pixel_w306_rts_ipe_decode_triad.py"}
        proc = subprocess.run(["git", "status", "--short", "-uno"], cwd=str(ROOT),
                              capture_output=True, text=True, timeout=60, env=ENV)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for line in proc.stdout.splitlines():
            path = line.strip().split()[-1].strip('"')
            self.assertIn(path, allowed, "lane w306 owns only its files: " + line)


if __name__ == "__main__":
    unittest.main()
