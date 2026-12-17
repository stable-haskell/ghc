# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w312 slot-08): RTS stack-decode/raise/prompt cluster.

Regression: ContinueResume.info(label) silently returned the stage-0 frame
for any label (run() faults on the same labels); and
StackDecodeBitmapPool.getLargeBitmap published fiber.r[0] before a short
w bank threw a raw ArrayIndexOutOfBoundsException, polluting the r bank.
Invalid StackDecodeCursor.at tokens stay representable by design and the
facade resolve gate refuses them typed (pinned negative).
Positive (+): info(0)/run(0), valid cursor at/top, facade fields, the exact
64-slot large-bitmap image and span, StackCapture segment extents over a
matching PromptTag, RaiseOps raise, and a clean Bco recheck with the bitmap
copied against caller mutation.
Negative (-): info(1)/info(-1) and run(7) refuse; cursor at(-1/overflow/null)
refuse; short-bank large-bitmap faults typed with r[0] unsullied; bad/null
carriers and mid-frame offsets fault; wrong/null prompt tags refuse; raise
null payload faults and null fiber throws; a shrunk BCO ptr table refuses.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StackRaisePromptW312Check.java"
REG = ("reg-continue-info-label1-refused", "reg-continue-info-label-neg-refused",
       "reg-large-shortbank-typed-fault", "reg-large-shortbank-r-unsullied")
POS = ("pos-continue-info0", "pos-continue-run0-returns", "pos-cursor-at0",
       "pos-cursor-top", "pos-facade-fields", "pos-cursor-carrier-equal-fields",
       "pos-large64-size", "pos-large64-words", "pos-large64-span",
       "pos-prompttag-distinct", "pos-capture-segment", "pos-capture-format",
       "pos-raise", "pos-bco-recheck-clean", "pos-bco-bitmap-copied")
NEG = ("neg-continue-run7-faults", "neg-cursor-at-negative-refused",
       "neg-cursor-at-overflow-refused", "neg-cursor-at-null-refused",
       "neg-facade-bad-carrier",
       "neg-facade-null-carrier", "neg-facade-midframe-offset",
       "neg-capture-wrong-tag", "neg-capture-null-tag",
       "neg-raise-null-payload-faults", "neg-raise-null-fiber-throws",
       "neg-bco-shrink-refused")


def _env():
  env = dict(os.environ)
  env.pop("GHCRTS", None)
  env.pop("JAVA_TOOL_OPTIONS", None)
  return env


class W312RtsStackRaiseTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "StackDecodeCursor.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory()
    work = Path(cls._tmp.name)
    cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    java = shutil.which("java") or "java"
    cls.out = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
         "-cp", f"{cls.probe_dir}{os.pathsep}{RTS}",
         "ghcjvm.rts.StackRaisePromptW312Check"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=_env())

  @classmethod
  def tearDownClass(cls):
    cls._tmp.cleanup()

  def test_regression(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("w312-stack-raise-prompt PASS", self.out.stdout)
    for leg in REG:
      self.assertIn(f"ok {leg}", self.out.stdout)

  def test_positive(self):
    for leg in POS:
      self.assertIn(f"ok {leg}", self.out.stdout)

  def test_negative(self):
    for leg in NEG:
      self.assertIn(f"ok {leg}", self.out.stdout)

  def test_regression_sources(self):
    cursor = (SRC / "StackDecodeCursor.java").read_text(encoding="utf-8")
    cont = (SRC / "ContinueResume.java").read_text(encoding="utf-8")
    pool = (SRC / "StackDecodeBitmapPool.java").read_text(encoding="utf-8")
    self.assertIn("cursor.segmentIndex < cursor.snapshot.segmentCount()", cursor)
    self.assertIn("throw refuseLabel(label)", cont)
    self.assertIn("throw failShortBanks()", pool)
    self.assertIn("result banks too short", pool)


if __name__ == "__main__":
  unittest.main()
