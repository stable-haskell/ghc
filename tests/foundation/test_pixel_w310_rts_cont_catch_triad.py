# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w310-07): RTS continuation/catch/prompt frames.

Regression: RaiseResume/ReEnter/CaptureFrame/UnderflowFrame.run ignored the
stage label (corrupt stages returned RAISE/ENTER/RETURN, CaptureFrame popped
a live frame, UnderflowFrame consumed the segment link); CatchFrame normal
pops (popFromReturnPoint, popCompiledLazy2/WideInline) discarded the packed
word unread, leaking a folded nested mask past the catch region.
Positive (+): label-0 paths, folded-mask restore to the pre-catch mask,
non-folded pops leaving the mask untouched, distinct PromptTag identity,
missing-prompt control0 raising NoMatchingContinuationPrompt.
Negative (-): bad labels FAULT with zero stack mutation, null tag/payload/
capture/action/handler fail closed, null raise fiber throws.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "ContinuationCatchW310Check.java"
REG = ("reg-raisebadlabel-faults", "reg-reenterbadlabel-faults",
       "reg-capturebadlabel-faults-nopop", "reg-underflowbadlabel-faults-nopop",
       "reg-popreturn-fold-restores", "reg-popinline2-fold-restores",
       "reg-popinlinewide-fold-restores")
POS = ("pos-raise-arms", "pos-raiselabel0-raises", "pos-reenterlabel0-enter",
       "pos-capture-push", "pos-capturelabel0-return", "pos-underflow-spilled",
       "pos-underflowlabel0-return", "pos-continue-badlabel-faults",
       "pos-continue-label0-return", "pos-fold-push", "pos-fold2-push",
       "pos-foldwide-push", "pos-nofold-push", "pos-nofold-mask-untouched",
       "pos-fold-encode", "pos-tag-identity-distinct",
       "pos-control0-missing-prompt-raises")
NEG = ("neg-raise-unarmed-faults", "neg-fold-unmasked-ignored",
       "neg-prompt-null-tag-faults", "neg-raise-null-payload-faults",
       "neg-raise-null-fiber-throws", "neg-control0-null-tag-faults",
       "neg-resume-null-capture-faults", "neg-resume-null-action-faults",
       "neg-control0-null-handler-faults")
def _run(cp):
  java = shutil.which("java")
  env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "-Xmx512m", "-cp", cp,
    "ghcjvm.rts.ContinuationCatchW310Check"],
    cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)
class W310RtsContCatchTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "CatchFrame.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_positive(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("w310-cont-catch PASS", self.out.stdout)
    for leg in POS + REG: self.assertIn(f"ok {leg}", self.out.stdout)
  def test_negative(self):
    for leg in NEG: self.assertIn(f"ok {leg}", self.out.stdout)
  def test_regression_sources(self):
    for name, sigs in (("RaiseResume.java", ("failBadLabel", "label != 0")),
                       ("ReEnter.java", ("failBadLabel", "label != 0")),
                       ("CaptureFrame.java", ("failBadLabel", "label != 0")),
                       ("UnderflowFrame.java", ("failBadLabel", "label != 0")),
                       ("CatchFrame.java", ("NESTED_MASK_ACTIVE_BIT",))):
      src = (SRC / name).read_text(encoding="utf-8")
      for sig in sigs: self.assertIn(sig, src, name)
if __name__ == "__main__": unittest.main()
