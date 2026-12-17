# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w305-05): RTS CAF lifecycle (INV-RTS-003), Apply,
ReEnter parity. Regression: malformed PAPs (captured lanes short of the
function's physical lanes) silently mis-entered on every generic saturating
apply (void/word/ref/RR) and the ApplyFrame shortcut; applyRefVoid /
applyWordVoid pushed the marker void frame before validating the target,
leaking depth +1 at FAULT; Queue2VoidApply reported the non-function
message for a multi-void call with an invalid target, masking the count
contract; CafBootstrap discarded the owning unit, so a second unit's site
sealed to the first unit's CAF cell; CafRegistry reset during a link stage
left staged cells visible. Fix: exact-lane shape proof in Apply (PIC
fallbacks never cache a faulted shape), validate-before-push in the
void-pair applies, count-contract-first ordering in Queue2VoidApply,
per-generation key->unit binding refusal in CafBootstrap, and reset
aborts the caller's link stage. Positive legs keep well-formed
saturation, drain, extension, and same-unit CAF sharing byte-identical;
negative legs fault fail-closed with zero stack mutation.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "CafApplyW305Check.java"
REGRESSION = (
  "reg-caf-cross-unit-alias-refused", "reg-registry-reset-aborts-stage",
  "reg-malformed-void-faults", "reg-malformed-word-faults",
  "reg-malformed-ref-faults", "reg-malformed-rr-faults",
  "reg-refvoid-null-no-frame-leak", "reg-wordvoid-null-no-frame-leak",
  "reg-refvoid-malformed-no-push", "reg-queue2-count-before-target",
)
POSITIVE = (
  "pos-caf-same-unit-sealed", "pos-caf-second-site-same-unit",
  "pos-caf-unit-rebind-after-reset", "pos-registry-stage-commit",
  "pos-queue2-single-void", "pos-wellformed-void-saturates",
  "pos-undersaturated-extension", "pos-drain-saturates",
  "pos-refvoid-saturates",
)
NEGATIVE = (
  "neg-caf-alias-no-site", "neg-frame-push", "neg-malformed-applyframe-void",
  "neg-malformed-drain-no-pop", "neg-formal0-word-faults",
  "neg-queue2-multi-void", "neg-queue2-zero-void", "neg-queue2-null-target",
)
def _run(cp: str, cls: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run(
      [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, cls],
      cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W305RtsCafApplyTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "Apply.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory()
    cls.check_dir = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES],
                                  cache_root=Path(cls._tmp.name) / "cache")
  @classmethod
  def tearDownClass(cls):
    cls._tmp.cleanup()
  def _probe(self) -> subprocess.CompletedProcess:
    return _run(f"{self.check_dir}{os.pathsep}{RTS_CLASSES}", "ghcjvm.rts.CafApplyW305Check")
  def test_positive_and_regression_shapes(self):
    p = self._probe()
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("w305-caf-apply PASS", p.stdout)
    for leg in REGRESSION + POSITIVE[:3]:
      self.assertIn(f"ok {leg}", p.stdout)
  def test_positive_paths_unchanged(self):
    p = self._probe()
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    for leg in POSITIVE:
      self.assertIn(f"ok {leg}", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    for leg in NEGATIVE:
      self.assertIn(f"ok {leg}", p.stdout)
    self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
  unittest.main()
