# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w308 slot 06): RTS linker/condy bootstrap refusals.

Regression: empty LinkerCondy coordinates ran the demand hook before
refusing; null/empty ImportBootstrap invocation names linked a fallback
site; Loader null name/prefix/bytes escaped as bare NPEs instead of the
typed Rejected (exit-5) contract and a null loadCompanions prefix was a
silent no-op; PrePruneValidate crashed on a null snapshot/argv, let a
duplicate --jar silently rebind the attested jar, and forged
{"sha256":"null"} attestation JSON. Fix: refuse every malformed leg
fail-closed with the existing typed diagnostics (BootstrapMethodError /
REFUSED IllegalArgumentException / Loader.Rejected / EXIT_LOAD /
EXIT_USAGE), and pin Loader condy static args to CONSTANT_String (the
exact descriptor's parameters; an Integer could never bind).
Positive legs keep settled-immutable resolution, the import mutable
fallback, garbage-bytes Rejected, missing-entry EXIT_LINK, and valid
attestation JSON working. Check legs live in
LinkerBootstrapW308Check.java (run in-process, no fixtures/network).
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "LinkerBootstrapW308Check.java"
JAVA_FALLBACK = "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
POS_LEGS = ("pos-condy-resolve", "pos-import-fallback-site",
            "pos-loader-garbage-rejected", "pos-prune-noentry-link",
            "pos-prune-attest-valid")
REG_LEGS = ("reg-condy-empty-symbol-refused-no-hook", "reg-condy-empty-name-refused",
            "reg-import-null-name-refused", "reg-import-unboxed-empty-name-refused",
            "reg-loader-verify-null-name-rejected", "reg-loader-load-null-prefix-rejected",
            "reg-loader-companions-null-rejected", "reg-prune-null-snapshot-load",
            "reg-prune-dup-jar-usage", "reg-prune-null-argv-usage")
NEG_LEGS = ("neg-condy-null-type-refused", "neg-condy-wrong-type-refused",
            "neg-import-register-empty-refused", "neg-import-null-type-refused",
            "neg-import-empty-symbol-refused", "neg-loader-ctor-null-map-refused",
            "neg-loader-ctor-null-bytes-refused", "neg-loader-check-null-bytes-rejected",
            "neg-attest-null-sha-refused", "neg-attest-empty-sha-refused",
            "neg-attest-null-path-refused")
class W308RtsLinkerBootTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "Loader.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory()
    cls.check_dir = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES],
                                 cache_root=Path(cls._tmp.name) / "cache")
  @classmethod
  def tearDownClass(cls):
    cls._tmp.cleanup()
  def _probe(self) -> subprocess.CompletedProcess:
    java = shutil.which("java") or JAVA_FALLBACK
    env = dict(os.environ)
    env.pop("GHCRTS", None)
    env.pop("JAVA_TOOL_OPTIONS", None)
    cp = f"{self.check_dir}{os.pathsep}{RTS_CLASSES}"
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp,
         "ghcjvm.rts.LinkerBootstrapW308Check"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
  def test_positive_and_regression_legs(self):
    p = self._probe()
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("w308-probe PASS", p.stdout)
    for leg in POS_LEGS + REG_LEGS:
      self.assertIn(f"ok {leg}", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    for leg in NEG_LEGS:
      self.assertIn(f"ok {leg}", p.stdout)
    self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
  unittest.main()
