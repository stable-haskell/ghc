#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w302-04): RTS Unicode/locale/iconv cluster.

Regression (unicode001): CharPredTables lacked isUpperCase/isLowerCase/
isPrint/isControl/isSymbol/isPunctuation/generalCategory entirely and
its JDK-Character categories stop at an older UCD than GHC 9.14's
Unicode 17.0.0, so 4,804 codepoints (new scripts/letters/symbols)
misclassified. Regression (encoding004): IconvOps refused CP936/CP1251
and mapped //ROUNDTRIP to plain STRICT, so DBCS/SBCS TextEncodings and
arbitrary mutant bytes could not roundtrip. Regression (T4006):
locale/handle decoding rejected every non-UTF-8 codeset name.
+: exact unicode001 table, Unicode-17 corrections, CP1251/CP936
decode+encode, //ROUNDTRIP mutant identity, Cyrillic UTF-8 argv bytes.
-: strict CP936/CP1251 refusals, truncated DBCS, unmappable ROUNDTRIP
encode, non-UTF-8 locale codeset, surrogate/out-of-range guards.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "UnicodeIconvW302Check.java"
LEGS = ("u001-", "u17-0295", "u17-A7CE", "u17-A7CF", "u17-A7F1", "u17-16EA0",
        "u17-323B0", "u17-11DE0", "u17-20C1", "u17-1ACF", "u17-10ED0",
        "u17-1CEF0", "scalar-guards", "gc-symbols", "canon-cp",
        "mode-roundtrip", "cp1251-decode", "cp1251-encode", "cp936-decode",
        "cp936-encode", "cp936-roundtrip-mutant", "cp1251-roundtrip-undef",
        "t4006-utf8", "locale-utf8", "locale-addr", "utf8-valid")
FAILS = ("FAIL u001-", "FAIL u17-", "FAIL scalar", "FAIL canon", "FAIL mode",
         "FAIL cp1251", "FAIL cp936", "FAIL t4006", "FAIL locale", "FAIL utf8")


class W302UnicodeIconvTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "IconvOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    cls.check_dir = cached_javac([CHECK], classpath=[RTS],
                                 cache_root=work / "cache")
    java = shutil.which("java")
    env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
    env.pop("JAVA_TOOL_OPTIONS", None)
    cls.out = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp",
         f"{cls.check_dir}{os.pathsep}{RTS}", "ghcjvm.rts.UnicodeIconvW302Check"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)

  @classmethod
  def tearDownClass(cls):
    cls._tmp.cleanup()

  def test_positive(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("PASS UnicodeIconvW302Check", self.out.stdout)
    for leg in LEGS:
      self.assertNotIn("FAIL " + leg, self.out.stdout, leg)

  def test_negative(self):
    # Refusal legs pass silently inside the check; a broken refusal would
    # surface as a FAIL line or nonzero exit, both already asserted, and
    # the throwaway run must have printed no FAIL at all.
    for bad in FAILS:
      self.assertNotIn(bad, self.out.stdout)

  def test_regression_sources(self):
    charpred = (SRC / "CharPredTables.java").read_text(encoding="utf-8")
    for sig in ("U17_LO", "isUpperCase", "isLowerCase", "isPrint",
                "isControl", "isSymbol", "isPunctuation", "generalCategory"):
      self.assertIn(sig, charpred, sig)
    iconv = (SRC / "IconvOps.java").read_text(encoding="utf-8")
    for sig in ('"CP936"', '"CP1251"', "ROUNDTRIP", "decodeCp936",
                "decodeCp1251", "roundtripByte"):
      self.assertIn(sig, iconv, sig)
    locale = (SRC / "DeviceLocale.java").read_text(encoding="utf-8")
    self.assertIn("CP936", locale)


if __name__ == "__main__":
  unittest.main()
