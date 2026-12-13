#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Archive-proven bare foreign globals inside nested locals, combined jar.

Regression (cold173): ``probe_sat`` (the do-continuation local in
``Main.probe``) referenced ``isCurrentThreadBound`` only as a bare
value passed to ``>>=`` -- never as a callee. Planning admits such a
bare value only when the archive function table proves it
(``baiFuns``); the ordinary 207-module ``boot.jar`` has no
``GHC.Internal.Conc.Bound`` at all, so there was no import row and
the capture classifier refused it as unknown. No codegen change
repairs absent archive coverage (``importRowWith`` still demands
the archive row): this fixture instead requires the combined
production boot jar from ``GHC_JVM_PRODUCTION_BOOT_JAR`` (bound133
preflight on the installed jar), which does carry the
``GHC.Internal.Conc.Bound.isCurrentThreadBound`` function row, so
the bare value becomes a proven global with no unknown-import
diagnostic. Unproven names still fail closed; locals still win.

Positive (+): a let-bound local helper (not do-notation ``sat``)
capturing the same bare global as a callback runs fresh bound.

Negative (-): a let-bound local shadowing the imported name keeps
its lexical identity; a bare reference to a name no archive proves
refuses the compile leaving no jar; and an incomplete boot jar
refuses both at the zipfile preflight and, when the ordinary 207
jar is injected via ``G37_BOOT_JAR``, in the installed compiler
through its ``--boot-jar`` path, naming Bound.
"""
import os
import zipfile
from tests.foundation.test_goal0037_production_bound133_triad import (
    BOUND_MODULE,
    BOUND_NAME,
    BOUND_STEM,
    HEADER,
    REGRESSION,
    BoundHelpers,
    require_bound_boot_jar,
)
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

POSITIVE = HEADER + """probe :: Cb
probe x = do
  let helper y = do
        bound <- isCurrentThreadBound
        return (y * 10 + if bound then 100 else 0)
  helper x
main :: IO ()
main = do
  fp <- wrap_cb probe
  mask_ $ do
    r <- dyn_cb fp 4
    print r
    getMaskingState >>= print
"""
SHADOW = HEADER + """probe :: Cb
probe x = do
  let isCurrentThreadBound = return False
      helper y = do
        bound <- isCurrentThreadBound
        return (y * 10 + if bound then 100 else 0)
  helper x
main :: IO ()
main = do
  fp <- wrap_cb probe
  mask_ $ do
    r <- dyn_cb fp 4
    print r
    getMaskingState >>= print
"""
HOSTILE = HEADER.replace(
    "import Control.Concurrent (isCurrentThreadBound)",
    "import GHC.Internal.Conc.Bound (isCurrentThreadBound, noSuchBound175)",
) + """probe :: Cb
probe x = do
  let helper _ = noSuchBound175 >>= \\bound -> return (if bound then 1 else 0)
  helper x
main :: IO ()
main = do
  fp <- wrap_cb probe
  r <- dyn_cb fp 4
  print r
"""


class BoundCap175TriadTest(BoundHelpers, InstalledCompilerFixture):
    def test_regression_probe_sat_bare_global_capture(self):
        # Exact cold173 program: 4*10 + Unmasked(0) + bound(100) = 140.
        self.assertEqual(self.app("cap175-regression", REGRESSION),
                         b"140\nMaskedInterruptible\n")

    def test_positive_let_bound_local_helper_bare_global(self):
        self.assertEqual(self.app("cap175-positive", POSITIVE),
                         b"140\nMaskedInterruptible\n")

    def test_negative_shadowed_local_keeps_lexical_identity(self):
        # Shadow returns False: 4*10 + 0 = 40, never the global's 140.
        self.assertEqual(self.app("cap175-shadow", SHADOW),
                         b"40\nMaskedInterruptible\n")

    def test_negative_unproven_bare_global_refused_no_jar(self):
        res = self.refused("cap175-hostile", HOSTILE,
                           self.libexec / "boot.jar")
        self.assertIn(b"noSuchBound175", res.stderr)

    def test_negative_preflight_refuses_boot_jar_missing_bound(self):
        plain = self.cwd / "no-bound.jar"
        with zipfile.ZipFile(plain, "w") as z:
            z.writestr("hs/main/Main.class", b"x")
        norow = self.cwd / "bound-no-row.jar"
        with zipfile.ZipFile(norow, "w") as z:
            z.writestr(BOUND_STEM + ".class", b"x")
            z.writestr(BOUND_STEM + ".link.json", '{"bindings": []}')
        for tag, jar in (("missing-class", plain), ("missing-row", norow)):
            with self.subTest(tag=tag), \
                    self.assertRaises(AssertionError) as cm:
                require_bound_boot_jar(jar)
            self.assertIn(BOUND_MODULE, str(cm.exception))

    def test_negative_ordinary_boot_only_refuses_when_bound_missing(self):
        # Ordinary original 207 jar injected via G37_BOOT_JAR: the
        # installed compiler itself refuses through --boot-jar, as
        # actually seen, naming Bound and leaving no jar.
        ordinary = os.environ.get("G37_BOOT_JAR", "").strip()
        if not ordinary:
            self.skipTest("G37_BOOT_JAR unset: inject ordinary 207 jar")
        with zipfile.ZipFile(ordinary) as z:
            self.assertNotIn(BOUND_STEM + ".class", z.namelist())
        res = self.refused("cap175-ordinary-boot", REGRESSION, ordinary)
        self.assertIn(BOUND_MODULE.encode(), res.stderr)
        self.assertIn(BOUND_NAME.encode(), res.stderr)
