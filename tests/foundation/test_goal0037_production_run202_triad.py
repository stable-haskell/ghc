#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 run202 triad: the three ``--run`` refusal branches.

Regression: ``runBootJar``/``runJavaTool`` concatenated strings after
``Left`` (``pure (Left "a" ++ "b")``), which fails to typecheck, so
the installed compiler did not build at all; each branch below is
exercised end-to-end through the real installed ``bin/ghc --run``.
Positive (+): the installed layout with the configured JDK 25
``JAVA_HOME`` compiles and runs the guest (``["hello"]``).
Negative (-): a bare ``bin/ghc`` copy with no installed
``libexec/ghc-jvm`` root refuses with the no-sibling-boot-jar error;
missing and empty ``JAVA_HOME`` refuse with their specific errors;
a relative ``JAVA_HOME`` refuses as non-absolute. All refusals are
nonzero with no stdout and no jar artifacts. Harness (``land`` /
sandboxed ``run_ghc`` / installed fixture) is reused from the
run188 module by delegation, without subclassing its TestCase, so
discovery here does not duplicate the run188 tests. Temp writes only.
"""
from __future__ import annotations
import shutil, unittest
import tests.foundation.test_goal0037_production_run188_triad as run188

OPAQUE = run188.OPAQUE


class Run202TriadTest(run188.InstalledCompilerFixture):
    """Installed fixture from run188, reusing its harness by delegation."""

    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        h = run188.Run188TriadTest("test_regression_runmode_hello")
        for a in ("ghc", "cwd", "child", "hits"):
            setattr(h, a, getattr(cls, a))
        cls.harness = h

    def land(self, name, files):
        return self.harness.land(name, files)

    def run_ghc(self, args, cwd, env=None):
        # Run188's sandboxed runner (poisoned-tool assert included).
        return self.harness.run_ghc(args, cwd, env=env)

    def refusal(self, r, needle):
        self.assertNotEqual(r.returncode, 0, r.stdout[-500:])
        self.assertEqual(r.stdout, b"")
        self.assertIn(needle, r.stderr)

    def test_regression_missing_bare_boot_layout(self):
        # Bare layout: real binary alone in bin/, no libexec/ghc-jvm
        # root, so configureInstalledLayoutRoot yields Nothing and
        # runBootJar refuses (this branch did not typecheck).
        d = self.land("barelayout", {"Main.hs": OPAQUE})
        barebin = self.cwd / "barelayout-bin" / "bin"; barebin.mkdir(parents=True)
        bare = barebin / "ghc"; shutil.copy2(self.ghc, bare); bare.chmod(0o755)
        real = self.harness.ghc; self.harness.ghc = bare
        try:
            r = self.run_ghc(["--run", "Main.hs", "--", "hello"], d)
        finally:
            self.harness.ghc = real
        self.refusal(r, b"--run needs an installed unified ghc")
        self.assertIn(b"no sibling boot.jar", r.stderr)
        self.assertEqual(list(d.rglob("*.jar")), [])

    def test_regression_missing_and_empty_java_home(self):
        # Installed layout (boot jar present), so runJavaTool's
        # not-set and empty branches are the ones reached.
        d = self.land("javahome", {"Main.hs": OPAQUE})
        env = dict(self.child); env.pop("JAVA_HOME", None)
        r = self.run_ghc(["--run", "Main.hs", "--", "hello"], d, env=env)
        self.refusal(r, b"--run: JAVA_HOME is not set")
        r = self.run_ghc(["--run", "Main.hs", "--", "hello"], d,
                         env=dict(self.child, JAVA_HOME=""))
        self.refusal(r, b"--run: JAVA_HOME is empty")
        self.assertEqual(list(d.rglob("*.jar")), [])

    def test_positive_installed_jdk_runs_guest(self):
        d = self.land("posjdk", {"Main.hs": OPAQUE})
        r = self.run_ghc(["--run", "Main.hs", "--", "hello"], d)
        self.assertEqual((r.returncode, r.stdout), (0, b'["hello"]\n'),
                         r.stderr[-1500:])

    def test_negative_relative_java_home_refused(self):
        d = self.land("reljdk", {"Main.hs": OPAQUE})
        r = self.run_ghc(["--run", "Main.hs", "--", "hello"], d,
                         env=dict(self.child, JAVA_HOME="relative/jdk"))
        self.refusal(r, b"--run: JAVA_HOME must be an absolute JDK home")
        self.assertIn(b"relative/jdk", r.stderr)
        self.assertEqual(list(d.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
