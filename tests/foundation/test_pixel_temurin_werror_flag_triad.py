# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: temurin ``-Werror=<warn>`` payload forwarding (P0).

Failing-first shape (live ``job-1189`` ``normal`` run): the
unsatisfiable missing-method row carries the genuine GHC 9.14 flag
``-Werror=missing-methods``, and the testsuite compiler adapter
refused it with ``unsupported compiler flag ...; not dropped or
translated`` before any frontend stage ran -- even though the pinned
frontend diagnoses the same spelling loudly (``[GHC-06201]`` missing
method, exit 1) and ``--show-options`` lists the identical name set
under ``-W``, ``-Werror=`` and ``-Wno-error=`` alike. The native CLI
(``native-hs/native-cli/JarMain.hs``) refused the same spelling at
its ``unknown or incomplete flag`` parse gate. ``SourceToJar`` needs
no change: its ``frontendFlagCore`` appends the caller-forwarded
flags verbatim onto the real frontend argv.

Fix (general, zero per-row carving): the missing warning name rides
in the adapter ``_WARNING_NAMES`` / CLI ``warningNames`` tables, and
the ``-Werror=<name>`` / ``-Wno-error=<name>`` payload spellings
ride for exactly that pinned vocabulary on both sides
(``_is_warning_error_payload`` / ``isWarningErrorPayload``). Every
other ``=``-payload spelling (``-Wwarn=...`` throughout,
``-Werror=<unpinned>`` / ``-Wno-error=<unpinned>``) still refuses,
fail closed, and the pinned real-GHC frontend remains the loud
validator of every forwarded spelling.

* regression: the missing-method argv shape forwards on both sides,
  and the genuine GHC 9.14 frontend turns it into the missing-method
  error ( exit 1, never silently dropped) when such a frontend is
  available;
* positive (+): ``-Werror=missing-methods``,
  ``-Wno-error=missing-methods``, ``-Wmissing-methods``,
  ``-Werror=compat``, the strict ``-Wall`` / ``-Werror`` pair the
  ``native-jar-check-build`` closure compiles with, and the
  flag-sprawl registry check (zero new flags);
* negative (-): ``-Wfoo``, ``-Werror=not-a-real-warning-flag``
  (and its ``nonexistent-warning-xyz`` sibling), and NUL/newline
  smuggling refuse loudly on both sides.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

JARMAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"

# A module whose instance omits a method: the genuine GHC 9.14
# frontend warns under -Wmissing-methods and errors under
# -Werror=missing-methods ([GHC-06201]). Generic names only: no
# per-test identity anywhere in this file.
MISSING_METHOD_SRC = (
    "module M where\n"
    "class C a where\n"
    "  m1 :: a -> Int\n"
    "  m2 :: a -> Int\n"
    "  m2 = const 0\n"
    "instance C Int where\n"
)


def _cli_source() -> str:
    return JARMAIN.read_text(encoding="utf-8")


def _cli_warning_names() -> set[str]:
    """The pinned names inside JarMain's ``warningNames`` list."""
    src = _cli_source()
    start = src.index("warningNames =\n")
    end = src.index("\n  ]", start)
    return set(re.findall(r'"([a-z][a-z0-9-]*)"', src[start:end]))


def _cli_forward_set() -> set[str]:
    """The dash-led literals inside JarMain's ``testsuiteForwardFlags``."""
    src = _cli_source()
    start = src.index("testsuiteForwardFlags =\n")
    end = src.index("\n  ]", start)
    return set(re.findall(r'"(-[^"]+)"', src[start:end]))


def _genuine_ghc() -> Path | None:
    """A genuine GHC 9.14 frontend binary, else None (leg skips).

    Caller-bound ``PINNED_GHC`` wins, then PATH ``ghc-9.14*``; the
    candidate must report ``--numeric-version`` 9.14.* or it is not
    the oracle this lane mirrors.
    """
    candidates: list[str] = []
    pinned = os.environ.get("PINNED_GHC", "")
    if pinned:
        candidates.append(pinned)
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if found:
            candidates.append(found)
    for candidate in candidates:
        try:
            proc = subprocess.run(
                [candidate, "--numeric-version"],
                capture_output=True, text=True, timeout=60,
                env={"PATH": "/usr/bin:/bin"}, check=False)
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.strip().startswith("9.14"):
            return Path(candidate)
    return None


def _cli_binary() -> Path | None:
    override = os.environ.get("NATIVE_JAR_BIN", "")
    if override:
        candidate = Path(override)
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return candidate
        return None
    candidate = (ROOT / ".build" / "native-cli" / "bin"
                 / "jvm-unknown-java25-ghc-native")
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    return None


class WerrorPayloadRegressionTest(unittest.TestCase):
    """Regression: the missing-method payload shape forwards and errors."""

    def test_regression_payload_forwards_through_adapter(self):
        # The exact failing-first argv shape: refused with
        # ``unsupported compiler flag`` before the fix, verbatim after.
        argv = ["-c", "M.hs", "-O0", "-Werror=missing-methods"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv)

    def test_regression_payload_clears_cli_grammar(self):
        # Source-level (no build needed): the name is pinned and the
        # payload clause exists, so the parser accepts the spelling
        # instead of dying with ``unknown or incomplete flag``.
        self.assertIn("missing-methods", _cli_warning_names())
        self.assertIn("isWarningErrorPayload", _cli_source())

    def test_regression_genuine_frontend_errors_on_missing_method(self):
        ghc = _genuine_ghc()
        if ghc is None:
            self.skipTest("no genuine GHC 9.14 frontend available")
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text(MISSING_METHOD_SRC, encoding="utf-8")
            proc = subprocess.run(
                [str(ghc), "-c", str(src),
                 "-Werror=missing-methods",
                 "-outputdir", tmp],
                capture_output=True, text=True, timeout=120,
                cwd=tmp, env={"PATH": "/usr/bin:/bin"}, check=False)
            self.assertNotEqual(proc.returncode, 0, proc.stdout)
            self.assertIn("No explicit implementation", proc.stderr)

    def test_regression_genuine_frontend_warns_without_error(self):
        # The downgraded polarity still surfaces the warning instead
        # of silently dropping it: exit 0 with the diagnostic.
        ghc = _genuine_ghc()
        if ghc is None:
            self.skipTest("no genuine GHC 9.14 frontend available")
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text(MISSING_METHOD_SRC, encoding="utf-8")
            proc = subprocess.run(
                [str(ghc), "-c", str(src),
                 "-Wmissing-methods",
                 "-outputdir", tmp],
                capture_output=True, text=True, timeout=120,
                cwd=tmp, env={"PATH": "/usr/bin:/bin"}, check=False)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("No explicit implementation", proc.stderr)


class WerrorPayloadPositiveTest(unittest.TestCase):
    """Positive (+): genuine warning controls ride verbatim."""

    def test_positive_payload_polarities_ride_adapter(self):
        for flag in ("-Werror=missing-methods",
                     "-Wno-error=missing-methods",
                     "-Wmissing-methods",
                     "-Wno-missing-methods",
                     "-Werror=compat",
                     "-Werror=unrecognised-warning-flags"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O0", flag]
                self.assertEqual(
                    adapter.compile_arguments(list(argv)), argv)

    def test_positive_strict_pair_keeps_forwarding(self):
        # The strict pair ``native-jar-check-build`` compiles the
        # check closure with (-Wall -Werror) still rides both sides.
        argv = ["-c", "M.hs", "-O0", "-Wall", "-Werror"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv)
        forward = _cli_forward_set()
        self.assertIn("-Wall", forward)
        self.assertIn("-Werror", forward)
        self.assertIn("-Werror=compat", forward)

    def test_positive_flag_sprawl_registry_clean(self):
        # Zero new flags: the payload grammar adds no -Dghcjvm.*,
        # GHC_* or compiler-flag entries to the sprawl registry.
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"),
             "--check"],
            capture_output=True, text=True, timeout=180,
            cwd=str(ROOT), check=False)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)


class WerrorPayloadNegativeTest(unittest.TestCase):
    """Negative (-): bogus and smuggled payloads fail closed loudly."""

    def test_negative_bogus_spellings_refuse_adapter(self):
        for flag in ("-Wfoo",
                     "-Werror=not-a-real-warning-flag",
                     "-Werror=nonexistent-warning-xyz",
                     "-Wno-error=not-a-real-warning-flag",
                     "-Werror=",
                     "-Wno-error=",
                     "-Wwarn=missing-methods",
                     "-Wwarn=extended-warnings",
                     "-Werror=extra",
                     "-Wno-error=extra"):
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(["-c", "M.hs", flag])

    def test_negative_smuggling_refuses_adapter(self):
        for flag in ("-Werror=missing-methods\n",
                     "-Werror=missing-methods\r",
                     "-Werror=missing-methods\0",
                     "-Wmissing-methods\n",
                     "-Wmissing-methods\0",
                     "-Wno-error=missing-methods\n"):
            with self.subTest(flag=repr(flag)):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-c", "M.hs", flag])

    def test_negative_bogus_names_absent_from_cli(self):
        names = _cli_warning_names()
        for name in ("foo", "bogus-xyz", "not-a-real-warning-flag",
                     "nonexistent-warning-xyz", "extra", ""):
            with self.subTest(name=name):
                self.assertNotIn(name, names)
        forward = _cli_forward_set()
        for flag in ("-Wfoo", "-Werror=not-a-real-warning-flag",
                     "-Wwarn=missing-methods"):
            with self.subTest(flag=flag):
                self.assertNotIn(flag, forward)


@unittest.skipUnless(_cli_binary() is not None, "needs the built native CLI")
class WerrorPayloadCliBehaviorTest(unittest.TestCase):
    """CLI behavior (needs the built binary, skipped otherwise)."""

    @classmethod
    def setUpClass(cls):
        cls.binary = _cli_binary()
        assert cls.binary is not None

    def _run(self, args: list[str]) -> subprocess.CompletedProcess:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            (work / "T1.hs").write_text(
                "module T1 where\nt1 = 1\n", encoding="utf-8")
            return subprocess.run(
                [str(self.binary), *args], cwd=work,
                capture_output=True, text=True, timeout=120,
                env={"PATH": "/usr/bin:/bin", "HOME": str(work)},
                check=False)

    def test_cli_payload_clears_parser(self):
        for flag in ("-Werror=missing-methods",
                     "-Wno-error=missing-methods",
                     "-Wmissing-methods"):
            with self.subTest(flag=flag):
                proc = self._run(["-c", flag, "T1.hs"])
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertNotIn("unknown or incomplete flag", proc.stderr)

    def test_cli_bogus_payloads_refuse(self):
        for flag in ("-Wfoo", "-Werror=not-a-real-warning-flag",
                     "-Wno-error=extra"):
            with self.subTest(flag=flag):
                proc = self._run(["-c", flag, "T1.hs"])
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("unknown or incomplete flag", proc.stderr)


if __name__ == "__main__":
    unittest.main()
