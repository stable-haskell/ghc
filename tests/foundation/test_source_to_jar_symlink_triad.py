#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the symlinked-source Darwin sandbox confinement fix.

Blocking bug: upstream ``testsuite/driver/runtests.py`` creates a ``.run/``
subdirectory and symlinks the entry source into it
(``dirA/cgrun003.hs -> dirB/cgrun003.hs``), then runs
``jvm-unknown-java25-ghc`` with cwd ``dirA``. The sandboxed frontend
follows the symlink, and macOS ``sandbox-exec`` denied reading
``dirB/cgrun003.hs`` with ``withBinaryFile: permission denied
(Operation not permitted)`` because the stage policy granted only
``takeDirectory (jrSource req)`` (``dirA``).

Fix (see ``Note [Symlinked entry source readable roots]`` in
``native-hs/driver/SourceToJar.hs``): the compile, discovery, and
envelope stages grant all three source roots -- the symlink-parent
directory, ``jrDriverCwd``, and the resolved target-parent directory
(``takeDirectory canonicalSrc``) -- while ``/`` and non-absolute
spellings are never granted and the existing ``StagePolicyIO`` /
``CompilerPolicy`` validation still refuses malformed inputs.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: a ``dirA/cgrun003.hs -> dirB/cgrun003.hs`` layout run
  from inside ``dirA/`` fails pre-fix (a ``sandbox-exec`` profile
  granting only ``dirA`` denies the read with ``Operation not
  permitted``) and passes post-fix (granting ``dirA`` + ``dirB``
  reads cleanly); the real installed driver leg compiles the same
  layout end-to-end whenever ``JVM_GHC_BIN`` names a working
  installed driver, preserving relative ``HasCallStack`` spans
  (``cgrun016`` invariant: the frontend still receives the caller
  spelling with the driver cwd).
* positive (+): a symlinked entry alongside a real sibling helper
  ``.hs`` in ``dirA/`` reads both; the source pins keep the caller
  display spelling for the frontend argv while the grants cover the
  canonical target.
* negative (-): a symlink escaping to a dangling/missing target
  fails closed cleanly (no crash, no hang); an unrelated ``dirC``
  outside ``dirA``/``dirB`` stays denied by the sandbox.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SOURCE_TO_JAR = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
JAR_MAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
FRONTEND_POLICY_CHECK = ROOT / "native-hs" / "driver" / "CompilerFrontendPolicyCheck.hs"
SOURCE_TO_JAR_CHECK = ROOT / "native-hs" / "driver" / "SourceToJarCheck.hs"
SANDBOX_EXEC = Path("/usr/bin/sandbox-exec")

MAIN_HS = "module Main where\nmain :: IO ()\nmain = putStrLn \"cgrun003\"\n"
HELPER_HS = "module Helper where\nhelper :: String\nhelper = \"sibling\"\n"


def _has_sandbox() -> bool:
    return sys.platform == "darwin" and SANDBOX_EXEC.is_file()


def _deny_default_profile(granted: list[Path]) -> str:
    """Render the production deny-default shape for the probe.

    Fixed Darwin baseline (mirroring ``darwinRuntimeBaseline`` in
    ``native-hs/driver/CompilerPolicy.hs``) plus one literal/subpath
    content-read and metadata grant per listed directory and an exec
    grant for ``/bin/cat``. The verdict therefore turns only on the
    granted directories, exactly like the stage policy.
    """
    lines = [
        "(version 1)",
        "(deny default)",
        "(deny network*)",
        "(allow sysctl-read)",
        "(allow mach*)",
        "(allow file-read-metadata)",
        '(allow file-read* (literal "/"))',
        '(allow file-read* (subpath "/System/Library/CoreServices"))',
    ]
    for directory in granted:
        lines += [
            f'(allow file-read* (literal "{directory}"))',
            f'(allow file-read* (subpath "{directory}"))',
            f'(allow file-read-metadata (literal "{directory}"))',
            f'(allow file-read-metadata (subpath "{directory}"))',
        ]
    lines.append('(allow process-exec (literal "/bin/cat"))')
    return "\n".join(lines) + "\n"


def _sandbox_read(path: Path, *, granted: list[Path]) -> subprocess.CompletedProcess[str]:
    """Read one file through a deny-default ``sandbox-exec`` profile.

    ``granted`` lists the readable-root directories (the pre-fix set
    is ``[dirA]``, the post-fix set ``[dirA, dirB]``). Paths are
    canonicalized first (``/tmp``/``/var`` spellings are symlinks on
    macOS and the sandbox matches canonical paths). The caller must
    pass the *symlink* spelling for symlinked entries so the kernel
    follows it exactly like the sandboxed frontend.
    """
    link_path = Path(os.path.realpath(path.parent)) / path.name
    canon_granted = [Path(os.path.realpath(directory)) for directory in granted]
    return subprocess.run(
        [str(SANDBOX_EXEC), "-p", _deny_default_profile(canon_granted), "/bin/cat", str(link_path)],
        capture_output=True,
        text=True,
        timeout=60,
    )


def _driver_candidates() -> list[Path]:
    env = os.environ.get("JVM_GHC_BIN", "")
    candidates = [Path(env)] if env else []
    candidates.append(Path("/private/tmp/pixel-prefix-slot9/bin/jvm-unknown-java25-ghc"))
    return [c for c in candidates if c.is_file() and os.access(c, os.X_OK)]


class SymlinkSourceSandboxTests(unittest.TestCase):
    def test_source_pins_symlink_roots(self) -> None:
        source = SOURCE_TO_JAR.read_text(encoding="utf-8")
        self.assertIn("Note [Symlinked entry source readable roots]", source)
        for name in (
            "entrySourceReadableRoots",
            "canonicalEntrySource",
            "compilerStageInputs",
            "envelopeStageInputs",
        ):
            self.assertIn(name, source)
        # Both stage-input builders thread the canonical source and
        # grant through the shared roots helper.
        self.assertRegex(
            source,
            re.compile(
                r"compilerStageInputs frontendInvocation frontendTarget "
                r"supInvocation supTarget\n\s+req canonicalSrc",
                re.MULTILINE,
            ),
        )
        self.assertIn("entrySourceReadableRoots req canonicalSrc", source)
        # "/" is never granted.
        self.assertIn('path /= "/"', source)
        # The cgrun016 invariant: the compile frontend still receives
        # the caller spelling with the driver cwd.
        self.assertIn("jrSourceDisplay req", source)
        self.assertIn("jrDriverCwd", source)
        jar_main = JAR_MAIN.read_text(encoding="utf-8")
        self.assertIn("canonicalizePath", jar_main)
        self.assertIn("resolvePaths", jar_main)
        self.assertIn("resolveSource", jar_main)
        # Relative display spelling preserved: the resolved paths keep
        # the caller spelling (display) beside the canonical source.
        self.assertIn("rpDisplay", jar_main)
        self.assertIn("rpSource", jar_main)
        self.assertIn("rpCwd", jar_main)
        self.assertIn("return (Right (raw, either (const absolute) id resolved))", jar_main)
        self.assertIn("symlinked entry", FRONTEND_POLICY_CHECK.read_text(encoding="utf-8"))
        self.assertIn("symlinkRootsLegs", SOURCE_TO_JAR_CHECK.read_text(encoding="utf-8"))

    @unittest.skipUnless(_has_sandbox(), "needs macOS /usr/bin/sandbox-exec")
    def test_regression_symlink_target_denied_without_grant(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dir_a = root / "dirA"
            dir_b = root / "dirB"
            dir_a.mkdir()
            dir_b.mkdir()
            target = dir_b / "cgrun003.hs"
            target.write_text(MAIN_HS, encoding="utf-8")
            link = dir_a / "cgrun003.hs"
            link.symlink_to(target)
            # Pre-fix shape: only dirA granted -> the frontend read
            # through the symlink dies EPERM, the exact production
            # failure ('withBinaryFile: permission denied (Operation
            # not permitted)').
            denied = _sandbox_read(link, granted=[dir_a])
            self.assertNotEqual(denied.returncode, 0, denied.stdout + denied.stderr)
            self.assertIn("Operation not permitted", denied.stderr)
            # Post-fix shape: dirA + dirB granted -> reads cleanly.
            allowed = _sandbox_read(link, granted=[dir_a, dir_b])
            self.assertEqual(allowed.returncode, 0, allowed.stderr)
            self.assertEqual(allowed.stdout, MAIN_HS)

    @unittest.skipUnless(_has_sandbox(), "needs macOS /usr/bin/sandbox-exec")
    def test_positive_sibling_helper_alongside_symlink(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dir_a = root / "dirA"
            dir_b = root / "dirB"
            dir_a.mkdir()
            dir_b.mkdir()
            target = dir_b / "cgrun003.hs"
            target.write_text(MAIN_HS, encoding="utf-8")
            link = dir_a / "cgrun003.hs"
            link.symlink_to(target)
            sibling = dir_a / "Helper.hs"
            sibling.write_text(HELPER_HS, encoding="utf-8")
            for path, expected in ((link, MAIN_HS), (sibling, HELPER_HS)):
                probe = _sandbox_read(path, granted=[dir_a, dir_b])
                self.assertEqual(probe.returncode, 0, probe.stderr)
                self.assertEqual(probe.stdout, expected)

    @unittest.skipUnless(_has_sandbox(), "needs macOS /usr/bin/sandbox-exec")
    def test_negative_dangling_target_and_unrelated_dir_denied(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dir_a = root / "dirA"
            dir_b = root / "dirB"
            dir_c = root / "dirC"
            dir_a.mkdir()
            dir_b.mkdir()
            dir_c.mkdir()
            dangling = dir_a / "cgrun003.hs"
            dangling.symlink_to(dir_b / "missing.hs")
            probe = _sandbox_read(dangling, granted=[dir_a, dir_b])
            self.assertNotEqual(probe.returncode, 0)
            self.assertEqual(probe.stdout, "")
            outsider = dir_c / "Other.hs"
            outsider.write_text(HELPER_HS, encoding="utf-8")
            denied = _sandbox_read(outsider, granted=[dir_a, dir_b])
            self.assertNotEqual(denied.returncode, 0, denied.stdout + denied.stderr)
            self.assertIn("Operation not permitted", denied.stderr)

    def test_regression_real_driver_symlinked_run(self) -> None:
        candidates = _driver_candidates()
        if not candidates:
            self.skipTest(
                "no working installed jvm-unknown-java25-ghc "
                "(set JVM_GHC_BIN); sandbox-probe and Haskell policy "
                "legs carry the regression"
            )
        driver = candidates[0]
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dir_a = root / "cgrun003.run"
            dir_b = root / "should_run"
            dir_a.mkdir()
            dir_b.mkdir()
            target = dir_b / "cgrun003.hs"
            target.write_text(MAIN_HS, encoding="utf-8")
            (dir_a / "cgrun003.hs").symlink_to(target)
            jar = dir_a / "cgrun003.jar"
            proc = subprocess.run(
                [str(driver), "cgrun003.hs", "-o", str(jar)],
                cwd=dir_a,
                capture_output=True,
                text=True,
                timeout=600,
            )
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertTrue(jar.is_file(), "driver produced no .jar for symlinked source")
            run = subprocess.run(
                ["java", "-jar", str(jar)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertIn("cgrun003", run.stdout)


if __name__ == "__main__":
    unittest.main()
