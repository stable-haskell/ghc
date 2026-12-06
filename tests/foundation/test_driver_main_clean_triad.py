#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for driver Main.hs hygiene.

Owned scope: ``native-hs/driver/Main.hs`` only (the ``linkmeta``
versioned link-metadata CLI). Sibling lanes own every other
``native-hs/driver/*.hs`` module and the five
``native-hs/native-cli/*Check.hs`` modules that
``import qualified Main as Cli`` (those resolve ``Main`` to
``native-cli/JarMain.hs``, never to this file); they are compiled here
read-only as the independence leg.

Defect (spotted by the ``hs-plan-cli-audit`` lane): line 19 imported
``putStr`` from ``System.IO`` while ``Prelude`` already provides it,
so pinned GHC 9.14 rejects the module under the strict gate with
``[GHC-38856] [-Wunused-imports] ... The import of 'putStr' from
module 'System.IO' is redundant``. The repair drops ``putStr`` from
the import list; the ``runRoundtrip`` use at line 48 resolves to the
identical ``Prelude.putStr`` (``Prelude`` re-exports
``System.IO.putStr``), so emitted bytes are unchanged.

* regression: the pre-change source (resolved from git history, never
  bare ``HEAD:`` once committed) fails the lane gate naming the
  redundant ``putStr`` import, while the repaired tree passes.
* positive (+): the repaired module plus the five ``Cli``-importing
  check modules (with ``JarMain.hs``) compile clean under the lane
  gate (``-fno-code -Wall -Werror -j2``); the module carries zero
  partial-Prelude uses and exactly one fail-closed catch-all; the
  linked binary decodes the pinned fixture and round-trips it
  byte-identically.
* negative (-): a synthetic redundant import is still rejected, a
  corrupt manifest is refused with a non-zero exit, and bad usage
  (unknown command, missing file) fails closed with a non-zero exit.
"""

from __future__ import annotations

import importlib.util
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
NATIVE_CLI = ROOT / "native-hs" / "native-cli"
LINT_PATH = ROOT / "scripts" / "lint_ghc_quality.py"
BUILD_ROOT = ROOT / ".build" / "driver-main-clean-probe"

MAIN = DRIVER / "Main.hs"
FIXTURE = DRIVER / "fixtures-link-metadata" / "Main.link.json"
JAR_MAIN = NATIVE_CLI / "JarMain.hs"

# Post-fix marker text (present only after the repair) and the exact
# pre-fix line it replaced. History resolution keys off the post-fix
# marker so the parent lookup stays stable after later commits land.
FIXED_IMPORT_MARKER = "import System.IO (hPutStrLn, stderr)"
BROKEN_IMPORT_LINE = "import System.IO (hPutStrLn, putStr, stderr)"

# Lane compile gate (INV-QUAL-004): typecheck only, max -j2.
LANE_FLAGS = [
    "-fno-code",
    "-j2",
    "-Wall",
    "-Werror",
]

# The five ``import qualified Main as Cli`` modules (``Main`` resolves
# to ``native-cli/JarMain.hs`` on the native-cli seam closure, never
# to ``driver/Main.hs``). Compiled read-only with ``JarMain.hs``.
CLI_CHECKS = [
    "native-hs/native-cli/NativeCliOptLevelCheck.hs",
    "native-hs/native-cli/NativeCliPlanPairCheck.hs",
    "native-hs/native-cli/NativeCliSaveJstgCheck.hs",
    "native-hs/native-cli/NativeCliVerbosityCheck.hs",
    "native-hs/native-cli/NativeCliFrontendChecksCheck.hs",
]

# Package/include closure mirroring the Makefile native-cli build
# stanzas (``NATIVE_SEAM_INCLUDES`` plus the six pinned packages).
NATIVE_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "bytestring",
    "-package", "text",
]
NATIVE_INCLUDES = [
    "-inative-hs/native-cli",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/plan",
    "-inative-hs/jstg",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/driver",
    "-inative-hs/driver",
    # Phase B4: JarMain.hs consumes UnifiedCli (pure classifier), so
    # the lane gate needs the ghcd search dir like NATIVE_SEAM_INCLUDES.
    "-inative-hs/ghcd",
]

# The one lint finding this module is allowed: the catch-all arm of
# the argv dispatch (line 50: ``_ -> refuseUsage args``), which fails
# closed through ``refuseUsage`` (linkmeta usage on stderr plus the
# unified backend/selection lines, then ``exitFailure``).
ALLOWED_CATCHALL_LINE = 50


def _load_lint():
    """Load the repo's own quality linter as the independent oracle."""
    spec = importlib.util.spec_from_file_location("lint_ghc_quality", LINT_PATH)
    assert spec is not None and spec.loader is not None, f"no lint module: {LINT_PATH}"
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


LINT = _load_lint()


def _run_git(*args):
    proc = subprocess.run(
        ["git", "-C", str(ROOT), *args],
        capture_output=True,
        text=True,
        timeout=60,
    )
    return proc


def _worktree_differs(path: Path) -> bool:
    rel = str(path.relative_to(ROOT))
    proc = _run_git("status", "--porcelain", "--", rel)
    if proc.returncode != 0:
        return True
    if proc.stdout.strip():
        return True
    staged = _run_git("diff", "--cached", "--quiet", "--", rel)
    return staged.returncode != 0


def _head_source(path: Path, marker: str) -> str:
    """Pre-change content of ``path`` from git history.

    Never bare ``HEAD:`` once committed: resolve the parent of the
    commit that introduced the post-fix marker, falling back to
    ``HEAD`` only when the fix is still uncommitted (HEAD then holds
    the pre-change content) or the marker lookup yields nothing.
    """
    rel = str(path.relative_to(ROOT))
    if _worktree_differs(path):
        proc = _run_git("show", "HEAD:" + rel)
        if proc.returncode == 0 and proc.stdout:
            return proc.stdout
    # Oldest changer introduced the marker; its first parent holds the
    # pre-change content. (Never ``-n 1 --reverse`` here: the limit
    # empties pickaxe results, silently degrading to the HEAD fallback
    # that already contains the fix.)
    changers = _run_git("log", "--format=%H", "-S", marker, "--", rel)
    shas = (changers.stdout or "").strip().split()
    if changers.returncode == 0 and shas:
        parent = _run_git("rev-parse", shas[-1] + "^")
        first_parent = (parent.stdout or "").strip().split()
        if parent.returncode == 0 and first_parent:
            blob = _run_git("show", first_parent[0] + ":" + rel)
            if blob.returncode == 0 and blob.stdout:
                return blob.stdout
    fallback = _run_git("show", "HEAD:" + rel)
    if fallback.returncode == 0 and fallback.stdout:
        return fallback.stdout
    raise unittest.SkipTest(f"no git history for {rel}")


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    return found


def macos_sdkroot() -> str | None:
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True,
            text=True,
            timeout=30,
        )
    except OSError:
        proc = None
    if proc is not None and proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip()
    for candidate in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(candidate).is_dir():
            return candidate
    return None


def strict_compile(sources: list[str], extra: list[str] | None = None) -> None:
    """Compile ``sources`` with the lane gate; fail with GHC's stderr."""
    BUILD_ROOT.mkdir(parents=True, exist_ok=True)
    objdir = Path(tempfile.mkdtemp(prefix="driver-main-gate-", dir=str(BUILD_ROOT)))
    cmd = [
        ghc_binary(),
        "--make",
        *LANE_FLAGS,
        "-i" + str(DRIVER),
        "-outputdir",
        str(objdir),
        *(extra or []),
        *[str(ROOT / s) for s in sources],
    ]
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT)
    )
    if proc.returncode != 0:
        raise AssertionError(
            "lane-gate compile failed:\n" + proc.stderr[-4000:]
        )


_LINKMETA_CACHE: Path | None = None


def linkmeta_binary() -> Path:
    """Linked ``linkmeta`` binary for the runtime legs (built once)."""
    global _LINKMETA_CACHE
    if _LINKMETA_CACHE is not None and _LINKMETA_CACHE.exists():
        return _LINKMETA_CACHE
    BUILD_ROOT.mkdir(parents=True, exist_ok=True)
    objdir = Path(tempfile.mkdtemp(prefix="driver-main-link-", dir=str(BUILD_ROOT)))
    binary = objdir / "linkmeta"
    env = dict(os.environ)
    sdk = macos_sdkroot()
    if sdk is not None:
        env["SDKROOT"] = sdk
    build = [
        ghc_binary(),
        "--make",
        "-Wall",
        "-Werror",
        "-j2",
        "-i" + str(DRIVER),
        "-outputdir",
        str(objdir),
        "-o",
        str(binary),
        str(MAIN),
    ]
    built = subprocess.run(
        build, capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=env,
    )
    if built.returncode != 0:
        raise AssertionError(
            "linkmeta link failed:\n" + built.stderr[-4000:]
        )
    _LINKMETA_CACHE = binary
    return binary


class DriverMainCleanTriadTests(unittest.TestCase):
    maxDiff = 4000

    # -- regression: the exact pre-change failure ----------------------

    def test_regression_redundant_putstr_rejected_before_fix(self) -> None:
        try:
            old = _head_source(MAIN, FIXED_IMPORT_MARKER)
        except unittest.SkipTest as exc:
            self.skipTest(str(exc))
            return
        self.assertIn(
            BROKEN_IMPORT_LINE,
            old,
            "history blob is not the pre-fix content",
        )
        self.assertNotIn(
            FIXED_IMPORT_MARKER,
            old,
            "history blob already contains the fix",
        )
        with tempfile.TemporaryDirectory() as tmp:
            # Explicit target: module Main may live in any named file.
            probe = Path(tmp) / "Main.hs"
            probe.write_text(old, encoding="utf-8")
            BUILD_ROOT.mkdir(parents=True, exist_ok=True)
            objdir = Path(
                tempfile.mkdtemp(prefix="driver-main-reg-", dir=str(BUILD_ROOT))
            )
            cmd = [
                ghc_binary(),
                "--make",
                *LANE_FLAGS,
                "-i" + str(DRIVER),
                "-outputdir",
                str(objdir),
                str(probe),
            ]
            proc = subprocess.run(
                cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT)
            )
        self.assertNotEqual(
            proc.returncode, 0, "pre-fix source unexpectedly compiles"
        )
        self.assertIn("redundant", proc.stderr)
        self.assertIn("putStr", proc.stderr)

    # -- positive: the repaired tree -------------------------------------

    def test_positive_fixed_import_in_tree(self) -> None:
        current = MAIN.read_text(encoding="utf-8")
        self.assertIn(FIXED_IMPORT_MARKER, current)
        self.assertNotIn(BROKEN_IMPORT_LINE, current)

    def test_positive_main_compiles_lane_gate(self) -> None:
        strict_compile(["native-hs/driver/Main.hs"])

    def test_positive_cli_checks_compile_lane_gate(self) -> None:
        # Every Cli-importing module still resolves ``Main`` to
        # ``native-cli/JarMain.hs`` and typechecks under the lane gate.
        for check in CLI_CHECKS:
            text = (ROOT / check).read_text(encoding="utf-8")
            self.assertIn(
                "import qualified Main as Cli", text,
                f"{check} lost its Cli import",
            )
        strict_compile(
            [*CLI_CHECKS, "native-hs/native-cli/JarMain.hs"],
            extra=[*NATIVE_PACKAGES, *NATIVE_INCLUDES],
        )

    def test_positive_lint_scope_pins(self) -> None:
        rel = str(MAIN.relative_to(ROOT))
        partials = LINT.scan_haskell_partials(MAIN, rel)
        self.assertEqual(partials, [], "unexpected partial-Prelude use in Main.hs")
        catchalls = LINT.scan_haskell_catchalls(MAIN, rel)
        self.assertEqual(len(catchalls), 1, "expected exactly one catch-all arm")
        self.assertEqual(catchalls[0]["line"], ALLOWED_CATCHALL_LINE)
        lines = MAIN.read_text(encoding="utf-8").splitlines()
        # The B2 handoff refactor moved the fail-closed body out of the
        # case arm into ``refuseUsage``: the arm must delegate there, and
        # the fail-closed evidence (usage on stderr, then exitFailure)
        # is verified at the delegation target, not weakened away.
        arm = lines[ALLOWED_CATCHALL_LINE - 1]
        self.assertIn("_ ->", arm, "catch-all arm shape drifted")
        self.assertIn("refuseUsage", arm, "catch-all arm must delegate to refuseUsage")
        try:
            refuse_at = next(
                i for i, line in enumerate(lines)
                if line.startswith("refuseUsage args = do")
            )
        except StopIteration:
            self.fail("refuseUsage definition missing; fail-closed target gone")
        window = "\n".join(lines[refuse_at:refuse_at + 7])
        self.assertIn("exitFailure", window, "catch-all arm is not fail-closed")
        self.assertIn("hPutStrLn stderr", window, "usage is not reported on stderr")
        self.assertIn("usage:", window, "usage line missing from refusal")
        text = MAIN.read_text(encoding="utf-8")
        self.assertNotIn("OPTIONS_GHC", text, "warning suppression pragma present")
        self.assertNotIn("-Wno-", text, "warning suppression flag present")

    def test_positive_decode_and_roundtrip(self) -> None:
        try:
            binary = linkmeta_binary()
        except unittest.SkipTest as exc:
            self.skipTest(str(exc))
            return
        decoded = subprocess.run(
            [str(binary), "decode", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(
            decoded.returncode, 0,
            "decode failed:\n" + decoded.stderr[-2000:],
        )
        self.assertIn("format: ghc-jvm-link version 2", decoded.stdout)
        rounded = subprocess.run(
            [str(binary), "roundtrip", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(
            rounded.returncode, 0,
            "roundtrip failed:\n" + rounded.stderr[-2000:],
        )
        self.assertEqual(
            rounded.stdout, FIXTURE.read_text(encoding="utf-8"),
            "roundtrip is not byte-identical to the pinned fixture",
        )

    # -- negative: malformed and adversarial inputs fail closed ----------

    def test_negative_synthetic_redundant_import_still_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "RedundantProbe.hs"
            mod.write_text(
                "module RedundantProbe (greet) where\n"
                "\n"
                "import System.IO (putStr)\n"
                "\n"
                "greet :: IO ()\n"
                "greet = putStr \"hi\"\n",
                encoding="utf-8",
            )
            BUILD_ROOT.mkdir(parents=True, exist_ok=True)
            objdir = Path(
                tempfile.mkdtemp(prefix="driver-main-syn-", dir=str(BUILD_ROOT))
            )
            cmd = [
                ghc_binary(),
                "--make",
                *LANE_FLAGS,
                "-outputdir",
                str(objdir),
                str(mod),
            ]
            proc = subprocess.run(
                cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT)
            )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("redundant", proc.stderr)
        self.assertIn("putStr", proc.stderr)

    def test_negative_corrupt_manifest_refused(self) -> None:
        try:
            binary = linkmeta_binary()
        except unittest.SkipTest as exc:
            self.skipTest(str(exc))
            return
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.link.json"
            bad.write_text("{broken json", encoding="utf-8")
            proc = subprocess.run(
                [str(binary), "decode", str(bad)],
                capture_output=True, text=True, timeout=120,
            )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("refused", proc.stderr)

    def test_negative_bad_usage_refused(self) -> None:
        try:
            binary = linkmeta_binary()
        except unittest.SkipTest as exc:
            self.skipTest(str(exc))
            return
        unknown = subprocess.run(
            [str(binary), "frobnicate", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(unknown.returncode, 0)
        self.assertIn("usage:", unknown.stderr)
        missing = subprocess.run(
            [str(binary), "decode", str(BUILD_ROOT / "no-such.link.json")],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(missing.returncode, 0)

    def test_negative_history_fallback_is_head(self) -> None:
        # Unknown markers resolve via the HEAD fallback, never empty.
        src = _head_source(MAIN, "marker that never appears 0xDEF")
        self.assertTrue(src)
        self.assertIn("module Main", src)


if __name__ == "__main__":
    unittest.main()

