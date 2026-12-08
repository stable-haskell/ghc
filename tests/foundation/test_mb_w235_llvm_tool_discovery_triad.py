#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""LLVM tool-discovery triad (lane ``mb-w235-llvm-tool-discovery``).

Owned scope: the LLVM tool-resolution blocks in
``native-hs/llvm/LlvmBitcodeWriterCheck.hs``,
``native-hs/llvm/CmmLlvmToBitcodeCheck.hs``,
``native-hs/llvm/LlvmProtoCheck.hs``,
``native-hs/llvm/MstgToLlvmBitcodeCheck.hs``,
``native-hs/llvm/MstgLlvmNofibHarness.hs``,
``native-hs/llvm/MstgLlvmBenchSuite.hs`` and
``native-hs/llvm/Adr0033FastccS390xCheck.hs``.

* regression: every check used to resolve LLVM tools to a hardcoded macOS
  Nix store path (``/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8``)
  and invoke it blindly, so on Linux (``x86_64-linux-9``, job-1662) the
  ``make check-llvm-bitcode`` run died with
  ``posix_spawnp: does not exist`` in ``LlvmBitcodeWriterCheck``. The fix
  resolves via ``LLVM21_BIN`` -> ``findExecutable`` on ``PATH`` -> the
  pinned store path ONLY when the binary exists there, and reports
  ``SKIP ... (tool absent)`` when the tool is absent everywhere. These
  legs fail on the pre-fix tree (bare store path invoked unconditionally;
  no ``SKIP`` path) and pass now: the built ``LlvmBitcodeWriterCheck``
  exits 0 with ``SKIP`` legs and no ``posix_spawnp`` text when every tool
  is absent, while the store hash survives only inside existence-checked
  ``pinned*`` fallbacks.
* positive (+): ``LLVM21_BIN`` override wins (staged tool dir is used and
  the ``bcanalyzer-21`` leg passes), and ``PATH`` discovery beats the
  hardcoded fallback (a stub earlier on ``PATH`` is invoked instead of the
  good pinned binary).
* negative (-): a corrupt ``llvm-bcanalyzer`` (nonzero exit) fails the leg
  closed -- ``FAIL``, nonzero exit, no crash -- instead of crashing the
  harness or silently passing.
"""

from __future__ import annotations

import os
import re
import shutil
import stat
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
BUILD_ROOT = ROOT / ".build" / "llvm-tool-discovery"
BIN_DIR = BUILD_ROOT / "bin"
OBJ_DIR = BUILD_ROOT / "obj-writer"

REPO_FLAGS = ["-O1", "-Wall", "-Werror"]

OWNED = [
    LLVM / "LlvmBitcodeWriterCheck.hs",
    LLVM / "CmmLlvmToBitcodeCheck.hs",
    LLVM / "LlvmProtoCheck.hs",
    LLVM / "MstgToLlvmBitcodeCheck.hs",
    LLVM / "MstgLlvmNofibHarness.hs",
    LLVM / "MstgLlvmBenchSuite.hs",
    LLVM / "Adr0033FastccS390xCheck.hs",
]

WRITER_MAIN = LLVM / "LlvmBitcodeWriterCheck.hs"

CRASH_MARKERS = ("posix_spawnp", "does not exist")


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def store_tool_dir(*names: str) -> Path | None:
    """First existing pinned-store bin dir carrying every named tool."""
    for cand in sorted(Path("/nix/store").glob("*-llvm-21.1.8")):
        bindir = cand / "bin"
        if all((bindir / name).is_file() for name in names):
            return bindir
    return None


def stage_tool_dir(dest: Path, tools: dict[str, Path]) -> Path:
    """Symlink real tools into a directory (an LLVM21_BIN override)."""
    dest.mkdir(parents=True, exist_ok=True)
    for name, real in tools.items():
        link = dest / name
        if link.is_symlink() or link.exists():
            link.unlink()
        link.symlink_to(real)
    return dest


def write_stub(path: Path, exit_code: int, stderr_text: str = "") -> Path:
    path.write_text(
        "#!/bin/sh\n"
        + (f'echo "{stderr_text}" >&2\n' if stderr_text else "")
        + f"exit {exit_code}\n",
        encoding="utf-8",
    )
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


def run_check(
    binary: Path, env: dict[str, str], timeout_s: int = 600
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary)],
        env=env,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=timeout_s,
    )


class LlvmToolDiscoveryTriad(unittest.TestCase):
    """Tool-resolution contract across the seven LLVM checks."""

    binary: Path = BIN_DIR / "LlvmBitcodeWriterCheck"

    @classmethod
    def setUpClass(cls) -> None:
        for path in OWNED:
            assert path.exists(), f"owned file missing: {path}"

    @classmethod
    def ensure_binary(cls) -> Path:
        """Build (once, cached) the writer check; skip when GHC is missing."""
        ghc = ghc_binary()
        BIN_DIR.mkdir(parents=True, exist_ok=True)
        OBJ_DIR.mkdir(parents=True, exist_ok=True)
        srcs = [WRITER_MAIN] + [
            LLVM / mod
            for mod in ("Bitstream.hs", "LlvmBitcodeAst.hs", "LlvmBitcodeWriter.hs")
        ]
        newest_src = max(p.stat().st_mtime for p in srcs)
        if cls.binary.exists() and cls.binary.stat().st_mtime >= newest_src:
            return cls.binary
        cmd = [
            ghc,
            "--make",
            *REPO_FLAGS,
            "-inative-hs/llvm",
            str(WRITER_MAIN),
            "-outputdir",
            str(OBJ_DIR),
            "-o",
            str(cls.binary),
        ]
        proc = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=900,
        )
        if proc.returncode != 0:
            raise unittest.SkipTest(
                f"could not build LlvmBitcodeWriterCheck under test "
                f"(exit {proc.returncode}):\n{proc.stderr[-2000:]}"
            )
        return cls.binary

    # -- Static pins (run everywhere, no tools needed) --------------------

    def test_static_resolvers_return_maybe(self) -> None:
        """Every owned check resolves tools to ``Maybe`` (never a bare path)."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertRegex(
                text,
                r"IO \(Maybe FilePath\)",
                f"{path.name}: tool resolution must return IO (Maybe FilePath)",
            )
            self.assertIn(
                "(tool absent)",
                text,
                f"{path.name}: absent tools must SKIP, never fail",
            )

    def test_static_store_hash_only_in_pinned_fallback(self) -> None:
        """``/nix/store`` literals survive only as existence-checked fallbacks.

        Every ``/nix/store`` occurrence must sit on a ``pinned*`` binding
        line, on the continuation line of one, or inside a ``--`` comment:
        no blind ``envDefault`` store default and no direct store spawn.
        """
        for path in OWNED:
            lines = path.read_text(encoding="utf-8").splitlines()
            for i, line in enumerate(lines):
                if "/nix/store" not in line:
                    continue
                prev = lines[i - 1] if i else ""
                ok = (
                    "pinned" in line.lower()
                    or "pinned" in prev.lower()
                    or line.lstrip().startswith("--")
                )
                self.assertTrue(
                    ok,
                    f"{path.name}:{i + 1}: /nix/store outside a pinned "
                    f"fallback or comment: {line.strip()[:120]}",
                )

    def test_static_no_unconditional_store_default(self) -> None:
        """No owned check defaults an env lookup straight at a store path."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertNotRegex(
                text,
                r'envDefault\s+"[A-Z_0-9]+"\s*\n?\s*"/nix/store',
                f"{path.name}: env default must not be a store path",
            )

    # -- Positive legs -----------------------------------------------------

    def test_plus_env_override_wins(self) -> None:
        """``LLVM21_BIN`` pointing at a staged dir runs the oracle legs."""
        real_dir = store_tool_dir("llvm-bcanalyzer", "llvm-dis", "opt")
        if real_dir is None:
            self.skipTest("no LLVM 21 store tools to stage an override from")
        staged = BUILD_ROOT / "staged-llvm21"
        stage_tool_dir(
            staged,
            {
                "llvm-bcanalyzer": real_dir / "llvm-bcanalyzer",
                "llvm-dis": real_dir / "llvm-dis",
                "opt": real_dir / "opt",
            },
        )
        staged16 = BUILD_ROOT / "staged-llvm16"
        real16 = store_tool_dir("llvm-dis")
        assert real16 is not None
        stage_tool_dir(staged16, {"llvm-dis": real16 / "llvm-dis"})
        env = dict(os.environ)
        env["LLVM21_BIN"] = str(staged)
        env["LLVM16_BIN"] = str(staged16)
        binary = self.ensure_binary()
        proc = run_check(binary, env)
        combined = proc.stdout + proc.stderr
        self.assertNotIn("SKIP modA bcanalyzer-21", proc.stdout)
        self.assertIn("PASS modA bcanalyzer-21", proc.stdout, combined[-3000:])
        self.assertEqual(proc.returncode, 0, combined[-3000:])

    def test_plus_path_discovery_beats_hardcoded_fallback(self) -> None:
        """A ``PATH`` stub is invoked instead of the good pinned fallback."""
        stub_dir = BUILD_ROOT / "stub-path"
        stub_dir.mkdir(parents=True, exist_ok=True)
        # Failing stub: proves the PATH copy ran (pinned fallback is good).
        write_stub(stub_dir / "llvm-bcanalyzer", 1, "stub bcanalyzer")
        env = dict(os.environ)
        env.pop("LLVM21_BIN", None)
        env.pop("LLVM16_BIN", None)
        env["PATH"] = str(stub_dir) + os.pathsep + env.get("PATH", "")
        binary = self.ensure_binary()
        proc = run_check(binary, env)
        combined = proc.stdout + proc.stderr
        self.assertIn("FAIL modA bcanalyzer-21", proc.stdout, combined[-3000:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, combined)

    # -- Negative legs -----------------------------------------------------

    def test_minus_corrupt_tool_fails_closed(self) -> None:
        """A corrupt ``llvm-bcanalyzer`` fails the leg closed, never crashes."""
        stub_dir = BUILD_ROOT / "stub-corrupt"
        stub_dir.mkdir(parents=True, exist_ok=True)
        write_stub(stub_dir / "llvm-bcanalyzer", 3, "corrupt bitcode")
        env = dict(os.environ)
        env.pop("LLVM21_BIN", None)
        env.pop("LLVM16_BIN", None)
        env["PATH"] = str(stub_dir) + os.pathsep + env.get("PATH", "")
        binary = self.ensure_binary()
        proc = run_check(binary, env)
        combined = proc.stdout + proc.stderr
        self.assertNotEqual(proc.returncode, 0, combined[-3000:])
        self.assertIn("FAIL modA bcanalyzer-21", proc.stdout, combined[-3000:])
        self.assertIn("CHECKS FAILED", proc.stdout, combined[-3000:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, combined)

    # -- Regression leg (job-1662) -----------------------------------------

    def test_regression_absent_tools_skip_without_posix_spawnp(self) -> None:
        """Bogus env dirs plus a clean PATH never crash with posix_spawnp.

        This is the job-1662 scenario: ``LLVM21_BIN``/``LLVM16_BIN`` point
        at macOS store paths that do not exist on Linux. Where the pinned
        fallback store is also absent (Linux), the legs SKIP and the run
        still exits 0; where it exists (macOS), the legs resolve through
        the fallback and run. Either way there is no ``posix_spawnp``
        crash and the run passes.
        """
        empty_path = BUILD_ROOT / "empty-path"
        empty_path.mkdir(parents=True, exist_ok=True)
        env = dict(os.environ)
        env["LLVM21_BIN"] = "/nonexistent-llvm21-w235"
        env["LLVM16_BIN"] = "/nonexistent-llvm16-w235"
        env["CLANG_BIN"] = "/nonexistent-w235/clang"
        env["NM_BIN"] = "/nonexistent-w235/nm"
        env["PATH"] = str(empty_path)
        binary = self.ensure_binary()
        proc = run_check(binary, env)
        combined = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, combined[-3000:])
        self.assertIn("ALL CHECKS PASSED", proc.stdout, combined[-3000:])
        if store_tool_dir("llvm-bcanalyzer", "llvm-dis", "opt") is None:
            self.assertIn("SKIP modA bcanalyzer-21 (tool absent)", proc.stdout)
        else:
            self.assertIn("PASS modA bcanalyzer-21", proc.stdout, combined[-3000:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, combined)


if __name__ == "__main__":
    unittest.main()
