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

Contract (See Note [LLVM tool discovery] in every owned file):
``*_BIN`` env entry wins, then an existing ``/nix/store`` pin, then
``PATH`` via ``findExecutable``, then an existing non-store system
fallback (``/usr/bin/clang``, ``/usr/bin/nm``), else ``Nothing`` (clean
``SKIP ... (tool absent)``). Store pins resolve BEFORE ``PATH``; system
defaults resolve AFTER ``PATH``.

* regression (task-87514): a ``ghc`` 9.8.4 on ``PATH`` plus an existing
  ``/nix/store/...-ghc-9.14`` pin MUST resolve to the pinned 9.14, never
  the ``PATH`` 9.8.4 (and likewise LLVM 21 on ``PATH`` must never
  hijack the pinned LLVM 16 oracle). The pre-fix tree resolved
  ``env -> PATH -> pinned``, so ``nix develop`` ``PATH`` entries
  (``ghc-9.8.4``, LLVM 21) shadowed the pinned oracles and
  ``make check-llvm-bitcode`` failed with ``FAIL feature: stdout
  matches native oracle byte-for-byte`` / ``FAIL thinlto``. These legs
  fail on the pre-fix tree (``searchPath``-before-pinned resolvers, no
  store/system split) and pass now.
* positive (+): ``*_BIN`` env overrides beat everything (staged tool dir
  is used); an existing store pin beats a ``PATH`` hijack stub; where a
  macOS ``/nix/store`` hash is absent (Linux) resolution still falls
  through to ``PATH`` (``findExecutable`` retained in every resolver);
  non-store ``clang``/``nm`` defaults prefer a Nix ``PATH`` entry over
  ``/usr/bin/*``.
* negative (-): a corrupt tool reached through resolution fails the leg
  closed (``FAIL``, nonzero exit, no crash); missing everywhere skips
  cleanly (``SKIP ... (tool absent)``, exit 0, no ``posix_spawnp``).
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

# Files pinning the GHC 9.14 oracle behind GHC_BIN/NATIVE_GHC: the exact
# task-87514 hijack surface (PATH ghc-9.8.4 vs pinned ghc-9.14).
GHC_PINNED = [
    LLVM / "CmmLlvmToBitcodeCheck.hs",
    LLVM / "MstgToLlvmBitcodeCheck.hs",
    LLVM / "MstgLlvmNofibHarness.hs",
    LLVM / "MstgLlvmBenchSuite.hs",
]

# Files with non-store system defaults that must resolve AFTER PATH.
SYSTEM_PINNED = [
    LLVM / "LlvmBitcodeWriterCheck.hs",
    LLVM / "LlvmProtoCheck.hs",
    LLVM / "MstgLlvmBenchSuite.hs",
]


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


_PINNED_LLVM21_RE = re.compile(r'pinnedLLVM21Dir\s*=\s*"([^"]+)"')


def pinned_llvm21_dir() -> str:
    """Exact LLVM 21 store pin the writer check resolves before ``PATH``.

    Read from ``LlvmBitcodeWriterCheck.hs`` (single source of truth) so
    the test tracks the ``pinnedLLVM21Dir`` the binary consults
    (task-87514). On ``x86_64-linux-9`` this Darwin path is absent and
    the binary falls through to ``PATH`` by design.
    """
    match = _PINNED_LLVM21_RE.search(WRITER_MAIN.read_text(encoding="utf-8"))
    return match.group(1) if match else ""


def pinned_store_present(pinned_dir: str) -> bool:
    """Guarded existence probe for the pinned Darwin store dir (job-1679).

    ``pathlib`` lets ``EACCES`` propagate out of ``is_dir()``; fail
    closed to ``False`` so an unreadable parent can never abort the
    suite (``test_linux9_ghcup_perm_triad`` stays clean).
    """
    try:
        return Path(pinned_dir).is_dir()
    except OSError:
        return False


def store_clang() -> Path | None:
    """A real ``clang`` from the Nix store (auxiliary link legs).

    The regression scenario strips ``PATH`` to ``/usr/bin:/bin``; under
    ``nix develop`` the macOS ``/usr/bin/clang`` xcrun shim cannot work
    with such a bare ``PATH`` (``DEVELOPER_DIR`` points at the Nix
    Apple SDK), so the harness points ``CLANG_BIN`` straight at a real
    store wrapper when one exists.
    """
    cands = sorted(Path("/nix/store").glob("*-clang-wrapper-21.1.8"))
    for cand in cands:
        clang = cand / "bin" / "clang"
        if clang.is_file():
            return clang
    return None


def ambient_nm() -> str | None:
    """Absolute path of a working ``nm`` from the ambient ``PATH``.

    Resolved before the harness strips ``PATH``; GNU/CCTOOLS ``nm``
    and ``llvm-nm`` are real binaries that keep working with a bare
    ``PATH``, unlike the macOS xcrun shim.
    """
    found = shutil.which("llvm-nm") or shutil.which("nm")
    return found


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


def resolver_region(text: str) -> str:
    """Source slice holding the tool-resolution blocks."""
    marks = [m.start() for m in re.finditer(
        r"resolveToolDir ::|resolveBinIn ::", text)]
    if not marks:
        return ""
    return text[min(marks):]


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

    def test_static_pinned_store_resolves_before_path(self) -> None:
        """Regression (task-87514): the resolvers check the existing store
        pin BEFORE consulting ``PATH``.

        The pre-fix tree named its fallback ``searchPath`` and consulted
        ``PATH`` first, letting ``nix develop`` ``PATH`` entries
        (``ghc-9.8.4``, LLVM 21) shadow the pinned ``ghc-9.14``/LLVM 16
        oracles. The fixed tree routes ``env -> checkPinned ->
        checkPath`` with no ``searchPath`` remnant.
        """
        for path in OWNED:
            region = resolver_region(path.read_text(encoding="utf-8"))
            self.assertTrue(
                region,
                f"{path.name}: no resolver block found",
            )
            self.assertNotIn(
                "searchPath",
                region,
                f"{path.name}: PATH-first searchPath remnant; pinned "
                f"store must resolve before PATH (task-87514)",
            )
            self.assertIn(
                "checkPinned",
                region,
                f"{path.name}: missing pinned-first checkPinned stage",
            )

    def test_static_store_system_split(self) -> None:
        """``/nix/store`` pins resolve before ``PATH``; non-store system
        defaults resolve after ``PATH``.

        Every ``resolveToolFile`` must branch on whether the pin is a
        versioned store path, so Linux runners without the macOS store
        hash still fall through to ``PATH`` while ``ghc-9.8.4`` on
        ``PATH`` can never beat an existing ``ghc-9.14`` store pin.
        """
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertIn(
                '"/nix/store/" `isPrefixOf` pinned',
                text,
                f"{path.name}: resolveToolFile must split store pins "
                f"(before PATH) from system defaults (after PATH)",
            )

    def test_static_system_pins_resolve_after_path(self) -> None:
        """Positive (+): ``/usr/bin/*`` defaults lose to a Nix ``PATH`` entry.

        Files pinning a non-store fallback must consult ``PATH`` first
        (``| otherwise = checkPath``) and only then the system path.
        """
        for path in SYSTEM_PINNED:
            text = path.read_text(encoding="utf-8")
            self.assertIn(
                "/usr/bin/",
                text,
                f"{path.name}: expected a /usr/bin system default",
            )
            self.assertIn(
                "| otherwise = checkPath",
                text,
                f"{path.name}: system default must resolve after PATH",
            )

    def test_static_path_fallback_retained(self) -> None:
        """Positive (+): ``findExecutable`` survives in every resolver, so a
        Linux runner without the macOS store hash still resolves tools
        from ``PATH`` instead of failing."""
        for path in OWNED:
            region = resolver_region(path.read_text(encoding="utf-8"))
            self.assertIn(
                "findExecutable",
                region,
                f"{path.name}: PATH fallback must be retained for "
                f"Linux runners without the macOS store hash",
            )

    def test_static_ghc_pins_use_store_first_resolution(self) -> None:
        """Regression (task-87514), GHC leg: every file pinning the
        ``ghc-9.14`` oracle documents the hijack fix and routes its
        ``GHC_BIN``/``NATIVE_GHC`` file through the store-before-``PATH``
        ``resolveToolFile``."""
        for path in GHC_PINNED:
            text = path.read_text(encoding="utf-8")
            self.assertIn(
                "pinnedGhcFile",
                text,
                f"{path.name}: expected the pinned ghc-9.14 oracle",
            )
            self.assertIn(
                "task-87514",
                text,
                f"{path.name}: resolver must cite the PATH-hijack "
                f"regression (task-87514)",
            )
            region = resolver_region(text)
            self.assertNotIn(
                "searchPath",
                region,
                f"{path.name}: PATH-first searchPath remnant near the "
                f"ghc-9.14 pin (task-87514)",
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

    def test_plus_pinned_store_beats_path_hijack(self) -> None:
        """Regression (task-87514), LLVM leg: a failing ``llvm-bcanalyzer``
        stub earlier on ``PATH`` MUST NOT shadow the good pinned store
        binary -- the ``modA bcanalyzer-21`` leg still passes.

        This is the same bug class as the reported ``ghc-9.8.4``/LLVM 21
        hijack: pre-fix ``PATH``-first resolution ran the stub and the
        leg failed; post-fix the existing store pin wins.

        On hosts lacking the exact pinned Darwin store path
        (``x86_64-linux-9``) the binary falls through to ``PATH`` by
        design, so there is no pin to defend: skip instead of running
        the hijack stub (job-1679).
        """
        if not pinned_store_present(pinned_llvm21_dir()):
            self.skipTest("pinned LLVM 21 store path absent on this host")
        stub_dir = BUILD_ROOT / "stub-hijack-path"
        stub_dir.mkdir(parents=True, exist_ok=True)
        # Failing stub: proves whether the PATH copy ran (pinned is good).
        write_stub(stub_dir / "llvm-bcanalyzer", 1, "hijack stub")
        env = dict(os.environ)
        env.pop("LLVM21_BIN", None)
        env.pop("LLVM16_BIN", None)
        env["PATH"] = str(stub_dir) + os.pathsep + env.get("PATH", "")
        binary = self.ensure_binary()
        proc = run_check(binary, env)
        combined = proc.stdout + proc.stderr
        self.assertIn("PASS modA bcanalyzer-21", proc.stdout, combined[-3000:])
        self.assertEqual(proc.returncode, 0, combined[-3000:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, combined)

    def test_regression_absent_pin_fails_closed_and_no_fold(self) -> None:
        """Regression (job-1679): absent pin fails closed; zero ``foldl'``.

        Positive: the exact ``pinnedLLVM21Dir`` parses from the writer
        check (single source of truth, never a stale copy).
        Negative: the guarded probe fails closed (``False``, never a
        raise) on a missing store path, so the hijack leg above skips
        on ``x86_64-linux-9`` instead of running the ``PATH`` stub.
        Regression: ``MstgToWasmGc.hs`` carries zero ``foldl'`` tokens
        (total strict explicit tail recursion, byte-identical).
        """
        pinned = pinned_llvm21_dir()
        self.assertTrue(pinned, "pinnedLLVM21Dir must parse from the writer check")
        self.assertTrue(pinned.startswith("/nix/store/"))
        self.assertFalse(pinned_store_present("/nonexistent-w235-llvm21/bin"))
        wasmgc = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
        self.assertNotIn("foldl'", wasmgc.read_text(encoding="utf-8"))

    # -- Negative legs -----------------------------------------------------

    def test_minus_corrupt_tool_fails_closed(self) -> None:
        """A corrupt ``llvm-bcanalyzer`` fails the leg closed, never crashes.

        Staged through ``LLVM21_BIN`` (env overrides beat the good pinned
        store copy, by design) so the corrupt binary is genuinely
        resolved and executed.
        """
        stub_dir = BUILD_ROOT / "stub-corrupt"
        stub_dir.mkdir(parents=True, exist_ok=True)
        write_stub(stub_dir / "llvm-bcanalyzer", 3, "corrupt bitcode")
        for name in ("llvm-dis", "opt"):
            real = shutil.which(name)
            if real is not None:
                link = stub_dir / name
                if link.is_symlink() or link.exists():
                    link.unlink()
                link.symlink_to(real)
        env = dict(os.environ)
        env["LLVM21_BIN"] = str(stub_dir)
        env.pop("LLVM16_BIN", None)
        binary = self.ensure_binary()
        proc = run_check(binary, env)
        combined = proc.stdout + proc.stderr
        self.assertNotEqual(proc.returncode, 0, combined[-3000:])
        self.assertIn("FAIL modA bcanalyzer-21", proc.stdout, combined[-3000:])
        self.assertIn("CHECKS FAILED", proc.stdout, combined[-3000:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, combined)

    # -- Regression leg (job-1662, still green under the new order) --------

    def test_regression_absent_tools_skip_without_posix_spawnp(self) -> None:
        """Bogus env dirs plus a clean PATH never crash with posix_spawnp.

        This is the job-1662 scenario: ``LLVM21_BIN``/``LLVM16_BIN`` point
        at macOS store paths that do not exist on Linux. Where the pinned
        fallback store is also absent (Linux), the legs SKIP and the run
        still exits 0; where it exists (macOS), the legs resolve through
        the pinned-first fallback and run. Either way there is no
        ``posix_spawnp`` crash and the run passes.
        """
        # A bare system PATH, free of any Nix store entry: the job-1662
        # scenario needs LLVM store tools ABSENT from PATH, but a totally
        # empty PATH breaks the macOS /usr/bin/clang xcrun shim (which
        # the system-pin fallback legitimately resolves to), so the
        # harness keeps /usr/bin:/bin only and points the auxiliary
        # link legs at real tools by absolute path (env overrides, which
        # by design beat every fallback) wherever the store provides
        # them; where it does not, those legs SKIP like the LLVM ones.
        env = dict(os.environ)
        env["LLVM21_BIN"] = "/nonexistent-llvm21-w235"
        env["LLVM16_BIN"] = "/nonexistent-llvm16-w235"
        clang = store_clang()
        env["CLANG_BIN"] = str(clang) if clang is not None else "/nonexistent-w235/clang"
        nm = ambient_nm()
        env["NM_BIN"] = nm if nm is not None else "/nonexistent-w235/nm"
        env["PATH"] = "/usr/bin:/bin"
        binary = self.ensure_binary()
        proc = run_check(binary, env)
        combined = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, combined[-3000:])
        self.assertIn("ALL CHECKS PASSED", proc.stdout, combined[-3000:])
        if "SKIP modA bcanalyzer-21 (tool absent)" in proc.stdout:
            pass  # Linux: no store tools anywhere -> clean SKIP.
        else:
            self.assertIn(
                "PASS modA bcanalyzer-21", proc.stdout, combined[-3000:]
            )
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, combined)


if __name__ == "__main__":
    unittest.main()
