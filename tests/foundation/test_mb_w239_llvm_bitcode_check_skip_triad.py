# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w239): LLVM bitcode dead-strip skip-propagation fix.

RCA (``x86_64-linux-9`` job-1674, ``make check-llvm-bitcode``)::

    SKIP modB exit (tool absent)
    FAIL modB dead-strip dead_helper

``clangBin <- resolveToolFile "CLANG_BIN" "/usr/bin/clang"`` returned
``Nothing`` on NixOS (no ``/usr/bin/clang``), so ``checkExit Nothing`` skipped
linking ``tmpRoot ++ "/modB"`` — but ``checkDeadStrip`` gated ONLY on ``nmBin``
(``Just ...`` on that runner), ran ``nm`` on the never-linked ``modB``
executable, got ``ExitFailure 1``, and misreported a tool-absence SKIP as a
dead-strip FAIL.

Fix (owned files ``native-hs/llvm/`` only):

* ``LlvmBitcodeWriterCheck.checkDeadStrip`` now takes ``(clangBin, nmBin)``:
  SKIP only when ``clangBin`` is ``Nothing`` (link intentionally skipped);
  ``(Just _, Nothing)`` SKIPs (``nm`` absent); ``(Just _, Just _)`` with a
  missing ``exe`` fails closed (link failure), otherwise ``nm`` enforcement
  runs unchanged (macOS ``PASS modB dead-strip dead_helper`` preserved).
  See Note [Dead-strip skip propagation].
* ``MstgToLlvmBitcodeCheck`` resolves ``nmBin`` via
  ``resolveToolFile "NM_BIN" "/usr/bin/nm"`` (no more hardcoded
  ``"/usr/bin/nm"`` that does not exist on NixOS), threads it through
  ``multiThinLtoTest`` as ``Maybe FilePath``: missing ``app`` still fails
  closed (link was attempted — every tool resolved), absent ``nm`` SKIPs,
  present ``nm`` enforces ``unusedDead``/``hotAdd`` stripping unchanged.
  See Note [ThinLTO dead-strip nm gate].

Follow-up (``x86_64-linux-9`` job-1677): GNU ``ld`` rejects the Mach-O
``-dead_strip`` spelling (``unable to disambiguate: -dead_strip``), so
``linkExe`` now selects flags by ``System.Info.os`` (``darwin`` keeps
``-Wl,-dead_strip``; ELF uses ``-Wl,--gc-sections`` plus
``-ffunction-sections``/``-fdata-sections`` so the unreferenced
``dead_helper`` section is collectable), ``CmmLlvmToBitcodeCheck``
thinlto ``ok6`` gates its ``-optl-Wl,...`` flag the same way, and the
live ``PASS modB dead-strip`` assertion is OS-aware: ``darwin`` (or any
clang-present run) still enforces ``PASS``, while a tool-absent
non-Darwin run honestly reports ``SKIP modB dead-strip (tool absent)``.
``MstgToLlvmBitcodeCheck`` needs no linker-flag change: it delegates
linking to the driver binary and never passes ``-Wl,...`` itself.

Triad layout (INV-QUAL-007), pre-fix material extracted from the pinned base
commit below (never ``HEAD`` — ``HEAD`` advances when this slice lands):

* regression: the pre-fix ``checkDeadStrip`` gated only on ``nmBin`` (proved
  from the pinned tree) and live ``nm`` on a never-linked ``modB`` path exits
  nonzero — the exact old FAIL mechanism;
* positive (+): strict ``-Wall -Werror -Wcompat ...`` builds of both owned
  checks, live ``make check-llvm-bitcode`` passing with
  ``PASS modB dead-strip dead_helper`` enforced, plus a strict-clean
  truth-table simulation of the repaired ``(clangBin, nmBin)`` contract
  anchored by source-contract pins on the real implementation;
* negative (-): ``clangBin = Just`` + missing ``exe`` (link failure) and
  ``exe`` keeping ``dead_helper`` (real ``clang``/``nm`` object proof) both
  fail closed — never a silent SKIP.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
WRITER_SRC = LLVM / "LlvmBitcodeWriterCheck.hs"
MSTG_SRC = LLVM / "MstgToLlvmBitcodeCheck.hs"

# Pinned pre-fix base for every pre-fix extraction (never HEAD).
BASE_COMMIT = "dac28315aa630cf89a46034008876d041f1cba20"

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300
MAKE_TIMEOUT = 1500


def run_capture(argv: list[str], timeout_s: int,
                cwd: Path | None = None,
                env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout_s,
                              cwd=str(cwd) if cwd else None,
                              env=env)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def decode(out: bytes | None) -> str:
    return (out or b"").decode("utf-8", "replace")


def dead_strip_outcome_ok(output: str, platform: str,
                           clang_present: bool) -> bool:
    """OS-aware dead-strip contract (x86_64-linux-9 job-1677 follow-up).

    ``darwin`` always enforces: the link leg runs, so ``PASS modB
    dead-strip dead_helper`` is required. Off-Darwin, ``PASS`` is
    required when clang is present (the ``--gc-sections`` leg ran),
    while a tool-absent run may honestly report ``SKIP modB dead-strip
    (tool absent)`` instead. Anything else (FAIL, missing leg) is False.
    """
    if "PASS modB dead-strip dead_helper" in output:
        return True
    if platform == "darwin":
        return False
    return ((not clang_present)
            and ("SKIP modB dead-strip (tool absent)" in output))


def _safe_is_file(path: Path) -> bool:
    # Host store parents may be unreadable (e.g. /root/.ghcup for
    # non-root): fail closed per candidate, never raise.
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    import glob as _glob
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def find_ghc_914() -> str | None:
    env = os.environ.get("PINNED_GHC")
    if env and _safe_is_file(Path(env)):
        return env
    cands = _safe_glob(
        "/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    for cand in cands:
        if _safe_is_file(Path(cand)):
            return cand
    which = shutil.which("ghc")
    if which:
        proc = run_capture([which, "--version"], 60)
        if "9.14" in decode(proc.stdout):
            return which
    return None


def find_ghc_984() -> str | None:
    cands = _safe_glob("/nix/store/*-ghc-9.8.4/bin/ghc")
    for cand in cands:
        if _safe_is_file(Path(cand)):
            return cand
    return None


def show_at_base(rel: str) -> str:
    proc = run_capture(
        ["git", "-C", str(ROOT), "show", BASE_COMMIT + ":" + rel], 120)
    if proc.returncode != 0:
        raise AssertionError(
            "cannot extract %s at pinned %s:\n%s"
            % (rel, BASE_COMMIT, decode(proc.stderr)[-2000:]))
    return decode(proc.stdout)


# Truth-table simulation of the repaired (clangBin, nmBin) contract.
# Each scenario prints one line: SKIP/PASS/FAIL plus the Bool outcome.
# The table is anchored to the real implementation by
# test_positive_repaired_contract_pins (source pins) and the live
# enforce path (make check-llvm-bitcode) — it is a simulation, not the
# product leg itself.
_PROBE_BIN: str | None = None


SKIP_PROBE_SRC = r"""
module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

-- Mirrors the repaired checkDeadStrip nesting: clang gate first, then the
-- nm gate, then the exe-exists fail-closed gate, then nm enforcement.
decide :: Bool -> Bool -> Bool -> Bool -> (String, Bool)
decide haveClang haveNm exeOk stripped
  | not haveClang = ("SKIP", True)
  | not haveNm = ("SKIP", True)
  | not exeOk = ("FAIL", False)
  | stripped = ("PASS", True)
  | otherwise = ("FAIL", False)

scenario :: String -> IO (String, Bool)
scenario want = case want of
  "skip-no-clang" -> return (decide False True False False)
  "skip-no-nm" -> return (decide True False True True)
  "fail-missing-exe" -> return (decide True True False False)
  "pass-stripped" -> return (decide True True True True)
  "fail-kept" -> return (decide True True True False)
  _ -> do
    hPutStrLn stderr ("unknown scenario: " ++ want)
    exitWith (ExitFailure 2)

main :: IO ()
main = do
  args <- getArgs
  want <- case args of
    [s] -> return s
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO"
      exitWith (ExitFailure 2)
  (tag, ok) <- scenario want
  putStrLn (tag ++ " " ++ show ok)
"""


class W239SkipTriad(unittest.TestCase):
    @classmethod
    def _ghc(cls, test: unittest.TestCase) -> str:
        ghc = find_ghc_914()
        if ghc is None:
            test.skipTest("pinned GHC 9.14 unavailable")
        assert ghc is not None
        return ghc

    @classmethod
    def _probe(cls, test: unittest.TestCase) -> str:
        global _PROBE_BIN
        if _PROBE_BIN is not None:
            return _PROBE_BIN
        ghc = cls._ghc(test)
        work = tempfile.mkdtemp(prefix="mb-w239-skip-")
        src = Path(work) / "SkipProbe.hs"
        src.write_text(SKIP_PROBE_SRC, encoding="utf-8")
        objdir = Path(work) / "build"
        objdir.mkdir()
        binary = Path(work) / "probe"
        proc = run_capture(
            [ghc] + STRICT_FLAGS + ["--make", str(src),
             "-outputdir", str(objdir), "-o", str(binary)],
            BUILD_TIMEOUT, cwd=ROOT)
        test.assertEqual(
            proc.returncode, 0,
            "skip truth-table probe must be strict-clean:\n%s"
            % decode(proc.stderr)[-3000:])
        _PROBE_BIN = str(binary)
        assert _PROBE_BIN is not None
        return _PROBE_BIN

    def _run_probe(self, scenario: str) -> str:
        binary = self._probe(self)
        proc = run_capture([binary, scenario], RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0, decode(proc.stderr)[-2000:])
        return decode(proc.stdout).strip()

    # -- base pin ------------------------------------------------------

    def test_00_base_commit_exists(self) -> None:
        proc = run_capture(
            ["git", "-C", str(ROOT), "cat-file", "-t", BASE_COMMIT], 60)
        self.assertEqual(proc.returncode, 0, decode(proc.stderr)[-1000:])
        self.assertEqual(decode(proc.stdout).strip(), "commit")

    # -- regression: pre-fix code gated only on nmBin ------------------

    def test_regression_prefix_gated_only_on_nm(self) -> None:
        old = show_at_base("native-hs/llvm/LlvmBitcodeWriterCheck.hs")
        # Pre-fix signature took only the nm tool ...
        self.assertIn(
            "checkDeadStrip :: Maybe FilePath -> String -> String -> IO Bool",
            old)
        self.assertIn("checkDeadStrip Nothing name _ = do", old)
        self.assertIn("checkDeadStrip (Just nmBin) name sym = do", old)
        # ... and the call site passed no clang gate ...
        self.assertIn('checkDeadStrip nmBin "modB" "dead_helper"', old)
        # ... with no exe-exists fail-closed gate anywhere near it.
        self.assertNotIn("missing link output for dead-strip", old)
        self.assertNotIn("checkDeadStrip clangBin nmBin", old)

    def test_regression_base_linkexe_unconditional_dead_strip(self) -> None:
        """Pre-fix linkExe passed -dead_strip on every OS (job-1677 ld)."""
        old = show_at_base("native-hs/llvm/LlvmBitcodeWriterCheck.hs")
        self.assertIn(
            'runTool clangBin ["-O2", "-Wl,-dead_strip", bc, "-o", exe]',
            old)
        self.assertNotIn("linkFlagsFor", old)
        self.assertNotIn('os == "darwin"', old)

    def test_regression_old_assert_rejects_skip_transcript(self) -> None:
        """The old unconditional assertIn(PASS) fails a tool-absent run."""
        skip_transcript = "SKIP modB dead-strip (tool absent)\n"
        with self.assertRaises(AssertionError):
            self.assertIn("PASS modB dead-strip dead_helper",
                          skip_transcript)
        # ... while the OS-aware contract accepts it off-Darwin ...
        self.assertTrue(
            dead_strip_outcome_ok(skip_transcript, "linux", False))
        # ... and still rejects it on darwin.
        self.assertFalse(
            dead_strip_outcome_ok(skip_transcript, "darwin", False))

    def test_regression_nm_on_absent_exe_fails(self) -> None:
        """Live mechanism of the job-1674 FAIL: nm on a never-linked exe."""
        nm = shutil.which("nm") or "/usr/bin/nm"
        with tempfile.TemporaryDirectory(prefix="mb-w239-absent-") as work:
            missing = str(Path(work) / "modB")
            proc = run_capture([nm, missing], RUN_TIMEOUT)
            self.assertNotEqual(
                proc.returncode, 0,
                "nm on a never-linked exe must exit nonzero (the old "
                "checkDeadStrip (Just nmBin) path turned this into "
                "FAIL modB dead-strip dead_helper)")

    # -- positive (+) --------------------------------------------------

    def test_positive_repaired_contract_pins(self) -> None:
        """The real implementation implements exactly the simulated table."""
        writer = WRITER_SRC.read_text(encoding="utf-8")
        self.assertIn("Note [Dead-strip skip propagation]", writer)
        self.assertIn("See Note [Dead-strip skip propagation]", writer)
        # clang gate first: SKIP only when the link tool is absent ...
        self.assertIn("checkDeadStrip Nothing _ name _ = do", writer)
        # ... nm-absent SKIP with present clang ...
        self.assertIn("checkDeadStrip (Just _) Nothing name _ = do", writer)
        # ... missing-exe fail-closed branch (never SKIP) ...
        self.assertIn("exeOk <- doesFileExist exe", writer)
        self.assertIn("missing link output for dead-strip", writer)
        # ... call site threads the clang gate ...
        self.assertIn('checkDeadStrip clangBin nmBin "modB" "dead_helper"',
                      writer)
        mstg = MSTG_SRC.read_text(encoding="utf-8")
        self.assertIn("Note [ThinLTO dead-strip nm gate]", mstg)
        self.assertIn('nmBin = resolveToolFile "NM_BIN" "/usr/bin/nm"', mstg)
        self.assertIn("multiThinLtoTest drv l21 l16 clang fe ghc mNm", mstg)
        self.assertNotIn('runCapture "/usr/bin/nm"', mstg)
        self.assertIn("(tool absent)", mstg)

    def test_positive_strict_builds(self) -> None:
        ghc = self._ghc(self)
        with tempfile.TemporaryDirectory(prefix="mb-w239-strict-") as work:
            obj = Path(work) / "obj"
            obj.mkdir()
            out = Path(work) / "writer-check"
            proc = run_capture(
                [ghc] + STRICT_FLAGS + ["-inative-hs/llvm", "--make",
                 "native-hs/llvm/LlvmBitcodeWriterCheck.hs",
                 "-outputdir", str(obj), "-o", str(out)],
                BUILD_TIMEOUT, cwd=ROOT)
            self.assertEqual(
                proc.returncode, 0,
                "writer check must be strict-clean on GHC 9.14:\n%s"
                % decode(proc.stderr)[-3000:])
        ghc98 = find_ghc_984()
        if ghc98 is None:
            self.skipTest("GHC 9.8.4 unavailable for the dual-GHC pin")
        with tempfile.TemporaryDirectory(prefix="mb-w239-strict98-") as work:
            obj = Path(work) / "obj"
            obj.mkdir()
            out = Path(work) / "writer-check-98"
            proc = run_capture(
                [ghc98] + STRICT_FLAGS + ["-inative-hs/llvm", "--make",
                 "native-hs/llvm/LlvmBitcodeWriterCheck.hs",
                 "-outputdir", str(obj), "-o", str(out)],
                BUILD_TIMEOUT, cwd=ROOT)
            self.assertEqual(
                proc.returncode, 0,
                "writer check must be strict-clean on GHC 9.8.4:\n%s"
                % decode(proc.stderr)[-3000:])

    def test_positive_check_llvm_bitcode_passes(self) -> None:
        env = dict(os.environ)
        env["JAVA_HOME"] = os.environ.get("JAVA_HOME", "")
        proc = run_capture(["make", "check-llvm-bitcode"], MAKE_TIMEOUT,
                           cwd=ROOT, env=env)
        body = decode(proc.stdout)[-6000:]
        self.assertEqual(
            proc.returncode, 0,
            "make check-llvm-bitcode must pass:\n%s\n%s"
            % (body, decode(proc.stderr)[-3000:]))
        # OS-aware dead-strip enforcement (job-1677): darwin (or any
        # clang-present run) requires the PASS leg; a tool-absent
        # non-Darwin run honestly reports SKIP instead.
        out = decode(proc.stdout)
        self.assertTrue(
            dead_strip_outcome_ok(
                out, sys.platform, shutil.which("clang") is not None),
            "dead-strip leg must be PASS (or an honest tool-absent SKIP "
            "off-Darwin):\n%s" % out[-3000:])

    def test_positive_linker_flag_selection_pins(self) -> None:
        """linkFlagsFor: darwin -> -dead_strip, ELF -> --gc-sections."""
        writer = WRITER_SRC.read_text(encoding="utf-8")
        self.assertIn("Note [OS-specific dead-strip link flags]", writer)
        self.assertIn("See Note [OS-specific dead-strip link flags]", writer)
        self.assertIn("import System.Info (os)", writer)
        self.assertIn("linkFlagsFor :: String -> [String]", writer)
        self.assertRegex(
            writer,
            r'\|\s*hostOs\s*==\s*"darwin"\s*=\s*\["-O2",\s*"-Wl,-dead_strip"\]')
        self.assertRegex(
            writer,
            r'\|\s*otherwise\s*=\s*\["-O2",\s*"-ffunction-sections",'
            r'\s*"-fdata-sections",\s*"-Wl,--gc-sections"\]')
        self.assertIn("runTool clangBin (linkFlagsFor os ++ [bc,", writer)

    def test_positive_linker_flag_cmm_pins(self) -> None:
        """Cmm thinlto ok6 gates its -optl-Wl flag on os, like linkExe."""
        cmm = (LLVM / "CmmLlvmToBitcodeCheck.hs").read_text(encoding="utf-8")
        self.assertIn("import System.Info (os)", cmm)
        self.assertIn('os == "darwin"', cmm)
        self.assertIn('"-Wl,--gc-sections"', cmm)
        self.assertIn('"-optl" ++ stripFlag', cmm)
        self.assertNotIn('"-optl-Wl,-dead_strip"', cmm)

    def test_positive_dead_strip_outcome_matrix(self) -> None:
        """OS-aware PASS/SKIP matrix for the dead-strip leg."""
        good_pass = "PASS modB dead-strip dead_helper\n"
        good_skip = "SKIP modB dead-strip (tool absent)\n"
        # darwin always enforces PASS ...
        self.assertTrue(dead_strip_outcome_ok(good_pass, "darwin", True))
        self.assertFalse(dead_strip_outcome_ok(good_skip, "darwin", False))
        # ... off-Darwin PASS-with-clang is enforced ...
        self.assertTrue(dead_strip_outcome_ok(good_pass, "linux", True))
        # ... while tool-absent SKIP is honest.
        self.assertTrue(dead_strip_outcome_ok(good_skip, "linux", False))

    def test_positive_skip_simulated_no_clang(self) -> None:
        """(clangBin=Nothing, nmBin=Just _) on absent exe SKIPs cleanly."""
        self.assertEqual(self._run_probe("skip-no-clang"), "SKIP True")

    def test_positive_skip_simulated_no_nm(self) -> None:
        """(clangBin=Just _, nmBin=Nothing) SKIPs cleanly (tool absent)."""
        self.assertEqual(self._run_probe("skip-no-nm"), "SKIP True")

    def test_positive_enforce_simulated_stripped(self) -> None:
        """Both tools present + stripped exe enforces PASS (macOS path)."""
        self.assertEqual(self._run_probe("pass-stripped"), "PASS True")

    # -- negative (-) --------------------------------------------------

    def test_negative_missing_exe_fails_closed(self) -> None:
        """clangBin=Just + missing exe (link failure) is FAIL, never SKIP."""
        self.assertEqual(self._run_probe("fail-missing-exe"), "FAIL False")

    def test_negative_no_unconditional_dead_strip_link(self) -> None:
        """The unconditional GNU-ld-breaking link command is gone."""
        writer = WRITER_SRC.read_text(encoding="utf-8")
        self.assertNotIn(
            'runTool clangBin ["-O2", "-Wl,-dead_strip", bc, "-o", exe]',
            writer)
        # MstgToLlvmBitcodeCheck.hs delegates linking to the driver binary:
        # it must not gain its own unconditional dead-strip link flag.
        mstg = MSTG_SRC.read_text(encoding="utf-8")
        self.assertNotIn('"-optl-Wl,-dead_strip"', mstg)
        self.assertNotIn("linkFlagsFor", mstg)

    def test_negative_dead_strip_outcome_rejects(self) -> None:
        """FAIL legs and dishonest SKIP claims stay failures."""
        good_skip = "SKIP modB dead-strip (tool absent)\n"
        self.assertFalse(dead_strip_outcome_ok(
            "FAIL modB dead-strip dead_helper\n", "linux", True))
        self.assertFalse(dead_strip_outcome_ok("", "linux", False))
        # A SKIP transcript cannot vindicate a run where clang resolved.
        self.assertFalse(dead_strip_outcome_ok(good_skip, "linux", True))
        self.assertFalse(dead_strip_outcome_ok("", "darwin", True))

    def test_negative_surviving_symbol_fails_closed(self) -> None:
        """An exe keeping dead_helper is FAIL — proved with real clang/nm."""
        clang = shutil.which("clang")
        nm = shutil.which("nm") or "/usr/bin/nm"
        if clang is None:
            self.skipTest("clang unavailable for the kept-symbol proof")
        with tempfile.TemporaryDirectory(prefix="mb-w239-kept-") as work:
            src = Path(work) / "kept.c"
            src.write_text(
                "int dead_helper(void) { return 1; }\n"
                "int main(void) { return 0; }\n", encoding="utf-8")
            obj = Path(work) / "kept.o"
            proc = run_capture([clang, "-O2", "-c", str(src), "-o", str(obj)],
                               RUN_TIMEOUT)
            self.assertEqual(
                proc.returncode, 0, decode(proc.stderr)[-2000:])
            proc = run_capture([nm, "-g", str(obj)], RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             decode(proc.stderr)[-2000:])
            # The detector's match fires on genuine tool output ...
            self.assertIn("dead_helper", decode(proc.stdout))
            # ... and the repaired contract maps a kept symbol to FAIL.
            self.assertEqual(self._run_probe("fail-kept"), "FAIL False")


if __name__ == "__main__":
    unittest.main()
