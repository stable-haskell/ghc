# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w244 (Goal 0005 / INV-QUAL-004 + INV-QUAL-007): OS-gated dead-strip
linker flags in ``MstgLlvmDriver`` (w242-04 follow-up).

``MstgLlvmDriver.linkExe`` passed ``-Wl,-dead_strip`` unconditionally, so
every ``--link-exe`` leg failed on ELF (x86_64-linux-9 job-1677)::

    ld: Error: unable to disambiguate: -dead_strip

The w239 slice gated the same spelling in ``LlvmBitcodeWriterCheck.linkExe``
(pure ``linkFlagsFor`` on ``System.Info.os``) and in
``CmmLlvmToBitcodeCheck`` thinlto ``ok6``; the driver binary kept the
unconditional flag at line 339 and is gated here the same way: ``darwin``
keeps ``-Wl,-dead_strip``, every other host OS links with
``-Wl,--gc-sections`` plus ``-ffunction-sections``/``-fdata-sections``.
See Note [OS-specific dead-strip link flags] in the driver.

Triad layout (INV-QUAL-007), pre-fix material extracted from the pinned
base commit below (never ``HEAD`` -- ``HEAD`` advances when this slice
lands):

* regression: the pinned ``MstgLlvmDriver.hs`` passes the unconditional
  ``["-O2"] ++ lto ++ targetArgs opts ++ ["-Wl,-dead_strip"]`` composition
  with no ``linkFlagsFor`` and no ``os == "darwin"`` gate; the static
  source scan finds zero partial-Prelude calls (``head``, ``tail``,
  ``init``, ``last``, ``fromJust``, bare ``read``, ``maximum``,
  ``minimum``, ``undefined``, ``error``), zero lazy ``foldl`` / bare
  ``foldl'`` (which GHC 9.8.4 ``Prelude`` does not even export -- the
  slice keeps explicit strict tail recursion instead), and both owned
  modules compile clean under the exact strict flag set on BOTH GHC
  9.8.4 and GHC 9.14.1 with one shared tempfile ``-outputdir`` per
  compiler;
* positive (+): source pins for the Note, the ``System.Info (os)``
  import, and the ``linkFlagsFor`` mapping (``darwin`` goes to
  ``-Wl,-dead_strip``, every other host OS goes to
  ``-Wl,--gc-sections``); a strict-clean probe mirroring the mapping
  prints the exact flag lines on both GHCs; the real driver binary
  (built strict-clean on both GHCs) is the live product leg;
* negative (-): the unconditional GNU-ld-breaking composition is gone
  (exactly one ``-Wl,-dead_strip`` survivor, inside the ``darwin``
  equation); an unrecognized host OS falls back to the portable
  ``--gc-sections`` line and never to ``-dead_strip``; the real driver
  binary refuses an unknown flag and a bad ``--from-jstg`` suffix with
  usage exit 2; zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
DRIVER_SRC = LLVM / "MstgLlvmDriver.hs"

# Pinned pre-fix base for every pre-fix extraction (never HEAD).
PINNED_COMMIT = "1873cb2ac644d0975e462384406f8422903624cf"

OWNED = ["MstgLlvmDriver.hs"]

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root, so --make resolves the driver's sibling
# imports (Jstg carriers in jstg/, bitcode writers in llvm/).
INCLUDE_DIRS = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

# The unconditional pre-fix link composition (fails on GNU ld).
OLD_LINK = '(["-O2"] ++ lto ++ targetArgs opts ++ ["-Wl,-dead_strip"]'


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    # ``error`` throws instead of returning: the slice must not gain a
    # code use (the driver reports failures via ``fail``/``usage``).
    re.compile(r"(?<![\w'.])error(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (if any) stay allowed; only a
            # fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_is_file(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def _base_blob(rel: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":" + rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + rel)
    return proc.stdout


def _native_artifacts() -> set[str]:
    found = set()
    for root in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            try:
                paths = list(root.rglob("*" + suffix))
            except OSError:
                continue
            for path in paths:
                try:
                    found.add(str(path.relative_to(ROOT)))
                except OSError:
                    continue
    # Linked binaries the strict legs may leave behind if they crash.
    for name in ("mstg-llvm-driver", "w244-probe"):
        for path in list((ROOT / "native-hs").rglob(name)):
            try:
                if path.is_file():
                    found.add(str(path.relative_to(ROOT)))
            except OSError:
                continue
    return found


# Self-contained probe mirroring MstgLlvmDriver.linkFlagsFor: the mapping
# under test, compiled strict-clean on both GHCs. The table is anchored
# to the real implementation by test_positive_linkflagsfor_mapping_pins
# (exact source pins) and the live driver-refusal legs -- it is a
# simulation, not the product leg itself.
PROBE_SRC = r"""module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

-- Mirrors MstgLlvmDriver.linkFlagsFor (same guards, same literals).
linkFlagsFor :: String -> [String]
linkFlagsFor hostOs
  | hostOs == "darwin" = ["-O2", "-Wl,-dead_strip"]
  | otherwise = ["-O2", "-ffunction-sections", "-fdata-sections", "-Wl,--gc-sections"]

main :: IO ()
main = do
  args <- getArgs
  want <- case args of
    [s] -> return s
    _ -> do
      hPutStrLn stderr "usage: probe OS"
      exitWith (ExitFailure 2)
  putStrLn (unwords (linkFlagsFor want))
"""

DARWIN_LINE = "-O2 -Wl,-dead_strip"
ELF_LINE = "-O2 -ffunction-sections -fdata-sections -Wl,--gc-sections"


class MbW244Static(unittest.TestCase):
    def test_slice_file_present(self) -> None:
        """The owned driver module exists at its owned path."""
        self.assertTrue(_safe_is_file(DRIVER_SRC),
                        "missing owned module: MstgLlvmDriver.hs")

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_list(self) -> None:
        """The driver keeps its explicit export list."""
        text = DRIVER_SRC.read_text(encoding="utf-8")
        self.assertRegex(text, r"module\s+Main\s*\(")

    def test_00_base_commit_exists(self) -> None:
        try:
            proc = subprocess.run(
                ["git", "-C", str(ROOT), "cat-file", "-t", PINNED_COMMIT],
                capture_output=True, text=True, timeout=60)
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        self.assertEqual(proc.stdout.strip(), "commit")

    # -- regression: pre-fix code links -dead_strip on every OS --------

    def test_regression_base_link_unconditional_dead_strip(self) -> None:
        """Pre-fix linkExe passed -dead_strip on every OS (job-1677 ld)."""
        old = _base_blob("native-hs/llvm/MstgLlvmDriver.hs")
        self.assertIn(OLD_LINK, old)
        self.assertIn('["-Wl,-dead_strip"] ++ inputs', old)

    def test_regression_base_has_no_os_gate(self) -> None:
        """No OS gate existed in the driver at the pinned base."""
        old = _base_blob("native-hs/llvm/MstgLlvmDriver.hs")
        self.assertNotIn("linkFlagsFor", old)
        self.assertNotIn('os == "darwin"', old)
        self.assertNotIn("import System.Info (os)", old)
        self.assertNotIn("Note [OS-specific dead-strip link flags]", old)

    def test_regression_no_partial_prelude_live(self) -> None:
        """Regression: zero partial Prelude calls in the owned module."""
        hits = _partial_hits(DRIVER_SRC)
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens_live(self) -> None:
        """Regression: zero lazy-fold / bare-foldl' tokens."""
        bad = _fold_hits(DRIVER_SRC)
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "e = error \"boom\"\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        codes = [code for _, code in lines]
        partial = _partial_hits_lines(lines, "evil")
        folds = _fold_hits_lines(lines, "evil")
        self.assertNotEqual(partial, [], "partial scanner found nothing")
        self.assertNotEqual(folds, [], "fold scanner found nothing")
        for tok, rx in zip(
                ["head", "tail", "init", "last", "fromJust", "read",
                 "maximum", "minimum", "undefined", "error"], PARTIAL_RES):
            with self.subTest(token=tok):
                self.assertTrue(any(rx.search(code) for code in codes),
                                "scanner missed " + tok)
        with self.subTest(token="!!"):
            self.assertTrue(any(BANG_RE.search(code) for code in codes),
                            "scanner missed !!")
        with self.subTest(token="foldl"):
            self.assertTrue(any(LAZY_FOLDL_RE.search(code)
                                for code in codes),
                            "scanner missed lazy foldl")
        with self.subTest(token="foldl'"):
            self.assertTrue(any(FOLDL_PRIME_RE.search(code)
                                for code in codes),
                            "scanner missed foldl'")

    # -- positive (+): the OS gate sits at the old call site ----------

    def test_positive_note_and_import_pins(self) -> None:
        """The Note and the System.Info import name the contract."""
        text = DRIVER_SRC.read_text(encoding="utf-8")
        self.assertIn("Note [OS-specific dead-strip link flags]", text)
        self.assertIn("See Note [OS-specific dead-strip link flags]", text)
        self.assertIn("import System.Info (os)", text)

    def test_positive_linkflagsfor_mapping_pins(self) -> None:
        """linkFlagsFor: darwin -> -dead_strip, ELF -> --gc-sections."""
        text = DRIVER_SRC.read_text(encoding="utf-8")
        self.assertIn("linkFlagsFor :: String -> [String]", text)
        self.assertRegex(
            text,
            r'\|\s*hostOs\s*==\s*"darwin"\s*=\s*\["-O2",\s*"-Wl,-dead_strip"\]')
        self.assertRegex(
            text,
            r'\|\s*otherwise\s*=\s*\["-O2",\s*"-ffunction-sections",'
            r'\s*"-fdata-sections",\s*"-Wl,--gc-sections"\]')
        self.assertIn("linkFlagsFor os ++ lto ++ targetArgs opts", text)

    # -- negative (-): the unconditional composition is gone -----------

    def test_negative_no_unconditional_dead_strip(self) -> None:
        """The GNU-ld-breaking unconditional link command is gone."""
        text = DRIVER_SRC.read_text(encoding="utf-8")
        self.assertNotIn(OLD_LINK, text)
        self.assertNotIn('["-Wl,-dead_strip"] ++ inputs', text)
        # Exactly one -dead_strip survivor outside comments: inside the
        # darwin equation (the Note prose names both spellings).
        code = "\n".join(
            raw for raw in text.splitlines()
            if not raw.lstrip().startswith("--"))
        self.assertEqual(code.count("-Wl,-dead_strip"), 1)
        self.assertEqual(code.count("-Wl,--gc-sections"), 1)

    # -- environment: permission-safe toolchain probes ------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_is_dir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_is_file(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit -------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)


def _strict_build(ghc: str, objdir: Path, tag: str,
                  src: Path, binary: Path,
                  extra_includes: list[str]) -> None:
    """Strict ``--make`` build with all outputs inside the tempdir.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    sweep fast: dependencies build once, then hit the cache.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = ([ghc, "--make", *STRICT_FLAGS, *extra_includes, str(src),
            "-outputdir", str(objdir),
            "-hidir", str(objdir),
            "-odir", str(objdir),
            "-o", str(binary)])
    try:
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
    except OSError as exc:
        raise AssertionError(
            "strict %s build could not start for %s: %s"
            % (tag, src.name, exc))
    if proc.returncode != 0:
        raise AssertionError(
            "strict %s build failed for %s:\n%s"
            % (tag, src.name, (proc.stderr or "")[-4000:]))
    if not _safe_is_file(binary):
        raise AssertionError("missing binary output for " + src.name)


class MbW244Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str] = {}
        for version in ("9.8.4", "9.14.1"):
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        # One shared tempdir for the whole sweep: one ``-outputdir``
        # per compiler keeps the strict driver compile fast.
        cls.tmp = Path(tempfile.mkdtemp(prefix="w244-llvm-driver-ld-"))
        cls.before = _native_artifacts()
        cls.objdirs: dict[str, Path] = {}
        cls.drivers: dict[str, str] = {}
        cls.probes: dict[str, str] = {}
        cls.probe_out: dict[str, dict[str, str]] = {}
        for version, ghc in cls.ghcs.items():
            stem = version.replace(".", "")
            objdir = cls.tmp / ("obj-" + stem)
            cls.objdirs[version] = objdir
            driver = cls.tmp / ("mstg-llvm-driver-" + stem)
            _strict_build(ghc, objdir, "GHC-" + version,
                          Path("native-hs/llvm/MstgLlvmDriver.hs"),
                          driver, INCLUDE_DIRS)
            cls.drivers[version] = str(driver)
            probe_dir = cls.tmp / ("probe-" + stem)
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC,
                                               encoding="utf-8")
            probe_obj = probe_dir / "obj"
            probe_bin = probe_dir / "w244-probe"
            _strict_build(ghc, probe_obj, "GHC-" + version + "-probe",
                          probe_dir / "Main.hs", probe_bin, [])
            cls.probes[version] = str(probe_bin)
            outs: dict[str, str] = {}
            for scenario in ("darwin", "linux", "haiku"):
                try:
                    run = subprocess.run(
                        [str(probe_bin), scenario],
                        cwd=str(ROOT), capture_output=True, text=True,
                        timeout=RUN_TIMEOUT)
                except OSError as exc:
                    raise AssertionError(
                        "probe run failed on GHC-%s: %s" % (version, exc))
                assert run.returncode == 0, (
                    "probe run failed on GHC-%s:\n%s"
                    % (version, (run.stderr or "")[-2000:]))
                outs[scenario] = (run.stdout or "").strip()
            cls.probe_out[version] = outs

    # -- regression: strict builds on both GHCs ------------------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        self.assertTrue(_safe_is_dir(self.objdirs["9.8.4"]))
        self.assertTrue(_safe_is_file(Path(self.drivers["9.8.4"])))

    def test_regression_strict_build_914(self) -> None:
        self.assertIn("9.14.1", self.ghcs)
        self.assertTrue(_safe_is_dir(self.objdirs["9.14.1"]))
        self.assertTrue(_safe_is_file(Path(self.drivers["9.14.1"])))

    # -- positive (+): the mapping prints the exact flag lines ---------

    def test_positive_probe_mapping_both_ghcs(self) -> None:
        for version in ("9.8.4", "9.14.1"):
            with self.subTest(ghc=version):
                outs = self.probe_out[version]
                self.assertEqual(outs["darwin"], DARWIN_LINE)
                self.assertEqual(outs["linux"], ELF_LINE)

    # -- negative (-): product refusal + safe unknown-OS default -------

    def test_negative_unknown_os_defaults_elf(self) -> None:
        """An unrecognized host OS never selects -dead_strip."""
        for version in ("9.8.4", "9.14.1"):
            with self.subTest(ghc=version):
                outs = self.probe_out[version]
                self.assertEqual(outs["haiku"], ELF_LINE)
                self.assertNotIn("-dead_strip", outs["haiku"])

    def test_negative_driver_refuses_unknown_flag(self) -> None:
        """The real driver binary refuses an unknown flag (exit 2)."""
        for version in ("9.8.4", "9.14.1"):
            with self.subTest(ghc=version):
                try:
                    proc = subprocess.run(
                        [self.drivers[version], "--bogus-flag"],
                        cwd=str(ROOT), capture_output=True, text=True,
                        timeout=RUN_TIMEOUT)
                except OSError as exc:
                    self.fail("driver run failed: %s" % exc)
                self.assertEqual(proc.returncode, 2,
                                 (proc.stderr or "")[-2000:])
                self.assertIn("unknown flag", proc.stderr or "")

    def test_negative_driver_refuses_bad_suffix(self) -> None:
        """The real driver binary refuses a bad input suffix (exit 2)."""
        for version in ("9.8.4", "9.14.1"):
            with self.subTest(ghc=version):
                try:
                    proc = subprocess.run(
                        [self.drivers[version], "--from-jstg", "foo.txt",
                         "-o", "out.bc"],
                        cwd=str(ROOT), capture_output=True, text=True,
                        timeout=RUN_TIMEOUT)
                except OSError as exc:
                    self.fail("driver run failed: %s" % exc)
                self.assertEqual(proc.returncode, 2,
                                 (proc.stderr or "")[-2000:])

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs//tests/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()

