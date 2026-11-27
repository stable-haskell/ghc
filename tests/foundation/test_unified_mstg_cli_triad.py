# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified driver CLI flag parity (Batch 31 Slot 10B).

The unified ``<triple>-ghc`` driver silently rejected real GHC command
lines: ``-O2`` died as an unknown flag, ``@response-files`` were read
as literal input paths, and ``-outputdir``/``-odir``/``-hidir`` plus
the ``--show-iface``/``--abi-hash``/``--numeric-version`` query modes
did not exist. This test pins the repaired behavior end to end under
zero-Python native execution: a small compiled harness exercises the
real ``UnifiedCliFlags`` parser and response-file expander, and the
real driver binary (built with the repository ``ghc --make`` flags)
exercises queries, object directories, and response files.

Regression: the exact pre-fix reproducers now behave. ``-O2`` used to
fail with ``unknown flag``; ``@args.rsp`` used to fail with ``input
file does not exist: @args.rsp``; ``-odir OUT`` used to fail with
``unknown flag``. Each now exits zero (or, for refusal cases, exits
nonzero with the new fail-closed diagnostic instead of the old
silent misbehavior).

Positive (+): valid boundary and real-corpus inputs work. ``-O0``
selects level 0, ``-O``/``-O1`` select 1, ``-O2``/``-O3``/``-O9``
clamp to 2, ``-Onot`` selects 0, and the last flag wins;
``-outputdir``/``-odir``/``-hidir`` parse in separate, ``=``, and
double-dash forms with ``-odir`` winning over ``-outputdir``;
``--show-iface`` echoes the canonical bytes of a real ``-c`` object;
``--abi-hash`` prints a stable 16-digit hex digest matching an
independent FNV-1a reference; response files expand nesting, quoting,
escapes, and empty files.

Negative (-): malformed inputs refuse loudly and deterministically.
``-Ofoo``/``-Ox``/``-O=`` are unknown flags; missing or empty
``-odir``/``-outputdir``/``-hidir``/``--show-iface`` operands fail
closed; ``--abi-hash=x`` and ``--numeric-version=x`` are refused; a
missing response file, an unterminated quote, a trailing backslash, a
self or mutual include cycle, and a 20-deep nest each exit nonzero
with no output object created; ``--abi-hash`` with zero or two inputs
and ``--show-iface`` on garbage each fail closed.
"""

from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
DRIVER = ROOT / "native-hs" / "driver"

PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")

ABI_HASH_RE = re.compile(r"^[0-9a-f]{16}\n$")

HARNESS_MAIN = r"""
module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import UnifiedCliFlags
  ( CliFlags (..)
  , expandResponseArgs
  , parseCliFlags
  )

renderOpt :: Maybe String -> String
renderOpt Nothing = "~"
renderOpt (Just value) = value

renderBool :: Bool -> String
renderBool True = "1"
renderBool False = "0"

renderFlags :: CliFlags -> String
renderFlags flags = unlines
  ( [ "optLevel=" ++ show (flagOptLevel flags)
    , "outputDir=" ++ renderOpt (flagOutputDir flags)
    , "objDir=" ++ renderOpt (flagObjDir flags)
    , "hiDir=" ++ renderOpt (flagHiDir flags)
    , "showIface=" ++ renderOpt (flagShowIface flags)
    , "abiHash=" ++ renderBool (flagAbiHash flags)
    , "numericVersion=" ++ renderBool (flagNumericVersion flags)
    , "info=" ++ renderBool (flagInfo flags)
    , "ninputs=" ++ show (length (flagInputs flags))
    ]
    ++ zipWith renderInput [0 :: Int ..] (flagInputs flags)
  )

renderInput :: Int -> String -> String
renderInput n inp = "input" ++ show n ++ "=" ++ inp

main :: IO ()
main = do
  args <- getArgs
  case args of
    "parse" : rest -> case parseCliFlags rest of
      Left err -> do
        hPutStrLn stderr ("ERR " ++ err)
        exitWith (ExitFailure 1)
      Right flags -> putStr (renderFlags flags)
    "expand" : rest -> do
      result <- expandResponseArgs rest
      case result of
        Left err -> do
          hPutStrLn stderr ("ERR " ++ err)
          exitWith (ExitFailure 1)
        Right toks -> mapM_ putStrLn toks
    _ -> do
      hPutStrLn stderr "usage: parse ARGS... | expand ARGS..."
      exitWith (ExitFailure 2)
"""

HS_PROGRAM = "module Main where\nmain = 40 + 2\n"


def _fnv1a64(data: bytes) -> int:
    """Independent FNV-1a 64-bit reference for the --abi-hash oracle."""
    digest = 14695981039346656037
    for byte in data:
        digest = ((digest ^ byte) * 1099511628211) & 0xFFFFFFFFFFFFFFFF
    return digest


def _fingerprint() -> str:
    """Source hash keying the cached test binaries to the inputs."""
    probe = hashlib.sha256()
    for path in (MSTG / "UnifiedCliFlags.hs",
                 MSTG / "UnifiedMstgDriverMain.hs"):
        probe.update(path.read_bytes())
    probe.update(HARNESS_MAIN.encode("utf-8"))
    return probe.hexdigest()[:16]


def _run(argv, cwd, timeout=120):
    return subprocess.run(
        argv, cwd=str(cwd), capture_output=True, text=True, timeout=timeout)


class _BinaryCache:
    """Build the harness and driver binaries once per source fingerprint."""

    harness = None
    driver = None

    @classmethod
    def ensure(cls):
        if cls.harness is not None and cls.driver is not None:
            return
        cache = (Path(tempfile.gettempdir()) / "umstg-cli-triad"
                 / _fingerprint())
        harness_bin = cache / "bin" / "cli-harness"
        driver_bin = cache / "bin" / "jvm-unknown-java25-ghc"
        if not (harness_bin.is_file() and driver_bin.is_file()):
            shutil.rmtree(cache, ignore_errors=True)
            (cache / "obj-harness").mkdir(parents=True)
            (cache / "obj-driver").mkdir(parents=True)
            (cache / "bin").mkdir(parents=True)
            (cache / "src").mkdir(parents=True)
            (cache / "src" / "Main.hs").write_text(
                HARNESS_MAIN, encoding="utf-8")
            proc = _run(
                [PINNED_GHC, "--make", "-O1", "-Wall", "-Werror",
                 "-hide-all-packages",
                 "-package", "base", "-package", "bytestring",
                 "-package", "containers", "-package", "directory",
                 "-i" + str(MSTG), "-i" + str(DRIVER),
                 str(cache / "src" / "Main.hs"),
                 "-outputdir", str(cache / "obj-harness"),
                 "-o", str(harness_bin)],
                cwd=ROOT, timeout=600)
            assert proc.returncode == 0, (
                "harness build failed:\n" + proc.stderr[-3000:])
            proc = _run(
                [PINNED_GHC, "--make", "-O1", "-Wall", "-Werror",
                 "-threaded", "-rtsopts", "-hide-all-packages",
                 "-package", "base", "-package", "bytestring",
                 "-package", "containers", "-package", "directory",
                 "-package", "filepath", "-package", "process",
                 "-package", "unix", "-package", "ghc",
                 "-package", "ghc-boot", "-package", "time",
                 "-i" + str(MSTG),
                 "-i" + str(ROOT / "native-hs" / "codegen"),
                 "-i" + str(ROOT / "native-hs" / "clr"),
                 "-i" + str(ROOT / "native-hs" / "jstg"),
                 "-i" + str(ROOT / "native-hs" / "declscc"),
                 "-i" + str(DRIVER),
                 "-i" + str(ROOT / "native-hs" / "wasmgc"),
                 "-i" + str(ROOT / "native-hs" / "pure-th"),
                 "-i" + str(ROOT / "native-hs" / "ghcd"),
                 "-i" + str(ROOT / "native-hs" / "frontend-tools"),
                 "-main-is", "Main",
                 str(MSTG / "UnifiedMstgDriverMain.hs"),
                 "-outputdir", str(cache / "obj-driver"),
                 "-o", str(driver_bin)],
                cwd=ROOT, timeout=1500)
            assert proc.returncode == 0, (
                "driver build failed:\n" + proc.stderr[-3000:])
        cls.harness = harness_bin
        cls.driver = driver_bin


def setUpModule():
    _BinaryCache.ensure()


def _parse(*args: str):
    """Run the harness parser; return (returncode, fields, stderr)."""
    proc = _run([str(_BinaryCache.harness), "parse", *args], cwd=ROOT)
    fields = {}
    for line in proc.stdout.splitlines():
        if "=" in line:
            key, _, value = line.partition("=")
            fields[key.strip()] = value
    return proc.returncode, fields, proc.stderr


def _expand(*args: str, cwd):
    """Run the response-file expander; return (returncode, lines, stderr)."""
    proc = _run([str(_BinaryCache.harness), "expand", *args], cwd=cwd)
    return proc.returncode, proc.stdout.splitlines(), proc.stderr


def _driver(*args: str, cwd):
    """Run the real driver binary; return the completed process."""
    return _run([str(_BinaryCache.driver), *args], cwd=cwd, timeout=300)


class CliOptLevelRegression(unittest.TestCase):
    """Regression: -O spellings that used to die as unknown flags."""

    def test_o2_accepted_with_level_2(self) -> None:
        """Regression: -O2 failed with 'unknown flag' before the fix."""
        code, fields, _ = _parse("-O2")
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("optLevel"), "2")

    def test_o3_clamps_to_2(self) -> None:
        """Regression: -O3 failed with 'unknown flag' before the fix."""
        code, fields, _ = _parse("-O3")
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("optLevel"), "2")

    def test_onot_maps_to_0(self) -> None:
        """Regression: -Onot failed with 'unknown flag' before the fix."""
        code, fields, _ = _parse("-Onot")
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("optLevel"), "0")

    def test_response_file_expands(self) -> None:
        """Regression: @file used to fail as a literal input path."""
        with tempfile.TemporaryDirectory(prefix="cli-reg-") as tmp:
            work = Path(tmp)
            (work / "args.rsp").write_text("-O2\n-c\n", encoding="utf-8")
            code, lines, _ = _expand("@args.rsp", cwd=work)
            self.assertEqual(code, 0)
            self.assertEqual(lines, ["-O2", "-c"])

    def test_odir_accepted(self) -> None:
        """Regression: -odir failed with 'unknown flag' before the fix."""
        code, fields, _ = _parse("-odir", "OUT")
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("objDir"), "OUT")


class CliParsePositive(unittest.TestCase):
    """Positive (+): valid optimization and directory spellings parse."""

    def test_opt_level_boundaries(self) -> None:
        """Positive (+): every -O boundary maps to its clamped level."""
        for argv, want in (("-O0", "0"), ("-O", "1"), ("-O1", "1"),
                           ("-O2", "2"), ("-O3", "2"), ("-O9", "2"),
                           ("-O27", "2"), ("-Onot", "0")):
            with self.subTest(argv=argv):
                code, fields, _ = _parse(argv)
                self.assertEqual(code, 0)
                self.assertEqual(fields.get("optLevel"), want)

    def test_opt_level_last_wins(self) -> None:
        """Positive (+): the last -O flag wins, matching GHC behavior."""
        for argv, want in ((("-O0", "-O2"), "2"),
                           (("-O2", "-O0"), "0"),
                           (("-O1", "-Onot"), "0")):
            with self.subTest(argv=argv):
                code, fields, _ = _parse(*argv)
                self.assertEqual(code, 0)
                self.assertEqual(fields.get("optLevel"), want)

    def test_output_dirs_all_forms(self) -> None:
        """Positive (+): -outputdir/-odir/-hidir in every valid spelling."""
        cases = (
            (("-outputdir", "root"), "outputDir", "root"),
            (("--outputdir", "root"), "outputDir", "root"),
            (("--outputdir=root2",), "outputDir", "root2"),
            (("-odir", "obj"), "objDir", "obj"),
            (("--odir", "obj"), "objDir", "obj"),
            (("-odir=obj2",), "objDir", "obj2"),
            (("-hidir", "hi"), "hiDir", "hi"),
            (("--hidir", "hi"), "hiDir", "hi"),
            (("-hidir=hi2",), "hiDir", "hi2"),
        )
        for argv, key, want in cases:
            with self.subTest(argv=argv):
                code, fields, _ = _parse(*argv)
                self.assertEqual(code, 0)
                self.assertEqual(fields.get(key), want)

    def test_query_flags_parse(self) -> None:
        """Positive (+): --show-iface/--abi-hash/--numeric-version parse."""
        code, fields, _ = _parse("--show-iface", "Mod.mstg")
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("showIface"), "Mod.mstg")
        code, fields, _ = _parse("--show-iface=Mod.mstg")
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("showIface"), "Mod.mstg")
        code, fields, _ = _parse("--abi-hash")
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("abiHash"), "1")
        code, fields, _ = _parse("--numeric-version")
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("numericVersion"), "1")

    def test_defaults_match_ghc(self) -> None:
        """Positive (+): defaults are level 1 with no dirs or queries."""
        code, fields, _ = _parse()
        self.assertEqual(code, 0)
        self.assertEqual(fields.get("optLevel"), "1")
        for key in ("outputDir", "objDir", "hiDir", "showIface"):
            self.assertEqual(fields.get(key), "~")
        for key in ("abiHash", "numericVersion"):
            self.assertEqual(fields.get(key), "0")


class CliExpandPositive(unittest.TestCase):
    """Positive (+): valid nested and quoted response files expand."""

    def test_quoted_arguments(self) -> None:
        """Positive (+): quotes and escapes split into exact tokens."""
        with tempfile.TemporaryDirectory(prefix="cli-q-") as tmp:
            work = Path(tmp)
            (work / "q.rsp").write_text(
                '--outputdir="out dir"\n'
                "'single quoted'\n"
                "plain\n"
                "esca\\\\ped\n",
                encoding="utf-8")
            code, lines, _ = _expand("@q.rsp", cwd=work)
            self.assertEqual(code, 0)
            self.assertEqual(lines, ["--outputdir=out dir",
                                     "single quoted", "plain",
                                     "esca\\ped"])

    def test_nested_response_files(self) -> None:
        """Positive (+): a response file may include another file."""
        with tempfile.TemporaryDirectory(prefix="cli-nest-") as tmp:
            work = Path(tmp)
            (work / "inner.rsp").write_text("-c\n", encoding="utf-8")
            (work / "outer.rsp").write_text(
                "@inner.rsp -O2\n", encoding="utf-8")
            code, lines, _ = _expand("@outer.rsp", cwd=work)
            self.assertEqual(code, 0)
            self.assertEqual(lines, ["-c", "-O2"])

    def test_empty_and_at_only(self) -> None:
        """Positive (+): empty files expand to no tokens; lone @ stays."""
        with tempfile.TemporaryDirectory(prefix="cli-empty-") as tmp:
            work = Path(tmp)
            (work / "empty.rsp").write_text("", encoding="utf-8")
            code, lines, _ = _expand("@empty.rsp", "-c", cwd=work)
            self.assertEqual(code, 0)
            self.assertEqual(lines, ["-c"])
            code, lines, _ = _expand("@", cwd=work)
            self.assertEqual(code, 0)
            self.assertEqual(lines, ["@"])

    def test_five_deep_nest_within_cap(self) -> None:
        """Positive (+): a 5-deep nest expands under the depth cap."""
        with tempfile.TemporaryDirectory(prefix="cli-deep-") as tmp:
            work = Path(tmp)
            (work / "leaf.rsp").write_text("-O2\n", encoding="utf-8")
            for depth in range(4, -1, -1):
                nxt = "leaf.rsp" if depth == 4 else "l%d.rsp" % (depth + 1)
                (work / ("l%d.rsp" % depth)).write_text(
                    "@%s\n" % nxt, encoding="utf-8")
            code, lines, _ = _expand("@l0.rsp", cwd=work)
            self.assertEqual(code, 0)
            self.assertEqual(lines, ["-O2"])


class CliRefusalNegative(unittest.TestCase):
    """Negative (-): malformed flags and files refuse deterministically."""

    def test_bad_opt_suffixes_refused(self) -> None:
        """Negative (-): non-numeric -O suffixes are unknown flags."""
        for argv in ("-Ofoo", "-Ox", "-O2x", "-O=", "-O-1"):
            with self.subTest(argv=argv):
                code, _, err = _parse(argv)
                self.assertNotEqual(code, 0)
                self.assertIn("unknown flag", err)

    def test_missing_operands_refused(self) -> None:
        """Negative (-): missing dir/file operands fail closed."""
        for argv in (("-odir",), ("-outputdir",), ("-hidir",),
                     ("--show-iface",), ("-odir=",), ("-outputdir=",),
                     ("-hidir=",), ("--show-iface=",)):
            with self.subTest(argv=argv):
                code, _, err = _parse(*argv)
                self.assertNotEqual(code, 0)
                self.assertIn("requires a", err)

    def test_valued_query_modes_refused(self) -> None:
        """Negative (-): valued --abi-hash/--numeric-version refuse."""
        for argv in ("--abi-hash=x", "--numeric-version=x"):
            with self.subTest(argv=argv):
                code, _, err = _parse(argv)
                self.assertNotEqual(code, 0)
                self.assertIn("unknown flag", err)

    def test_missing_response_file_refused(self) -> None:
        """Negative (-): a missing response file fails closed loudly."""
        with tempfile.TemporaryDirectory(prefix="cli-miss-") as tmp:
            code, _, err = _expand("@no-such-file.rsp", cwd=Path(tmp))
            self.assertNotEqual(code, 0)
            self.assertIn("response file", err)

    def test_malformed_response_file_refused(self) -> None:
        """Negative (-): unterminated quotes refuse with no expansion."""
        with tempfile.TemporaryDirectory(prefix="cli-bad-") as tmp:
            work = Path(tmp)
            (work / "unterminated.rsp").write_text('"abc\n',
                                                   encoding="utf-8")
            code, _, err = _expand("@unterminated.rsp", cwd=work)
            self.assertNotEqual(code, 0)
            self.assertIn("unterminated", err)
            (work / "trailing.rsp").write_text("abc\\", encoding="utf-8")
            code, _, err = _expand("@trailing.rsp", cwd=work)
            self.assertNotEqual(code, 0)
            self.assertIn("trailing backslash", err)

    def test_response_cycles_refused(self) -> None:
        """Negative (-): self and mutual includes refuse as cycles."""
        with tempfile.TemporaryDirectory(prefix="cli-cycle-") as tmp:
            work = Path(tmp)
            (work / "self.rsp").write_text("@self.rsp\n", encoding="utf-8")
            code, _, err = _expand("@self.rsp", cwd=work)
            self.assertNotEqual(code, 0)
            self.assertIn("cycle", err)
            (work / "a.rsp").write_text("@b.rsp\n", encoding="utf-8")
            (work / "b.rsp").write_text("@a.rsp\n", encoding="utf-8")
            code, _, err = _expand("@a.rsp", cwd=work)
            self.assertNotEqual(code, 0)
            self.assertIn("cycle", err)

    def test_depth_cap_refused(self) -> None:
        """Negative (-): a 20-deep nest breaches the depth cap."""
        with tempfile.TemporaryDirectory(prefix="cli-cap-") as tmp:
            work = Path(tmp)
            (work / "d19.rsp").write_text("-O2\n", encoding="utf-8")
            for depth in range(18, -1, -1):
                (work / ("d%d.rsp" % depth)).write_text(
                    "@d%d.rsp\n" % (depth + 1), encoding="utf-8")
            code, _, err = _expand("@d0.rsp", cwd=work)
            self.assertNotEqual(code, 0)
            self.assertIn("nested too deeply", err)


class DriverEndToEndPositive(unittest.TestCase):
    """Positive (+): the real binary honors flags on real inputs."""

    @staticmethod
    def _stage(work: Path) -> Path:
        src = work / "Main.hs"
        src.write_text(HS_PROGRAM, encoding="utf-8")
        return src

    def test_numeric_version(self) -> None:
        """Positive (+): --numeric-version prints the version number."""
        with tempfile.TemporaryDirectory(prefix="drv-ver-") as tmp:
            proc = _driver("--numeric-version", cwd=Path(tmp))
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout, "1.0\n")

    def test_opt_levels_compile(self) -> None:
        """Positive (+): every -O spelling compiles a real module."""
        for flag in ("-O0", "-O", "-O1", "-O2", "-O3", "-O8", "-Onot"):
            with self.subTest(flag=flag), \
                    tempfile.TemporaryDirectory(prefix="drv-o-") as tmp:
                work = Path(tmp)
                self._stage(work)
                proc = _driver("-c", flag, "Main.hs", cwd=work)
                self.assertEqual(proc.returncode, 0,
                                 flag + ": " + proc.stderr[-1000:])
                self.assertTrue((work / "Main.mstg").is_file(),
                                flag + " produced no object")

    def test_odir_and_outputdir(self) -> None:
        """Positive (+): -odir wins; -outputdir is the shared root."""
        with tempfile.TemporaryDirectory(prefix="drv-dirs-") as tmp:
            work = Path(tmp)
            self._stage(work)
            proc = _driver("-c", "-odir", "OBJ", "Main.hs", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertTrue((work / "OBJ" / "Main.mstg").is_file())
            self.assertFalse((work / "Main.mstg").exists())
        with tempfile.TemporaryDirectory(prefix="drv-outdir-") as tmp:
            work = Path(tmp)
            self._stage(work)
            proc = _driver("-c", "-outputdir", "ROOT", "Main.hs", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertTrue((work / "ROOT" / "Main.mstg").is_file())
        with tempfile.TemporaryDirectory(prefix="drv-both-") as tmp:
            work = Path(tmp)
            self._stage(work)
            proc = _driver("-c", "-outputdir", "ROOT", "-odir", "OBJ",
                           "Main.hs", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertTrue((work / "OBJ" / "Main.mstg").is_file())
            self.assertFalse((work / "ROOT" / "Main.mstg").exists())
        with tempfile.TemporaryDirectory(prefix="drv-hi-") as tmp:
            work = Path(tmp)
            self._stage(work)
            proc = _driver("-c", "-hidir", "HI", "Main.hs", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertTrue((work / "Main.mstg").is_file())

    def test_c_o_names_object(self) -> None:
        """Positive (+): -c -o FILE lands the single object at FILE."""
        with tempfile.TemporaryDirectory(prefix="drv-o-") as tmp:
            work = Path(tmp)
            self._stage(work)
            proc = _driver("-c", "-o", "custom.mstg", "Main.hs", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertTrue((work / "custom.mstg").is_file())

    def test_show_iface_round_trip(self) -> None:
        """Positive (+): --show-iface echoes canonical object bytes."""
        with tempfile.TemporaryDirectory(prefix="drv-iface-") as tmp:
            work = Path(tmp)
            self._stage(work)
            proc = _driver("-c", "Main.hs", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            obj = work / "Main.mstg"
            want = obj.read_bytes()
            self.assertTrue(want, "empty object")
            proc = _driver("--show-iface", "Main.mstg", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout.encode("utf-8"), want)

    def test_abi_hash_matches_reference(self) -> None:
        """Positive (+): --abi-hash matches the FNV-1a reference digest."""
        with tempfile.TemporaryDirectory(prefix="drv-hash-") as tmp:
            work = Path(tmp)
            src = self._stage(work)
            proc = _driver("--abi-hash", "Main.hs", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            want = "%016x\n" % _fnv1a64(src.read_bytes())
            self.assertEqual(proc.stdout, want)
            self.assertTrue(ABI_HASH_RE.match(proc.stdout) is not None)
            again = _driver("--abi-hash", "Main.hs", cwd=work)
            self.assertEqual(again.stdout, proc.stdout)

    def test_response_file_end_to_end(self) -> None:
        """Positive (+): nested response files drive real compilation."""
        with tempfile.TemporaryDirectory(prefix="drv-rsp-") as tmp:
            work = Path(tmp)
            self._stage(work)
            (work / "inner.rsp").write_text("-O2\n", encoding="utf-8")
            (work / "outer.rsp").write_text("@inner.rsp -c Main.hs\n",
                                            encoding="utf-8")
            proc = _driver("@outer.rsp", cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertTrue((work / "Main.mstg").is_file())


class DriverEndToEndNegative(unittest.TestCase):
    """Negative (-): the real binary refuses bad invocations loudly."""

    @staticmethod
    def _stage(work: Path) -> Path:
        src = work / "Main.hs"
        src.write_text(HS_PROGRAM, encoding="utf-8")
        return src

    def test_missing_response_file(self) -> None:
        """Negative (-): a missing response file exits nonzero."""
        with tempfile.TemporaryDirectory(prefix="drv-negrsp-") as tmp:
            work = Path(tmp)
            proc = _driver("@no-such-file.rsp", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("response file", proc.stderr)

    def test_response_cycle(self) -> None:
        """Negative (-): a response include cycle exits nonzero."""
        with tempfile.TemporaryDirectory(prefix="drv-negcyc-") as tmp:
            work = Path(tmp)
            (work / "a.rsp").write_text("@b.rsp\n", encoding="utf-8")
            (work / "b.rsp").write_text("@a.rsp\n", encoding="utf-8")
            proc = _driver("@a.rsp", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("cycle", proc.stderr)

    def test_show_iface_failures(self) -> None:
        """Negative (-): --show-iface refuses missing/garbage files."""
        with tempfile.TemporaryDirectory(prefix="drv-negiface-") as tmp:
            work = Path(tmp)
            proc = _driver("--show-iface", "Missing.mstg", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            (work / "garbage.mstg").write_text("not a module{{{\n",
                                               encoding="utf-8")
            proc = _driver("--show-iface", "garbage.mstg", cwd=work)
            self.assertNotEqual(proc.returncode, 0)

    def test_abi_hash_arity(self) -> None:
        """Negative (-): --abi-hash needs exactly one input file."""
        with tempfile.TemporaryDirectory(prefix="drv-neghash-") as tmp:
            work = Path(tmp)
            proc = _driver("--abi-hash", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("exactly one input", proc.stderr)
            self._stage(work)
            (work / "Other.hs").write_text(HS_PROGRAM, encoding="utf-8")
            proc = _driver("--abi-hash", "Main.hs", "Other.hs", cwd=work)
            self.assertNotEqual(proc.returncode, 0)

    def test_bad_flags_fail_closed(self) -> None:
        """Negative (-): bad -O/operand spellings exit nonzero."""
        with tempfile.TemporaryDirectory(prefix="drv-negflag-") as tmp:
            work = Path(tmp)
            self._stage(work)
            for argv in (("-Ofoo",), ("-odir",),
                         ("--show-iface",), ("--abi-hash=x",)):
                with self.subTest(argv=argv):
                    proc = _driver(*argv, "Main.hs", cwd=work)
                    self.assertNotEqual(proc.returncode, 0)
                    self.assertFalse((work / "Main.mstg").exists())


class DriverCliRegression(unittest.TestCase):
    """Regression: pre-fix command lines now compile through main."""

    def test_o2_response_odir_reproducer(self) -> None:
        """Regression: the combined -O2/@file/-odir line compiles."""
        with tempfile.TemporaryDirectory(prefix="drv-repro-") as tmp:
            work = Path(tmp)
            (work / "Main.hs").write_text(HS_PROGRAM, encoding="utf-8")
            (work / "flags.rsp").write_text("-O2\n-c\n", encoding="utf-8")
            proc = _driver("@flags.rsp", "-odir", "OBJ", "Main.hs",
                           cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertTrue((work / "OBJ" / "Main.mstg").is_file())


if __name__ == "__main__":
    unittest.main()
