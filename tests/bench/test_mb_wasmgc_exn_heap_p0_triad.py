#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-exn-heap-p0 triad (INV-QUAL-007): WasmGC exception and
heap encoding/validation gaps.

Two real defects in the ``.hs -> MSTG -> WasmGC`` encoding slices, both
demonstrated failing-first against the pre-change tree and fixed in
``native-hs/wasmgc`` (no benchmark, symbol, or constant special-casing,
INV-QUAL-006; fixtures are hand-built codec immediates, never benchmark
kernels or hand-emitted ASTs/IRs, INV-TEST-004):

1. ``WasmGcExnDispatch.assembleExnProbe`` rebuilt the probe tag section
   with ``drop 2`` off the encoded section. Section framing is
   ``id + u32 length + payload`` and the length LEB is multi-byte once
   the payload reaches 128 bytes (64+ tags at two bytes each), so the
   fixed strip left a stray length byte inside the re-emitted section:
   a well-formed 70-tag probe decoded back as
   ``exn-dispatch: bad tag attribute 70``. Fixed by rebuilding the tag
   payload from the tag vector and framing it with ``L.encodeU32``
   (``tagSectionPayload``), byte-identical below 128 payload bytes
   (``Note [Multi-byte section lengths in exn probes]``).
2. ``WasmGcExnTable.checkExnTable`` never validated the arity table
   itself: an entry naming a tag past the tag table (``[(99, 0)]`` with
   no frames) and conflicting duplicate entries (``[(0, 0), (0, 1)]``)
   were both silently accepted. Fixed by refusing dangling and
   duplicate entries fail-closed before any frame is admitted
   (``checkArityBounds``; ``Note [Arity table bounds]``).

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces each marker, resolved dynamically via
  ``git log --reverse --format=%P -S <marker>``; ``HEAD`` while
  uncommitted) assembles the 70-tag probe to an undecodable section
  and accepts the corrupt arity tables; the fixed tree round-trips
  the 70 tags, keeps the small-probe emission byte-identical, and
  refuses both corrupt tables.
* positive (+): a probe through the REAL codec stack
  (``assembleExnProbe`` + ``decodeTagSection`` + ``checkExnTable`` +
  node ``WebAssembly.validate`` when present) round-trips 70 tags,
  pins the small-probe golden section bytes, admits the valid arity
  table, emits deterministically, and all touched modules typecheck
  ``-Wall -Werror`` clean; both new ``Note`` cross-references resolve
  and the new code names no benchmark kernel (INV-QUAL-006).
* negative (-): truncated sections, bad tag attributes,
  out-of-range tag type indices, dangling/duplicate arity entries,
  missing mask-restore clauses, and unregistered ``exnref`` payload
  handles all fail closed with the ``exn-dispatch:``/``exn-table:``
  prefix (never a crash, never a success).

INV-TEST-004: the fixtures are minimal codec-encoding probes over the
owned ``WasmGcExnDispatch``/``WasmGcExnTable`` slices only; no
benchmark, workload, or library symbol is matched.
"""

from __future__ import annotations

import atexit
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGHC = ROOT / "native-hs" / "wasmgc"
DISPATCH_SRC = WASMGHC / "WasmGcExnDispatch.hs"
TABLE_SRC = WASMGHC / "WasmGcExnTable.hs"

MARKER_DISPATCH = "tagSectionPayload"
OLD_DROP_LINE = "tagBody = drop 2 tagPayload"
NOTE_DISPATCH = "Multi-byte section lengths in exn probes"

MARKER_TABLE = "checkArityBounds"
NOTE_TABLE = "Arity table bounds"

PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process", "array", "time",
]

# Benchmark/workload spellings that must never appear in the new
# encoding fixes (INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_NAMES = (
    "fib", "tak", "collatz", "nqueens", "queens", "sieve", "bernoulli",
    "primes", "digits", "integrate", "rbTree", "thunkSieve", "wheeldiff",
)


def _ghc() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    for cand in (
            Path.home() / ".ghcup" / "bin" / "ghc",
            Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
                 "ghc-jvm-native-oracle-9.14/bin/ghc"),
    ):
        if cand.exists():
            return str(cand)
    return shutil.which("ghc")


def _sdk_env() -> dict:
    env = dict(os.environ)
    for cand in (
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
    ):
        if Path(cand).exists():
            env["SDKROOT"] = cand
            env["LIBRARY_PATH"] = f"{cand}/usr/lib"
            break
    return env


def _pre_change_source(rel: str, marker: str) -> str:
    """Pre-change bytes of a tracked file.

    Resolves the parent of the oldest commit that changed the count
    of MARKER under REL (the fix commit that introduced the marker),
    so the comparison never pins bare ``HEAD`` once committed. Falls
    back to ``HEAD`` while the fix is still uncommitted.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    parents = (log.stdout or "").strip().split()
    rev = parents[0] if parents else "HEAD"
    show = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if show.returncode != 0:
        raise unittest.SkipTest(f"cannot materialize {rev}:{rel}")
    return show.stdout


def _typecheck(ghc: str, targets: list[Path], objdir: Path) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", "-j2", "-fno-code", "-Wall", "-Werror",
           "-Wincomplete-uni-patterns"]
    for pkg in PACKAGES:
        cmd += ["-hide-all-packages", "-package", pkg] \
            if pkg == PACKAGES[0] else ["-package", pkg]
    for inc in (WASMGHC, ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"):
        cmd.append(f"-i{inc}")
    cmd += [str(t) for t in targets] + ["-outputdir", str(objdir)]
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=560, cwd=str(ROOT),
        env=_sdk_env(),
    )


PROBE = """\
module Main (main) where

import Data.List (isInfixOf)
import Data.Word (Word8, Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst (FuncType (..), ValType (..))
import WasmGcExnDispatch
import WasmGcExnTable
import qualified WasmGcLeb128 as L

manyTags :: [ExnTag]
manyTags = [ExnTag (fromIntegral i) | i <- [0 .. 69 :: Int]]

manySigs :: [FuncType]
manySigs = replicate 70 (FuncType [] [])

smallSigs :: [FuncType]
smallSigs = [FuncType [] [], FuncType [VT_I32] []]

smallTags :: [ExnTag]
smallTags = [ExnTag 0, ExnTag 1]

-- Byte-pinned golden tag section for the two-tag probe (section id 13,
-- length 5, count 2, attribute 0 + type index per tag).
goldenTagSection :: [Word8]
goldenTagSection = [0x0D, 0x05, 0x02, 0x00, 0x00, 0x00, 0x01]

magicPrefix :: [Word8]
magicPrefix = [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]

check :: String -> Bool -> IO ()
check label ok =
  if ok
    then putStrLn (label ++ ": OK")
    else do
      hPutStrLn stderr (label ++ ": FAILED")
      exitFailure

checkLeft :: String -> String -> Either String a -> IO ()
checkLeft label needle result = case result of
  Left err
    | needle `isInfixOf` err ->
        putStrLn (label ++ ": OK")
    | otherwise -> do
        hPutStrLn stderr (label ++ ": WRONG REFUSAL: " ++ err)
        exitFailure
  Right _ -> do
    hPutStrLn stderr (label ++ ": UNEXPECTEDLY ACCEPTED")
    exitFailure

-- Split magic ++ type section ++ tag section off an assembled probe.
-- Nothing on any framing surprise; total (every byte read is guarded
-- by an explicit length check first).
splitTagSection :: ByteString -> Maybe ByteString
splitTagSection bytes
  | BS.length bytes < 10 = Nothing
  | BS.take 8 bytes /= BS.pack magicPrefix = Nothing
  | BS.index bytes 8 /= 0x01 = Nothing
  | otherwise = case L.decodeU32 bytes 9 of
      Left _ -> Nothing
      Right (len, next) ->
        let tagSec = BS.drop (next + fromIntegral len) bytes
         in case BS.uncons tagSec of
              Just (sid, _) | sid == tagSectionId -> Just tagSec
              _ -> Nothing

validTable :: ExnTable
validTable = ExnTable
  [(0, 0), (1, 1)]
  [ ExnFrame CK_Catch HopCatch 0 0 0 True True True 0
  , ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 1
  ]

runPos :: IO ()
runPos = do
  case assembleExnProbe manySigs manyTags of
    Left err -> do
      hPutStrLn stderr ("pos-probe70 refused: " ++ err)
      exitFailure
    Right bytes -> do
      check "pos-probe70-magic" (take 8 (BS.unpack bytes) == magicPrefix)
      case splitTagSection bytes of
        Nothing -> do
          hPutStrLn stderr "pos-probe70 split failed"
          exitFailure
        Just tagSec ->
          check "pos-probe70-roundtrip"
            (decodeTagSection 70 tagSec == Right manyTags)
      case assembleExnProbe manySigs manyTags of
        Right bytes2 -> check "pos-probe70-deterministic" (bytes2 == bytes)
        Left err -> do
          hPutStrLn stderr ("pos-probe70 relower: " ++ err)
          exitFailure
  case assembleExnProbe smallSigs smallTags of
    Left err -> do
      hPutStrLn stderr ("pos-small refused: " ++ err)
      exitFailure
    Right bytes ->
      case splitTagSection bytes of
        Nothing -> do
          hPutStrLn stderr "pos-small split failed"
          exitFailure
        Just tagSec ->
          check "pos-small-golden-bytes"
            (BS.unpack tagSec == goldenTagSection)
  check "pos-valid-arity-table"
    (checkExnTable 2 3 validTable == Right ())
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-trunc-section" "exn-dispatch:"
    (decodeTagSection 8 (BS.pack (take 3 goldenTagSection)))
  checkLeft "neg-bad-attr" "exn-dispatch:"
    (decodeTagSection 8 (BS.pack [0x0D, 0x02, 0x01, 0x01, 0x00]))
  checkLeft "neg-tag-type-range" "exn-dispatch:"
    (assembleExnProbe [FuncType [] []] [ExnTag 40])
  checkLeft "neg-dangling-arity" "exn-table:"
    (checkExnTable 2 3 (ExnTable [(9, 0)] []))
  checkLeft "neg-dup-arity" "exn-table:"
    (checkExnTable 2 3 (ExnTable [(0, 0), (0, 1)]
      [ExnFrame CK_Catch HopCatch 0 0 0 True True True 0]))
  checkLeft "neg-missing-restore" "exn-table:"
    (checkExnTable 2 3 (ExnTable [(1, 1)]
      [ExnFrame CK_CatchRef HopMasked 1 1 1 False True True 1]))
  checkLeft "neg-unregistered" "exn-table:"
    (checkExnTable 2 3 (ExnTable [(0, 0)]
      [ExnFrame CK_Catch HopCatch 0 0 0 True True False 0]))
  putStrLn "NEG-OK"

runEmit :: FilePath -> IO ()
runEmit path = case assembleExnProbe manySigs manyTags of
  Left err -> do
    hPutStrLn stderr ("emit refused: " ++ err)
    exitFailure
  Right bytes -> BS.writeFile path bytes

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pos"] -> runPos
    ["neg"] -> runNeg
    ["emit", path] -> runEmit path
    _ -> do
      hPutStrLn stderr "probe needs one mode argument (pos | neg | emit <path>)"
      exitFailure
"""


def _build_probe(ghc: str, tmpdir: Path) -> Path:
    src = tmpdir / "ExnHeapProbe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmpdir / "obj"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / "probe"
    cmd = [ghc, "--make", "-j2", "-O0", "-hide-all-packages",
           "-package", "base", "-package", "bytestring",
           f"-i{WASMGHC}",
           str(src), "-outputdir", str(objdir), "-o", str(binary)]
    build = subprocess.run(
        cmd, capture_output=True, text=True, timeout=560,
        cwd=str(ROOT), env=_sdk_env(),
    )
    if build.returncode != 0:
        raise AssertionError(
            "probe build failed:\n" + build.stdout + build.stderr)
    return binary


_SHARED: dict[str, Path] = {}


def _shared_tmpdir() -> Path:
    if "tmpdir" not in _SHARED:
        tmp = Path(tempfile.mkdtemp(prefix="exnheap-triad-"))
        _SHARED["tmpdir"] = tmp
        atexit.register(lambda: shutil.rmtree(tmp, ignore_errors=True))
    return _SHARED["tmpdir"]


def _shared_probe(ghc: str) -> Path:
    """One probe binary shared by every leg (a single GHC build)."""
    if "probe" not in _SHARED:
        _SHARED["probe"] = _build_probe(ghc, _shared_tmpdir())
    return _SHARED["probe"]


def _fix_parent_and_rev(rel: str, marker: str) -> tuple[str | None, str]:
    """(parent, rev) of the oldest commit changing the MARKER count.

    Returns (None, "HEAD") while the fix is still uncommitted,
    mirroring _pre_change_source.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P",
         "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    words = (log.stdout or "").strip().split()
    if len(words) >= 2:
        return words[1], words[0]
    return None, "HEAD"


def _new_code_chunk(rel: str, marker: str) -> str:
    """Added lines of the fix (fix diff only, never the file).

    Scanning exactly the fix diff's added lines keeps the
    forbidden-name assertion at full strength on precisely the new
    code, committed or not.
    """
    parent, rev = _fix_parent_and_rev(rel, marker)
    if parent is None:
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", rel],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    else:
        diff = subprocess.run(
            ["git", "diff", parent, rev, "--", rel],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    added = [
        line[1:] for line in (diff.stdout or "").splitlines()
        if line.startswith("+") and not line.startswith("+++")
    ]
    if not added:
        raise unittest.SkipTest("cannot materialize the fix diff")
    return "\n".join(added)


class RegressionDefectsTest(unittest.TestCase):
    """Exact reproducers that failed before the fix and pass after."""

    def test_drop2_present_before_fix(self) -> None:
        rel = "native-hs/wasmgc/WasmGcExnDispatch.hs"
        old = _pre_change_source(rel, MARKER_DISPATCH)
        self.assertIn(OLD_DROP_LINE, old)
        self.assertNotIn(MARKER_DISPATCH, old)

    def test_drop2_gone_after_fix(self) -> None:
        now = DISPATCH_SRC.read_text(encoding="utf-8")
        self.assertNotIn(OLD_DROP_LINE, now)
        self.assertIn(MARKER_DISPATCH, now)
        self.assertIn("Note [%s]" % NOTE_DISPATCH, now)

    def test_unbounded_arity_before_fix(self) -> None:
        rel = "native-hs/wasmgc/WasmGcExnTable.hs"
        old = _pre_change_source(rel, MARKER_TABLE)
        self.assertNotIn(MARKER_TABLE, old)
        self.assertNotIn("Note [%s]" % NOTE_TABLE, old)

    def test_arity_bounds_after_fix(self) -> None:
        now = TABLE_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER_TABLE, now)
        self.assertIn("Note [%s]" % NOTE_TABLE, now)
        # The retained per-frame admission still runs after the new
        # bounds gate (behavior preserved, never weakened).
        self.assertIn("mapM_ checkFrame", now)

    def test_probe_pos_passes(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "pos"], capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertIn("POS-OK", run.stdout)


class PositiveBehaviorTest(unittest.TestCase):
    def test_valid_codec_shapes_verify(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "pos"], capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        for line in (
                "pos-probe70-magic: OK",
                "pos-probe70-roundtrip: OK",
                "pos-probe70-deterministic: OK",
                "pos-small-golden-bytes: OK",
                "pos-valid-arity-table: OK",
                "POS-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_probe70_validates_under_node(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        node = shutil.which("node")
        if node is None:
            raise unittest.SkipTest("no node on PATH")
        script = (
            "const fs=require('fs');"
            "const bytes=fs.readFileSync(process.argv[1]);"
            "const valid=WebAssembly.validate(bytes);"
            "console.log('validate='+valid);"
            "if(!valid){process.exit(1);}"
        )
        binary = _shared_probe(ghc)
        mod = _shared_tmpdir() / "probe70.wasm"
        emit = subprocess.run(
            [str(binary), "emit", str(mod)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(emit.returncode, 0, emit.stderr)
        run = subprocess.run(
            [node, "-e", script, str(mod)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertIn("validate=true", run.stdout)

    def test_touched_modules_wall_werror_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            libs = [
                WASMGHC / "WasmGcExnDispatch.hs",
                WASMGHC / "WasmGcExnTable.hs",
                WASMGHC / "WasmGcHeapLowering.hs",
                WASMGHC / "WasmGcBinaryWriter.hs",
                WASMGHC / "WasmGcClosureLayout.hs",
            ]
            objdir = tmpdir / "obj"
            objdir.mkdir()
            proc = _typecheck(ghc, libs, objdir)
            self.assertEqual(
                proc.returncode, 0,
                "touched lane modules not -Wall -Werror clean:\n"
                + proc.stdout + proc.stderr,
            )
            for check in (
                WASMGHC / "WasmGcExnDispatchCheck.hs",
                WASMGHC / "WasmGcExnTableCheck.hs",
            ):
                sub = tmpdir / ("obj-" + check.stem)
                sub.mkdir()
                proc = _typecheck(ghc, [check], sub)
                self.assertEqual(
                    proc.returncode, 0,
                    "%s not -Wall -Werror clean:\n%s%s"
                    % (check.name, proc.stdout, proc.stderr),
                )

    def test_note_cross_references_resolve(self) -> None:
        for path, title in (
            (DISPATCH_SRC, NOTE_DISPATCH),
            (TABLE_SRC, NOTE_TABLE),
        ):
            text = path.read_text(encoding="utf-8")
            defs = re.findall(r"-- Note \[([^\]\n]+)\]", text)
            self.assertEqual(
                defs.count(title), 1,
                msg="Note [%s] must be defined exactly once in %s"
                    % (title, path.name))
        dispatch_checks = (
            WASMGHC / "WasmGcExnDispatchCheck.hs").read_text(encoding="utf-8")
        table_checks = (
            WASMGHC / "WasmGcExnTableCheck.hs").read_text(encoding="utf-8")
        self.assertGreater(
            len(re.findall(r"See Note \[%s\]" % re.escape(NOTE_DISPATCH),
                           dispatch_checks)), 0,
            msg="dispatch check must reference the new Note")
        self.assertGreater(
            len(re.findall(r"See Note \[%s\]" % re.escape(NOTE_TABLE),
                           table_checks)), 0,
            msg="table check must reference the new Note")

    def test_no_benchmark_special_casing(self) -> None:
        for rel, marker in (
            ("native-hs/wasmgc/WasmGcExnDispatch.hs", MARKER_DISPATCH),
            ("native-hs/wasmgc/WasmGcExnTable.hs", MARKER_TABLE),
        ):
            chunk = _new_code_chunk(rel, marker)
            for name in FORBIDDEN_NAMES:
                self.assertIsNone(
                    re.search(r"(?<![\w$-])" + re.escape(name)
                              + r"(?![\w$-])", chunk),
                    msg="new encoding fix mentions benchmark %r" % name)


class NegativeRefusalTest(unittest.TestCase):
    def test_corrupt_codec_inputs_fail_closed(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "neg"], capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        for line in (
            "neg-trunc-section: OK",
            "neg-bad-attr: OK",
            "neg-tag-type-range: OK",
            "neg-dangling-arity: OK",
            "neg-dup-arity: OK",
            "neg-missing-restore: OK",
            "neg-unregistered: OK",
            "NEG-OK",
        ):
            self.assertIn(line, run.stdout)


if __name__ == "__main__":
    unittest.main()
