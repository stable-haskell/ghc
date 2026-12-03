#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-writer-heap-p0 triad (INV-QUAL-007): WasmGC writer and
heap encoding/validation gaps.

Two real defects in the ``.hs -> MSTG -> WasmGC`` encoding slices, both
demonstrated failing-first against the pre-change tree and fixed in
``native-hs/wasmgc`` (no benchmark, symbol, or constant special-casing,
INV-QUAL-006; fixtures are hand-built codec immediates over the owned
slices only, never benchmark kernels or hand-emitted ASTs/IRs,
INV-TEST-004):

1. ``WasmGcBinaryWriter.writeWasm`` wrapped out-of-range ``i32.const``
   / ``i64.const`` literals modulo 2^32/2^64 via ``fromInteger``
   instead of refusing them: ``I_I32Const (2^31)`` silently encoded to
   ``-2^31``. Fixed with fail-closed ``checkConstBounds`` /
   ``writeWasmEither`` (``writer:`` prefix;
   ``Note [Const varint bounds in the WasmGC writer]``), keeping
   ``writeWasm`` byte-identical on valid inputs and routing both slice
   emitters (``WasmGcClosureLayout.emitAndVerify``,
   ``WasmGcHeapLowering.emitProbeBytes``) through the checked path.
2. ``WasmGcHeapLowering.emitProbeBytes`` never pinned the canonical
   closure payload shapes: a rec group with the ``$ConStruct``
   supertype edge stripped (payload-offset/dispatch backbone lost)
   still passed ``checkRecContractive``, the AST verifier, and the
   byte-level verifier, emitting "verified" bytes for a broken
   hierarchy. Fixed by pinning every descriptor (arity, supertype
   edges, struct arities, field mutabilities, value sorts with packed
   sorts refused, shared tail signature) in ``checkClosureShapes``
   (``heap-lowering:`` prefix;
   ``Note [Closure payload offsets in the WasmGC heap]``), run by
   ``emitProbeBytes`` before any emission.

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces each marker, resolved dynamically via
  ``git log --reverse --format=%P -S <marker>``; ``HEAD`` while
  uncommitted) wraps the overflowing literal and lacks both markers;
  the fixed tree refuses it and pins the canonical shapes.
* positive (+): a probe through the REAL codec stack
  (``writeWasmEither`` + ``checkClosureShapes`` + ``emitProbeBytes`` +
  ``verifyWasmGcBytes`` + deterministic re-emission) round-trips the
  canonical probe, keeps valid-path bytes identical to ``writeWasm``,
  admits boundary literals, and all touched modules typecheck
  ``-Wall -Werror`` clean; both new ``Note`` cross-references resolve
  and the new code names no benchmark kernel (INV-QUAL-006).
* negative (-): out-of-range ``i32``/``i64`` literals (top-level and
  nested in blocks), supers-stripped / immutable-thunk /
  packed-payload closure groups, truncated sections, and bad magic all
  fail closed with the ``writer:``/``heap-lowering:``/``verify-wasmgc:``
  prefix (never a crash, never a success).
* external validators (``wasmtime compile``, ``wasm-tools validate``)
  run against the emitted probe module when present on ``PATH`` and
  report ``SKIP`` otherwise (informational).

INV-TEST-004: the fixtures are minimal codec-encoding probes over the
owned ``WasmGcBinaryWriter``/``WasmGcHeapLowering`` slices only; no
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
WRITER_SRC = WASMGHC / "WasmGcBinaryWriter.hs"
LAYOUT_SRC = WASMGHC / "WasmGcClosureLayout.hs"
HEAP_SRC = WASMGHC / "WasmGcHeapLowering.hs"

MARKER_WRITER = "writeWasmEither"
NOTE_WRITER = "Const varint bounds in the WasmGC writer"
OLD_WRAP_LINE = "wrap modulo 2^32"

MARKER_HEAP = "checkClosureShapes"
NOTE_HEAP = "Closure payload offsets in the WasmGC heap"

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
import Data.Word (Word32)
import System.Directory (findExecutable)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS

import WasmGcAst
import WasmGcBinaryWriter (checkConstBounds, writeWasm, writeWasmEither)
import WasmGcHeapLowering
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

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

tagField :: FieldType
tagField = FieldType False (ST_Val VT_I32)

anyField :: FieldType
anyField = FieldType False (ST_Val (VT_Ref (RefType True HT_Any)))

conStruct :: SubType
conStruct = SubType True [closureHeaderIdx] (CT_Struct [tagField, anyField])

-- Replace one flattened subtype of a rec group (total: out-of-range
-- indices leave the group unchanged, which the shape gate refuses).
setSub :: Word32 -> SubType -> RecGroup -> RecGroup
setSub idx sub (RecGroup subs) =
  RecGroup [if i == idx then sub else s | (i, s) <- zip [(0 :: Word32) ..] subs]

withGroup :: RecGroup -> WasmModule
withGroup rg = probeHeapModule { wmTypes = [rg] }

-- One-function module carrying a single constant instruction.
constMod :: Instr -> WasmModule
constMod instr =
  WasmModule
    { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32]))]]
    , wmImports = []
    , wmFuncs = [WasmFunc 0 [] [instr] "f"]
    , wmGlobals = []
    , wmExports = []
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    }

runPos :: IO ()
runPos = do
  check "pos-shape-canonical"
    (checkClosureShapes [closureRecGroup] == Right ())
  check "pos-contractive-canonical"
    (checkRecContractive [closureRecGroup] == Right ())
  check "pos-thunk-mutable" thunkValueMutable
  check "pos-i32-bounds"
    ( checkConstBounds (constMod (I_I32Const (2 ^ (31 :: Int) - 1))) == Right ()
        && checkConstBounds (constMod (I_I32Const (-(2 ^ (31 :: Int))))) == Right ()
    )
  check "pos-i64-bounds"
    ( checkConstBounds (constMod (I_I64Const (2 ^ (63 :: Int) - 1))) == Right ()
        && checkConstBounds (constMod (I_I64Const (-(2 ^ (63 :: Int))))) == Right ()
    )
  check "pos-nested-const"
    ( checkConstBounds
        (constMod (I_Block BT_Empty [I_I32Const 7, I_Drop, I_I32Const 1]))
        == Right ()
    )
  case emitProbeBytes probeHeapModule of
    Left err -> do
      hPutStrLn stderr ("pos-emit refused: " ++ err)
      exitFailure
    Right (bytes, _) -> do
      check "pos-emit-verifies" True
      case writeWasmEither probeHeapModule of
        Left err -> do
          hPutStrLn stderr ("pos-checked refused: " ++ err)
          exitFailure
        Right checked ->
          check "pos-checked-matches-writer" (checked == writeWasm probeHeapModule)
      case writeWasmEither probeHeapModule of
        Right bytes2 -> check "pos-deterministic" (bytes2 == bytes)
        Left err -> do
          hPutStrLn stderr ("pos-relower refused: " ++ err)
          exitFailure
      check "pos-bytes-nonempty" (not (BS.null bytes))
      case verifyWasmGcBytes bytes of
        Left err -> do
          hPutStrLn stderr ("pos-reverify refused: " ++ err)
          exitFailure
        Right _ -> check "pos-reverify" True
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-i32-hi" "writer:"
    (checkConstBounds (constMod (I_I32Const (2 ^ (31 :: Int)))))
  checkLeft "neg-i32-lo" "writer:"
    (checkConstBounds (constMod (I_I32Const (-(2 ^ (31 :: Int)) - 1))))
  checkLeft "neg-i64-hi" "writer:"
    (checkConstBounds (constMod (I_I64Const (2 ^ (63 :: Int)))))
  checkLeft "neg-i64-lo" "writer:"
    (checkConstBounds (constMod (I_I64Const (-(2 ^ (63 :: Int)) - 1))))
  checkLeft "neg-nested-const" "writer:"
    (writeWasmEither
      (constMod (I_Block BT_Empty [I_I32Const (2 ^ (31 :: Int))])))
  checkLeft "neg-global-const" "writer:"
    (writeWasmEither
      ((constMod (I_I32Const 0))
        { wmGlobals =
            [WasmGlobal False VT_I32 [I_I64Const (2 ^ (63 :: Int))]]
        }))
  let stripped = case closureRecGroup of
        RecGroup (hdr : _ : rest) ->
          RecGroup (hdr : conStruct { stSupers = [] } : rest)
        RecGroup _ -> closureRecGroup
      strippedMod = withGroup stripped
  case verifyWasmModule strippedMod of
    Right _ -> check "neg-unshaped-passes-verifier" True
    Left err -> do
      hPutStrLn stderr ("unexpected verifier refusal: " ++ err)
      exitFailure
  checkLeft "neg-unshaped-shape-gate" "heap-lowering:"
    (checkClosureShapes [stripped])
  checkLeft "neg-unshaped-emit" "heap-lowering:"
    (emitProbeBytes strippedMod)
  let immThunk =
        setSub thunkStructIdx
          (SubType True [closureHeaderIdx]
            (CT_Struct [tagField, anyField]))
          closureRecGroup
  checkLeft "neg-immutable-thunk" "heap-lowering:"
    (checkClosureShapes [immThunk])
  checkLeft "neg-immutable-thunk-emit" "heap-lowering:"
    (emitProbeBytes (withGroup immThunk))
  let packedCon =
        setSub conStructIdx
          (SubType True [closureHeaderIdx]
            (CT_Struct [tagField, FieldType False ST_Pack8]))
          closureRecGroup
  checkLeft "neg-packed-payload" "heap-lowering:"
    (checkClosureShapes [packedCon])
  checkLeft "neg-packed-payload-emit" "heap-lowering:"
    (emitProbeBytes (withGroup packedCon))
  let badSig =
        setSub tailSigIdx
          (SubType True [] (CT_Func (FuncType [] [VT_I32])))
          closureRecGroup
  checkLeft "neg-tail-sig" "heap-lowering:"
    (checkClosureShapes [badSig])
  case emitProbeBytes probeHeapModule of
    Left err -> do
      hPutStrLn stderr ("neg-plants refused: " ++ err)
      exitFailure
    Right (bytes, _) -> do
      checkLeft "neg-truncated-section" "verify-wasmgc:"
        (verifyWasmGcBytes (BS.take 9 bytes))
      checkLeft "neg-bad-magic" "verify-wasmgc:"
        (verifyWasmGcBytes (BS.pack [0x01, 0x02, 0x03, 0x04]))
      checkLeft "neg-truncated-tail" "verify-wasmgc:"
        (verifyWasmGcBytes (BS.take (BS.length bytes - 1) bytes))
  putStrLn "NEG-OK"

runEmit :: FilePath -> IO ()
runEmit path = case emitProbeBytes probeHeapModule of
  Left err -> do
    hPutStrLn stderr ("emit refused: " ++ err)
    exitFailure
  Right (bytes, _) -> BS.writeFile path bytes

runExternal :: IO ()
runExternal = mapM_ runOne probeExternalValidatorNames
  where
    runOne (tool, _args) = do
      found <- findExecutable tool
      case found of
        Nothing ->
          putStrLn ("INFO external/" ++ tool ++ ": SKIP (not on PATH)")
        Just _ ->
          putStrLn ("INFO external/" ++ tool ++ ": present")

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pos"] -> runPos
    ["neg"] -> runNeg
    ["emit", path] -> runEmit path
    ["external"] -> runExternal
    _ -> do
      hPutStrLn stderr "probe needs one mode argument (pos | neg | emit <path> | external)"
      exitFailure
"""


def _build_probe(ghc: str, tmpdir: Path) -> Path:
    src = tmpdir / "WriterHeapProbe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmpdir / "obj"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / "probe"
    cmd = [ghc, "--make", "-j2", "-O0", "-hide-all-packages",
           "-package", "base", "-package", "bytestring",
           "-package", "directory", "-package", "filepath",
           "-package", "process",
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
        tmp = Path(tempfile.mkdtemp(prefix="writerheap-triad-"))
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

    def test_wrap_present_before_fix(self) -> None:
        rel = "native-hs/wasmgc/WasmGcBinaryWriter.hs"
        old = _pre_change_source(rel, MARKER_WRITER)
        self.assertIn(OLD_WRAP_LINE, old)
        self.assertNotIn(MARKER_WRITER, old)

    def test_checked_emission_after_fix(self) -> None:
        now = WRITER_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER_WRITER, now)
        self.assertIn("Note [%s]" % NOTE_WRITER, now)
        self.assertIn("checkConstBounds", now)
        # The historic wrapping path is preserved for valid inputs
        # (behavior preserved, never weakened).
        self.assertIn(OLD_WRAP_LINE, now)
        self.assertIn("writeWasm :: WasmModule -> ByteString", now)

    def test_shape_gate_before_fix(self) -> None:
        rel = "native-hs/wasmgc/WasmGcHeapLowering.hs"
        old = _pre_change_source(rel, MARKER_HEAP)
        self.assertNotIn(MARKER_HEAP, old)
        self.assertNotIn("Note [%s]" % NOTE_HEAP, old)

    def test_shape_gate_after_fix(self) -> None:
        now = HEAP_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER_HEAP, now)
        self.assertIn("Note [%s]" % NOTE_HEAP, now)
        # The retained contractiveness gate and mutability witness
        # still run alongside the new shape gate.
        self.assertIn("checkRecContractive", now)
        self.assertIn("thunkValueMutable", now)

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

    def test_probe_neg_passes(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "neg"], capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertIn("NEG-OK", run.stdout)


class PositiveBehaviorTest(unittest.TestCase):
    def test_valid_shapes_verify(self) -> None:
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
                "pos-shape-canonical: OK",
                "pos-contractive-canonical: OK",
                "pos-thunk-mutable: OK",
                "pos-i32-bounds: OK",
                "pos-i64-bounds: OK",
                "pos-nested-const: OK",
                "pos-emit-verifies: OK",
                "pos-checked-matches-writer: OK",
                "pos-deterministic: OK",
                "pos-bytes-nonempty: OK",
                "pos-reverify: OK",
                "POS-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_checked_bytes_match_writer_on_probe(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "pos"], capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertIn("pos-checked-matches-writer: OK", run.stdout)

    def test_touched_modules_wall_werror_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            # The two check binaries both define ``Main``; typecheck
            # each entry point separately with the shared libraries.
            libs = [WRITER_SRC, LAYOUT_SRC, HEAP_SRC]
            for entry in ("WasmGcHeapCheck.hs",
                          "WasmGcClosureSliceCheck.hs"):
                objdir = tmpdir / ("obj-" + entry)
                objdir.mkdir()
                proc = _typecheck(
                    ghc, libs + [WASMGHC / entry], objdir)
                self.assertEqual(
                    proc.returncode, 0,
                    "touched modules not -Wall -Werror clean"
                    " (%s):\n%s%s" % (entry, proc.stdout, proc.stderr),
                )

    def test_note_cross_references_resolve(self) -> None:
        for path, title in (
                (WRITER_SRC, NOTE_WRITER),
                (HEAP_SRC, NOTE_HEAP),
        ):
            text = path.read_text(encoding="utf-8")
            defs = re.findall(r"-- Note \[([^\]\n]+)\]", text)
            self.assertEqual(
                defs.count(title), 1,
                msg="Note [%s] must be defined exactly once in %s"
                % (title, path.name))
        for path, title in (
                (WRITER_SRC, NOTE_WRITER),
                (HEAP_SRC, NOTE_WRITER),
                (LAYOUT_SRC, NOTE_WRITER),
                (HEAP_SRC, NOTE_HEAP),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertGreater(
                len(re.findall(
                    r"See Note \[%s\]" % re.escape(title), text)),
                0,
                msg="%s must reference Note [%s]" % (path.name, title))

    def test_no_benchmark_special_casing(self) -> None:
        for rel, marker in (
                ("native-hs/wasmgc/WasmGcBinaryWriter.hs", MARKER_WRITER),
                ("native-hs/wasmgc/WasmGcHeapLowering.hs", MARKER_HEAP),
                ("native-hs/wasmgc/WasmGcClosureLayout.hs", "writeWasmEither"),
        ):
            chunk = _new_code_chunk(rel, marker)
            for name in FORBIDDEN_NAMES:
                self.assertIsNone(
                    re.search(r"(?<![\w$-])" + re.escape(name)
                              + r"(?![\w$-])", chunk),
                    msg="new code in %s mentions benchmark %r" % (rel, name))

    def test_external_validators_probe(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "external"], capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        for tool in ("wasmtime", "wasm-tools"):
            self.assertIn("INFO external/%s:" % tool, run.stdout)
        mod = _shared_tmpdir() / "writer-heap-probe.wasm"
        emit = subprocess.run(
            [str(binary), "emit", str(mod)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(emit.returncode, 0, emit.stderr)
        for tool, args in (
                ("wasmtime", ["compile"]),
                ("wasm-tools", ["validate"]),
        ):
            if shutil.which(tool) is None:
                continue
            check = subprocess.run(
                [tool] + args + [str(mod)],
                capture_output=True, text=True, timeout=300,
            )
            self.assertEqual(
                check.returncode, 0,
                "%s %s failed:\n%s%s" % (
                    tool, " ".join(args), check.stdout, check.stderr))


class NegativeRefusalTest(unittest.TestCase):
    def test_malformed_inputs_fail_closed(self) -> None:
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
                "neg-i32-hi: OK",
                "neg-i32-lo: OK",
                "neg-i64-hi: OK",
                "neg-i64-lo: OK",
                "neg-nested-const: OK",
                "neg-global-const: OK",
                "neg-unshaped-passes-verifier: OK",
                "neg-unshaped-shape-gate: OK",
                "neg-unshaped-emit: OK",
                "neg-immutable-thunk: OK",
                "neg-immutable-thunk-emit: OK",
                "neg-packed-payload: OK",
                "neg-packed-payload-emit: OK",
                "neg-tail-sig: OK",
                "neg-truncated-section: OK",
                "neg-bad-magic: OK",
                "neg-truncated-tail: OK",
                "NEG-OK",
            ):
                self.assertIn(line, run.stdout)


if __name__ == "__main__":
    unittest.main()


