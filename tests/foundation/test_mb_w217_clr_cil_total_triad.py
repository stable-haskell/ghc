#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 217 triad: total Prelude elimination across the CLR CIL slice.

Owned ``native-hs/clr/`` modules: ``CilBlobSig``, ``CilDllWriter``,
``JstgToCil`` (INV-QUAL-004).

Defects fixed in this slice:

* ``CilDllWriter`` used partial ``init`` over three ``scanl (+)``
  prefix-sum spines (parameter starts, per-typedef field/method
  starts, metadata stream offsets) and partial ``last`` for the final
  placed body end;
* ``JstgToCil`` folded with lazy ``foldl`` (15 sites: free-variable
  scans, literal parsers, continuation veto fixpoints, case-type
  unification) and indexed with partial ``(!!)`` (continuation
  ``paramOrder``/``args`` positions, ~40 hot ``ConData`` lane sites,
  variable lane projections) plus partial ``last`` over the stateful
  callee signature;
* ``CilBlobSig`` audited clean: no partial calls, no folds.

Fix (semantics preserved, CLR ``.dll``/CIL emission byte-identical):

* ``CilDllWriter.scanStarts`` (``Note [Total Scan Starts]``) replaces
  all three ``init (scanl (+) base counts)`` sites; ``bodyEnd`` reaches
  the final end through the reversed spine;
* ``JstgToCil.indexList``/``totalLast`` (``Note [Total List
  Indexing]``) replace every ``(!!)``/``last`` site fail-closed; the
  hot ``ConData`` lanes are named once (``conDataR0``/``conDataR1``/
  ``conDataX0``) with the lane lists built from them, and variable
  lane projections refuse closed via ``mapM laneSite``;
* every fold goes through strict qualified ``Data.List.foldl'``
  behind ``import qualified Data.List (foldl')`` (portable on GHC
  9.8.4, whose ``Prelude`` lacks ``foldl'``, and GHC 9.14, whose
  ``Prelude`` re-exports it).

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial
  tokens (comments and string literals stripped first), exact new
  total shapes, strict ``-Wall -Werror`` compilation of all 3 modules
  on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``), zero
  ``.hi``/``.o`` under ``native-hs/``, and a runnable probe pinning
  blob roundtrips, signature shapes, ``scanStarts`` values, and
  deterministic ``writeDll`` emission;
* positive (+): qualified-``foldl'`` idiom where folds are used, total
  helper shapes, preserved emission constants and lane identities,
  Python mirrors agreeing with the replaced shapes on valid
  (non-empty, boundary) inputs, and probe success cases;
* negative (-): mirrors and probe refusing empty lists,
  out-of-range/negative indices, truncated blobs, over-range counts,
  and nil coded indexes fail-closed, plus detector fixtures refusing
  bare-partial spellings.

A second runnable probe drives the ``JstgToCil`` lowering engine
itself through the public interface with the real GHC engine:
``indexList``/``totalLast`` on real values, ``lowerDoc``,
``lowerDocWithName``, ``lowerDocWithEntry`` (success plus
missing-entry refusal), ``lowerDocLenient``, and
``lowerBootAssembly`` on synthetic documents, including a strict
``ConFields`` case that lowers for real through ``mapM laneSite`` +
``indexList``, plus the empty-document refusal. The runtime engine
probe builds on GHC 9.14 only (runtime behavior of this pure code is
compiler-independent; both compilers are verified by the strict
``-fno-code`` gate above).
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "CilBlobSig.hs",
    "CilDllWriter.hs",
    "JstgToCil.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry
# the qualified import and spell every use qualified.
FOLD_MODULES = [
    "CilDllWriter.hs",
    "JstgToCil.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "CilBlobSig.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = ["-inative-hs/clr", "-inative-hs/jstg"]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/Map lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-fno-code",
        *(f"native-hs/clr/{n}" for n in OWNED),
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def mirror_scanStarts(base: int, counts: list[int]) -> list[int]:
    """Python mirror of `scanStarts` (old `init (scanl (+) ...)` shape)."""
    out: list[int] = []
    acc = base
    for c in counts:
        out.append(acc)
        acc += c
    return out


def mirror_indexList(xs: list, i: int):
    """Python mirror of `indexList` (fail-closed `Maybe`)."""
    if i < 0 or i >= len(xs):
        return None
    return xs[i]


def mirror_totalLast(xs: list):
    """Python mirror of `totalLast` (fail-closed `Maybe`)."""
    if not xs:
        return None
    return xs[-1]


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact new total shapes -----------------------
    "r-blob-cu-roundtrip",
    "r-blob-ci-roundtrip",
    "r-scanstarts-values",
    "r-methoddefsig-shape",
    "r-dll-deterministic",
    # -- positive: preserved emission behavior ---------------------
    "p-dll-method",
    "p-blob-primitives",
    # -- negative: fail-closed refusals -----------------------------
    "n-dll-empty-types",
    "n-cu-truncated",
    "n-cu-truncated2",
    "n-cu-sigcount",
    "n-coded-nil",
    "n-field-badcode",
    "n-methoddefsig-empty",
]


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc = find_ghc914()
    if ghc is not None:
        ghc_dir = str(Path(ghc).parent)
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


PROBE = r"""module Main (main) where

import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.ByteString as BS
import Data.Word (Word8, Word32)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef
  , sysObject
  , version0000
  )
import CilBlobSig
  ( TypeDefOrRef (..)
  , decodeCompressedInt
  , decodeCompressedUInt
  , decodeFieldSig
  , decodeMethodDefSig
  , encodeCompressedInt
  , encodeCompressedUInt
  , encodeFieldSig
  , encodeMethodDefSig
  , encodeSigCount
  , encodeTypeDefOrRef
  , encodeTypeSig
  , maxSigCount
  )
import CilDllWriter (scanStarts, writeDll)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W217 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

expectLeft :: IORef Int -> String -> Either String a -> IO ()
expectLeft ref name got = case got of
  Left err -> report ref name True (take 120 err)
  Right _ -> report ref name False "want Left, got Right"

noResolve :: CilTypeRef -> Either String TypeDefOrRef
noResolve _ = Left "w217probe: no resolve"

noUnresolve :: TypeDefOrRef -> Either String CilTypeRef
noUnresolve _ = Left "w217probe: no unresolve"

tinyMethod :: CilMethod
tinyMethod = CilMethod "Run" TVoid [] True True False True [] Nothing
  [IRet] Nothing False

tinyAsm :: CilAssembly
tinyAsm = CilAssembly "w217probe" version0000 [tinyType] Nothing
  where
    tinyType = CilTypeDef
      { tdNamespace = "W217"
      , tdName = "Probe"
      , tdPublic = True
      , tdSealed = True
      , tdAbstract = False
      , tdExtends = sysObject
      , tdFields = []
      , tdMethods = [tinyMethod]
      }

emptyAsm :: CilAssembly
emptyAsm = CilAssembly "w217empty" version0000 [] Nothing

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact new total shapes -------------------------
  let cuVals :: [Word32]
      cuVals = [0, 1, 0x7F, 0x80, 0x3FFF, 0x4000, 0x1FFFFFFF]
      cuOk = and
        [ decodeCompressedUInt (encodeCompressedUInt v) == Right (v, [])
        | v <- cuVals
        ]
  expectEq ref "r-blob-cu-roundtrip" True cuOk
  let ciVals = [-64, -1, 0, 63, -8192, 8191, -0x10000000, 0x0FFFFFFF]
      ciOk = and
        [ case encodeCompressedInt v of
            Left _ -> False
            Right bs -> decodeCompressedInt bs == Right (v, [])
        | v <- ciVals
        ]
  expectEq ref "r-blob-ci-roundtrip" True ciOk
  expectEq ref "r-scanstarts-values"
    ([1, 3, 6], [] :: [Int], [5, 6])
    (scanStarts 1 [2, 3, 0], scanStarts 1 [], scanStarts 5 [1, 2])
  let sigBytes = encodeMethodDefSig noResolve False 0 TVoid []
  expectEq ref "r-methoddefsig-shape" (Right [0x00, 0x00, 0x01]) sigBytes
  let dllA = writeDll tinyAsm
      dllB = writeDll tinyAsm
  case (dllA, dllB) of
    (Right a, Right b) ->
      expectEq ref "r-dll-deterministic" True (a == b && not (BS.null a))
    (Left err, _) -> report ref "r-dll-deterministic" False err
    (Right _, Left err) -> report ref "r-dll-deterministic" False err
  -- -- positive: preserved emission behavior -----------------------
  expectEq ref "n-dll-empty-types" (Left "CilDllWriter: empty type list")
    (fmap (const ()) (writeDll emptyAsm))
  case writeDll tinyAsm of
    Right dll -> report ref "p-dll-method" (not (BS.null dll)) "method emits"
    Left err -> report ref "p-dll-method" False err
  expectEq ref "p-blob-primitives"
    (Right [0x08], Right [0x06, 0x08])
    (encodeTypeSig noResolve TInt32, encodeFieldSig noResolve TInt32)
  -- -- negative: fail-closed refusals --------------------------------
  expectLeft ref "n-cu-truncated"
    (decodeCompressedUInt ([] :: [Word8]))
  let trunc2 = decodeCompressedUInt ([0x80] :: [Word8])
      trunc4 = decodeCompressedUInt ([0xC0, 0x01, 0x02] :: [Word8])
  expectEq ref "n-cu-truncated2" (True, True)
    (isLeft trunc2, isLeft trunc4)
  expectLeft ref "n-cu-sigcount" (encodeSigCount (maxSigCount + 1))
  expectLeft ref "n-coded-nil" (encodeTypeDefOrRef (TDORTypeDef 0))
  expectLeft ref "n-field-badcode"
    (decodeFieldSig noUnresolve ([0x00] :: [Word8]))
  expectLeft ref "n-methoddefsig-empty"
    (decodeMethodDefSig noUnresolve ([] :: [Word8]))
  fails <- readIORef ref
  putStrLn ("W217 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w217-clr-cil-probe: FAILURES" >> exitFailure
    else return ()
"""


def owned_text(name: str) -> str:
    return (CLR / name).read_text(encoding="utf-8")


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_three_compile_wall_werror_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w217-strict-{tag}-") as out:
                proc = run_ghc_strict(ghc, out)
                self.assertEqual(
                    proc.returncode, 0,
                    f"strict compile failed on GHC {tag}:\n"
                    f"{proc.stderr[-4000:]}",
                )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(owned_text(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(owned_text(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(owned_text(name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(owned_text(name)), [],
                             f"partial Prelude call in {name}")

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_old_partial_spellings_gone(self) -> None:
        gone = [
            ("CilDllWriter.hs", "init (scanl"),
            ("CilDllWriter.hs", "last pds"),
            ("JstgToCil.hs", "paramOrder !! i"),
            ("JstgToCil.hs", "args !! idx"),
            ("JstgToCil.hs", "conDataRLanes !! "),
            ("JstgToCil.hs", "conDataXLanes !! "),
            ("JstgToCil.hs", "last wanteds"),
        ]
        for name, needle in gone:
            self.assertNotIn(needle, strip_noise(owned_text(name)),
                             f"old partial spelling remains in {name}: {needle}")

    def test_new_total_shapes_present(self) -> None:
        dll = owned_text("CilDllWriter.hs")
        for needle in (
            "Note [Total Scan Starts]",
            "scanStarts :: Int -> [Int] -> [Int]",
            "scanStarts base counts = take (length counts) (scanl (+) base counts)",
            "paramStarts = scanStarts 1 paramCounts",
            "in scanStarts 1",
            "offsets = scanStarts (headerSize + headersSize)",
            "case reverse pds of",
        ):
            self.assertIn(needle, dll, f"missing total shape: {needle}")
        cil = owned_text("JstgToCil.hs")
        for needle in (
            "Note [Total List Indexing]",
            "indexList :: [a] -> Int -> Maybe a",
            "totalLast :: [a] -> Maybe a",
            "conDataR0 :: FieldRefSite",
            "conDataR1 :: FieldRefSite",
            "conDataX0 :: FieldRefSite",
            "[ conDataR0",
            "[ conDataX0",
            "indexList paramOrder i == Just (identKey v)",
            "case indexList args idx of",
            "case totalLast wanteds of",
            "sites <- mapM laneSite lanes",
            "constructor lane out of range",
        ):
            self.assertIn(needle, cil, f"missing total shape: {needle}")


class PositiveTests(unittest.TestCase):
    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            raw = owned_text(name)
            for needle in (QUALIFIED_IMPORT, "Data.List.foldl'"):
                self.assertTrue(needle in raw, f"{name}: missing {needle}")

    def test_no_fold_spelling_where_unused(self) -> None:
        for name in NOFOLD_MODULES:
            self.assertNotIn("foldl'", _code(CLR / name), name)

    def test_total_helper_signatures(self) -> None:
        cil = owned_text("JstgToCil.hs")
        for line in (
            "indexList :: [a] -> Int -> Maybe a",
            "indexList xs i",
            "go (y : _) 0 = Just y",
            "totalLast :: [a] -> Maybe a",
            "totalLast = Data.List.foldl' step Nothing",
        ):
            self.assertTrue(line in cil, f"missing helper line: {line}")
        dll = owned_text("CilDllWriter.hs")
        self.assertIn("See Note [B3 CLR Emit Perf]", dll)

    def test_lane_identities_preserved(self) -> None:
        cil = owned_text("JstgToCil.hs")
        for needle in (
            'conDataR0 = FieldRefSite conDataRef "r0" TObject',
            'conDataR1 = FieldRefSite conDataRef "r1" TObject',
            'conDataX0 = FieldRefSite conDataRef "x0" TInt64',
            'FieldRefSite conDataRef "d0" TFloat64',
        ):
            self.assertTrue(needle in cil, f"lost lane identity: {needle}")

    def test_emission_constants_preserved(self) -> None:
        dll = owned_text("CilDllWriter.hs")
        for needle in (
            'metadataVersionString = "v4.0.30319"',
            "peTimeDateStamp = 0",
            "cliFlagsILOnly = 0x00000001",
        ):
            self.assertTrue(needle in dll, f"lost emission constant: {needle}")

    def test_mirror_agrees_with_old_shapes_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_scanStarts(1, [2, 3, 0]), [1, 3, 6])
        self.assertEqual(mirror_scanStarts(1, []), [])
        self.assertEqual(mirror_scanStarts(99, [1]), [99])
        self.assertEqual(mirror_scanStarts(0, [5, 5, 5]), [0, 5, 10])
        self.assertEqual(mirror_indexList(["r0", "r1", "r2"], 0), "r0")
        self.assertEqual(mirror_indexList(["r0", "r1", "r2"], 2), "r2")
        self.assertEqual(mirror_totalLast([7]), 7)
        self.assertEqual(mirror_totalLast([3, 5, 3000]), 3000)


class NegativeTests(unittest.TestCase):
    def test_mirror_refuses_empty(self) -> None:
        self.assertIsNone(mirror_totalLast([]))
        self.assertIsNone(mirror_indexList([], 0))

    def test_mirror_refuses_out_of_range(self) -> None:
        self.assertIsNone(mirror_indexList(["r0", "r1"], -1))
        self.assertIsNone(mirror_indexList(["r0", "r1"], 2))
        self.assertIsNone(mirror_indexList(["r0", "r1"], 99))

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = totalLast xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "offsets = scanStarts base counts",
            "site = indexList args idx",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits('-- y = head xs'), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = indexList xs k"), [])


class RuntimeProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w217-clr-cil-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W217ClrCilProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.probe_bin = tmp / "bin" / "w217-clr-cil-probe"
        cls.build_proc = run(
            [str(ghc), "--make", "-O0", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
            env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=300)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: exact new total shapes -----------------------
    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w217 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every new total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w217 clr-cil probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W217 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W217 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W217 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: preserved emission behavior ----------------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W217 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W217 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


PROBE_J = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import qualified Jstg.Ast as Ast
import CilAst
  ( CilAssembly (..)
  , CilEntryPoint (..)
  , CilMethod (..)
  , CilTypeDef (..)
  )
import JstgToCil
  ( indexList
  , lowerBootAssembly
  , lowerDoc
  , lowerDocLenient
  , lowerDocWithEntry
  , lowerDocWithName
  , totalLast
  )

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W217J " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 200 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

mkIdent :: String -> Ast.AstIdent
mkIdent name =
  Ast.AstIdent Ast.BindingEntity (Just "W217") (Just "Probe") "" name
    Nothing Nothing

mkBinder :: String -> Ast.AstBinder
mkBinder name = Ast.AstBinder (mkIdent name) [] Nothing

litBind :: String -> String -> Ast.AstBind
litBind name val = Ast.AstBind (mkBinder name)
  (Ast.AstClosure "reentrant" "current" [] []
    (Ast.AstLit (Ast.NumberLiteral "int" val)) Nothing Nothing)

miniDoc :: Ast.AstDoc
miniDoc = Ast.AstDoc "2.2-draft" "W217" "Probe" []
  [Ast.AstBindGroup False [litBind "answer" "42"]] [] [] []

entryDoc :: Ast.AstDoc
entryDoc = Ast.AstDoc "2.2-draft" "W217" "Entry" []
  [Ast.AstBindGroup False [litBind "main" "7"]] [] [] []

emptyDoc :: Ast.AstDoc
emptyDoc = Ast.AstDoc "2.2-draft" "W217" "Empty" [] [] [] [] []

pairTyconIdent, pairConIdent :: Ast.AstIdent
pairTyconIdent = Ast.AstIdent Ast.TyconEntity (Just "W217") (Just "Probe") ""
  "PairTy" Nothing Nothing
pairConIdent = Ast.AstIdent Ast.ConstructorEntity (Just "W217")
  (Just "Probe") "" "Pair" Nothing Nothing

pairTycon :: Ast.AstTycon
pairTycon = Ast.AstTycon pairTyconIdent []

pairCon :: Ast.AstConstructor
pairCon = Ast.AstConstructor pairConIdent pairTyconIdent 1 2
  (Ast.FieldReps [Ast.AstRep "lifted", Ast.AstRep "lifted"])

argIdent, b1Ident, b2Ident :: Ast.AstIdent
argIdent = mkIdent "p"
b1Ident = mkIdent "a"
b2Ident = mkIdent "b"

caseBind :: Ast.AstBind
caseBind = Ast.AstBind (mkBinder "casePair")
  (Ast.AstClosure "reentrant" "current" [] [argBinder]
    (Ast.AstCase (Ast.AstApp argIdent []) (mkBinder "scrut")
      (Ast.AlgAlt pairTyconIdent)
      [Ast.AstAlt (Ast.DataAlt pairConIdent)
        [Ast.AstBinder b1Ident [] Nothing, Ast.AstBinder b2Ident [] Nothing]
        (Ast.AstApp b1Ident [])])
    Nothing Nothing)
  where
    argBinder = Ast.AstBinder argIdent [Ast.AstRep "lifted"] Nothing

caseDoc :: Ast.AstDoc
caseDoc = Ast.AstDoc "2.2-draft" "W217" "CaseProbe" []
  [Ast.AstBindGroup False [caseBind]] [pairCon] [pairTycon] []

methodNames :: CilAssembly -> [String]
methodNames asm = [metName m | td <- caTypes asm, m <- tdMethods td]

-- | Emitted CIL body length of a named method (0 when absent).
bodyLen :: String -> CilAssembly -> Int
bodyLen name asm = case [length (metBody m) | td <- caTypes asm
  , m <- tdMethods td, metName m == name] of
  (n : _) -> n
  [] -> 0

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  expectEq ref "j-indexlist" (Just "r1", Nothing, Nothing)
    (indexList ["r0", "r1"] 1, indexList ["r0", "r1"] 2
    , indexList ([] :: [String]) 0)
  expectEq ref "j-totallast" (Just (3 :: Int), Nothing)
    (totalLast [1 :: Int, 2, 3], totalLast ([] :: [Int]))
  case lowerDoc miniDoc of
    Right asm -> expectEq ref "j-lowerdoc" ("W217", True)
      (caName asm, "answer" `elem` methodNames asm)
    Left err -> report ref "j-lowerdoc" False err
  case lowerDocWithName "W217Named" miniDoc of
    Right asm -> expectEq ref "j-withname" "W217Named" (caName asm)
    Left err -> report ref "j-withname" False err
  case lowerDocWithEntry "main" "W217Entry" entryDoc of
    Right asm -> expectEq ref "j-withentry"
      (Just (CilEntryPoint "W217" "Entry$Code" "Main"), True)
      (caEntryPoint asm, "Main" `elem` methodNames asm)
    Left err -> report ref "j-withentry" False err
  expectEq ref "j-withentry-missing"
    (Left "canonical entry not found: nope" :: Either String ())
    (fmap (const ()) (lowerDocWithEntry "nope" "W217Entry" entryDoc))
  case lowerDocLenient miniDoc of
    Right (asm, refusals) -> expectEq ref "j-lenient"
      ([] :: [(String, String)], True)
      (refusals, "answer" `elem` methodNames asm)
    Left err -> report ref "j-lenient" False err
  case lowerDocLenient caseDoc of
    Right (asm, refusals) -> expectEq ref "j-lenient-case"
      ([] :: [(String, String)], True)
      (refusals, "casePair" `elem` methodNames asm)
    Left err -> report ref "j-lenient-case" False err
  case lowerDoc caseDoc of
    -- Strict success proves the ConFields arm lowered for real through
    -- 'mapM laneSite' + 'indexList' (no stubs exist on this path): the
    -- emitted case method carries a substantial CIL body.
    Right asm -> expectEq ref "j-lowerdoc-case" True
      ("casePair" `elem` methodNames asm && bodyLen "casePair" asm > 10)
    Left err -> report ref "j-lowerdoc-case" False err
  case lowerBootAssembly "W217Boot" [miniDoc] of
    Right (asm, refusals) -> expectEq ref "j-boot"
      ("W217Boot", [] :: [(String, String)], True)
      (caName asm, refusals, "answer" `elem` methodNames asm)
    Left err -> report ref "j-boot" False err
  expectEq ref "j-empty"
    (Left "empty bindings: no top-level bindings" :: Either String ())
    (fmap (const ()) (lowerDoc emptyDoc))
  fails <- readIORef ref
  putStrLn ("W217J SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w217j-probe: FAILURES" >> exitFailure
    else return ()
"""


# Every engine-probe case the Haskell driver must report PASS for.
EXPECTED_J = [
    # -- regression: total shapes through the real engine ------------
    "j-indexlist",
    "j-totallast",
    "j-lowerdoc",
    "j-withname",
    "j-withentry",
    "j-lowerdoc-case",
    "j-boot",
    # -- positive: preserved lowering behavior ------------------------
    "j-lenient",
    "j-lenient-case",
    # -- negative: fail-closed refusals --------------------------------
    "j-withentry-missing",
    "j-empty",
]


class RuntimeProbeJTest(unittest.TestCase):
    """Lowering-engine probe: real inputs through the public interface."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w217-clr-cil-engine-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W217ClrCilEngineProbe.hs"
        probe.write_text(PROBE_J, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.probe_bin = tmp / "bin" / "w217-clr-cil-engine-probe"
        cls.build_proc = run(
            [str(ghc), "--make", "-O0", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
            env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=300)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: total shapes through the real engine ------------
    def test_engine_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w217 engine probe failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_engine_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every engine shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w217 clr-cil engine probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W217J SUMMARY failures=0", self.probe_output)

    def test_engine_all_cases_present(self) -> None:
        """No engine case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED_J:
            with self.subTest(case=name):
                self.assertIn(
                    f"W217J {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_engine_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in ("j-indexlist", "j-totallast", "j-lowerdoc",
                     "j-withname", "j-withentry", "j-lowerdoc-case",
                     "j-boot"):
            with self.subTest(case=name):
                self.assertIn(f"W217J {name} PASS", self.probe_output)

    def test_engine_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in ("j-lenient", "j-lenient-case"):
            with self.subTest(case=name):
                self.assertIn(f"W217J {name} PASS", self.probe_output)

    def test_engine_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in ("j-withentry-missing", "j-empty"):
            with self.subTest(case=name):
                self.assertIn(f"W217J {name} PASS", self.probe_output)

    def test_engine_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()


