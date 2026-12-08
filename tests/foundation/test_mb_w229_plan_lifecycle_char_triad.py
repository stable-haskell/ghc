#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 229 triad: strict totality + GHC 9.8.4/9.14 compilation audit.

Owned ``native-hs/plan/`` modules (mstg-multibackend, INV-QUAL-004):

* ``ByteArrayLifecycleChain.hs``
* ``ByteArrayLifecycleChainCheck.hs``
* ``ByteArrayLifecycleEmit.hs``
* ``ByteArrayLifecycleLowerCheck.hs``
* ``CharChr.hs``

Audit verdict (INV-QUAL-004): the five owned modules are already total.
No bare ``foldl'`` (and no ``import qualified Data.List (foldl')``), no
lazy ``foldl``, no ``(!!)``, and no real partial Prelude calls
(``head``/``tail``/``init``/``last``/``fromJust``/``read``) appear in
code — the only matches are English words inside ``--`` comments. The
total shapes are pinned instead of rewritten:

* ``ByteArrayLifecycleChain``: ``primSigMap`` (``Map.fromList`` once,
  ``Map.lookup`` per level) replaces the association-list rebuild plus
  linear ``lookup``; the pairwise operand walk carries no intermediate
  ``zip`` list;
* ``ByteArrayLifecycleEmit``: ``admittedFingerprintPrimopSet`` /
  ``lifecycleAdmittedTripleSet`` give one ``Set.member`` probe per
  level/call instead of linear ``elem`` scans; literal operands parse
  through total ``reads`` with an int64 range guard;
* ``ByteArrayLifecycleLowerCheck``: ``withClassified`` threads the
  ``Either`` through ``case`` (no partial projection), ``isLeft`` is a
  total predicate;
* ``CharChr``: ``noDupKeys``/``canonicalLabel``/``canonicalOrdinal``
  are single-pass strict recursions, ``collectIdentCells`` replaces six
  linear ``lookup``/``text`` scans, ``field`` goes through total
  ``maybe ... Right (lookup ...)``.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial
  tokens (comments and string literals stripped first), exact total
  shapes present, strict ``-Wall -Werror`` compilation of all 5
  modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``),
  zero ``.hi``/``.o`` objects and zero linked (Mach-O/ELF) binaries
  under ``native-hs/`` (repo-owned ``+x`` scripts/tools are text and
  out of scope), and a runnable probe pinning chain classification,
  word-fragment contracts,
  heap-call triples, terminal verdicts and the 128/129 level bound;
* positive (+): Python mirrors of ``canonicalLabel`` /
  ``canonicalOrdinal`` agreeing with the Haskell boundary
  (``"0"``, single digits, ten-digit ``"2147483647"``), total-idiom
  spellings present, and probe success cases;
* negative (-): mirrors and probe refusing empty labels, leading
  zeros, over-long digit strings, out-of-range ``"2147483648"``,
  foreign primops/scrutinees, multi-alternative cases, non-chain
  bodies, foreign constructor identities, arity/state-token/literal
  mismatches, plus detector fixtures refusing bare-partial spellings.

A second section drives the chain classifier itself through the public
interface with the real GHC 9.14 engine (runtime behavior of this pure
code is compiler-independent; both compilers are verified by the
strict ``-fno-code`` gate above).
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
PLAN = ROOT / "native-hs" / "plan"

OWNED = [
    "ByteArrayLifecycleChain.hs",
    "ByteArrayLifecycleChainCheck.hs",
    "ByteArrayLifecycleEmit.hs",
    "ByteArrayLifecycleLowerCheck.hs",
    "CharChr.hs",
]

# Batches covering every owned file (the two Check mains cannot share
# one --make invocation: both are `module Main`).
LIB_BATCH = [
    "ByteArrayLifecycleChain.hs",
    "ByteArrayLifecycleEmit.hs",
    "CharChr.hs",
]
CHAINCHECK_BATCH = ["ByteArrayLifecycleChainCheck.hs"]
LOWERCHECK_BATCH = ["ByteArrayLifecycleLowerCheck.hs"]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/plan", "-inative-hs/jstg",
    "-inative-hs/driver", "-inative-hs/codegen",
]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; reads/readHex/Map lookups never match).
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


def _code(name: str) -> str:
    return (PLAN / name).read_text(encoding="utf-8")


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


def _safe_isfile(path: Path) -> bool:
    """Guarded is_file: every .ghcup//nix/store probe fails closed."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """Guarded is_dir: every .ghcup//nix/store probe fails closed."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(base: str, pattern: str) -> list[Path]:
    try:
        return sorted(Path(base).glob(pattern))
    except OSError:
        return []


def _version_of(ghc: str) -> str | None:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=120,
        )
    except OSError:
        return None
    except subprocess.SubprocessError:
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.strip()


def _first_ghc(candidates: list[str], prefix: str) -> str | None:
    for cand in candidates:
        if not cand:
            continue
        if not _safe_isfile(Path(cand)):
            continue
        version = _version_of(cand)
        if version is not None and version.startswith(prefix):
            return cand
    return None


def find_ghc914() -> str | None:
    """Locate a GHC 9.14; None when unavailable here."""
    cands: list[str] = [os.environ.get("PINNED_GHC914", "")]
    home = Path.home()
    cands.append(str(home / ".ghcup" / "ghc" / "9.14.1" / "bin" / "ghc"))
    try:
        cands.extend(
            str(p) for p in _safe_glob("/nix/store", "*ghc-jvm-native-oracle-9.14/bin/ghc")
        )
    except OSError:
        pass
    for tool in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(tool)
        if found:
            cands.append(found)
    return _first_ghc(cands, "9.14")


def find_ghc984() -> str | None:
    """Locate a GHC 9.8.4; None when unavailable here."""
    cands: list[str] = [os.environ.get("PINNED_GHC984", "")]
    home = Path.home()
    cands.append(str(home / ".ghcup" / "ghc" / "9.8.4" / "bin" / "ghc"))
    try:
        cands.extend(str(p) for p in _safe_glob("/nix/store", "*ghc-9.8.4*/bin/ghc"))
    except OSError:
        pass
    for tool in ("ghc-9.8.4", "ghc-9.8"):
        found = shutil.which(tool)
        if found:
            cands.append(found)
    return _first_ghc(cands, "9.8")


def run_ghc_strict(ghc: str, outdir: str, files: list[str]) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-fno-code",
        *(f"native-hs/plan/{n}" for n in files),
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def mirror_canonical_label(s: str) -> bool:
    """Python mirror of CharChr.canonicalLabel (bounded-int32 spelling)."""
    if s == "0":
        return True
    if not s or not ("1" <= s[0] <= "9"):
        return False
    if len(s) > 10 or not all("0" <= c <= "9" for c in s):
        return False
    return len(s) < 10 or s <= "2147483647"


def mirror_canonical_ordinal(s: str) -> bool:
    """Python mirror of CharChr.canonicalOrdinal (same boundary)."""
    return mirror_canonical_label(s)


# Mach-O/ELF magic: a linked build product. Repo-owned +x scripts and
# tools (check-*.sh, ghcd/bin/*, fixtures/*.py) are shell/Python text
# and never match; they are out of scope and must not be touched.
_BINARY_MAGICS = (
    b"\xca\xfe\xba\xbe",
    b"\xfe\xed\xfa\xce",
    b"\xfe\xed\xfa\xcf",
    b"\xce\xfa\xed\xfe",
    b"\xcf\xfa\xed\xfe",
    b"\x7fELF",
)


def _is_binary_product(path: Path) -> bool:
    try:
        with open(path, "rb") as fh:
            head = fh.read(4)
    except OSError:
        return False
    return head in _BINARY_MAGICS


def stray_products() -> list[str]:
    """Zero .hi/.o under native-hs/, and zero linked binary products.

    Repo-owned ``+x`` scripts/tools are text and never match the magic
    check; only compiler-emitted objects and linked binaries stray.
    """
    strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
    strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
    strays += [str(p) for p in (ROOT / "native-hs").rglob("*.dyn_hi")]
    strays += [str(p) for p in (ROOT / "native-hs").rglob("*.dyn_o")]
    try:
        entries = list((ROOT / "native-hs").rglob("*"))
    except OSError:
        entries = []
    for p in entries:
        try:
            if not p.is_file():
                continue
        except OSError:
            continue
        if _is_binary_product(p):
            strays.append(str(p))
    return sorted(set(strays))


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            (_version_of(ghc914) or "").startswith("9.14"),
            f"9.14 gate ran on {_version_of(ghc914)}",
        )
        self.assertTrue(
            (_version_of(ghc984) or "").startswith("9.8"),
            f"9.8 gate ran on {_version_of(ghc984)}",
        )

    def test_all_five_compile_wall_werror_clean_both_ghcs(self) -> None:
        batches = [LIB_BATCH, CHAINCHECK_BATCH, LOWERCHECK_BATCH]
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for batch in batches:
                with self.subTest(ghc=tag, batch=",".join(batch)):
                    with tempfile.TemporaryDirectory(prefix=f"w229-strict-{tag}-") as out:
                        proc = run_ghc_strict(ghc, out, batch)
                        self.assertEqual(
                            proc.returncode, 0,
                            f"strict compile failed on GHC {tag} "
                            f"({','.join(batch)}):\n{proc.stderr[-4000:]}",
                        )

    def test_no_hi_o_executables_under_native_hs(self) -> None:
        self.assertEqual(stray_products(), [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [], f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [], f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [], f"partial Prelude call in {name}")

    def test_zero_hi_o_executables(self) -> None:
        self.assertEqual(stray_products(), [])

    def test_new_total_shapes_present(self) -> None:
        chain = _code("ByteArrayLifecycleChain.hs")
        for needle in (
            "Note [B3 Lifecycle Single-Pass]",
            "primSigMap = Map.fromList [(psName sig, sig) | sig <- primSigTable]",
            "primSigOf name = Map.lookup name primSigMap",
        ):
            self.assertIn(needle, chain, f"missing total shape: {needle}")
        emit = _code("ByteArrayLifecycleEmit.hs")
        for needle in (
            "admittedFingerprintPrimopSet = Set.fromList admittedFingerprintPrimops",
            "Set.member` admittedFingerprintPrimopSet",
            "lifecycleAdmittedTripleSet = Set.fromList lifecycleAdmittedTriples",
            "Set.member` lifecycleAdmittedTripleSet",
            "case reads text of",
        ):
            self.assertIn(needle, emit, f"missing total shape: {needle}")
        lower = _code("ByteArrayLifecycleLowerCheck.hs")
        for needle in (
            "withClassified body f = case classifyLifecycleChain body of",
            "isLeft (Left _) = True",
            "isLeft (Right _) = False",
        ):
            self.assertIn(needle, lower, f"missing total shape: {needle}")
        char = _code("CharChr.hs")
        for needle in (
            "noDupKeys = go Set.empty",
            "collectIdentCells",
            'field name fields = maybe (Left ("missing field: " ++ name)) Right (lookup name fields)',
            'canonicalLabel "0" = True',
            'canonicalOrdinal "0" = True',
        ):
            self.assertIn(needle, char, f"missing total shape: {needle}")


class PositiveTests(unittest.TestCase):
    """Positive (+) leg: valid boundary inputs admit."""

    def test_mirror_label_accepts_valid_spellings(self) -> None:
        for spelling in ("0", "1", "7", "10",
                         "1000000000", "2147483646", "2147483647"):
            with self.subTest(spelling=spelling):
                self.assertTrue(mirror_canonical_label(spelling), spelling)
                self.assertTrue(mirror_canonical_ordinal(spelling), spelling)

    def test_haskell_pins_label_boundary(self) -> None:
        char = _code("CharChr.hs")
        for needle in (
            'digits <= "2147483647"',
            "count + 1 > 10",
            'first < \'1\' || first > \'9\'',
            "asciiDigit c = c >= '0' && c <= '9'",
        ):
            self.assertIn(needle, char, f"lost boundary pin: {needle}")

    def test_total_lookup_idioms_present(self) -> None:
        chain = _code("ByteArrayLifecycleChain.hs")
        self.assertIn("Map.lookup name primSigMap", chain)
        emit = _code("ByteArrayLifecycleEmit.hs")
        self.assertIn("Map.lookup (scopeKey ident) scope", emit)
        self.assertIn("Map.insert (scopeKey (binderIdent caseBinder)) found", emit)
        char = _code("CharChr.hs")
        self.assertIn("Right (lookup name fields)", char)
        self.assertIn("Set.insert key seen", char)


class NegativeTests(unittest.TestCase):
    """Negative (-) leg: malformed inputs fail closed."""

    def test_mirror_label_refuses_malformed(self) -> None:
        for spelling in ("", "00", "01", "-1", "+1", " 1", "1 ",
                         "12a", "3.0", "2147483648", "4294967296",
                         "12345678901", "9999999999", "0x10"):
            with self.subTest(spelling=spelling):
                self.assertFalse(mirror_canonical_label(spelling), spelling)
                self.assertFalse(mirror_canonical_ordinal(spelling), spelling)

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
            "y = Data.List.foldl' (+) 0 xs",
            "h = readHex s",
            "r = reads s",
            "m = Map.lookup k tbl",
            "v = lookup name fields",
            "sig = primSigOf name",
            "ok = name `Set.member` admittedFingerprintPrimopSet",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)
            self.assertEqual(_bare_foldl_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = indexList xs k"), [])


PROBE = r"""module Main (main) where

import ByteArrayLifecycleChain
  ( ChainAlt (..)
  , ChainLevel (..)
  , HeapCall (..)
  , PrimSig (psName)
  , TerminalHold (..)
  , WordFragment (..)
  , admittedChainPrimops
  , chainHeapCalls
  , classifyLifecycleChain
  , classifyLifecycleTerminal
  , levelBlocked
  , lifecycleChainShape
  , lifecycleEmission
  , lifecycleWordFragment
  , primSigOf
  , realWorldTokenIdent
  , soloConIdent
  , unitConIdent
  , voidTokenIdent
  )
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Jstg.Ast
  ( AstAlt (..)
  , AstAltCon (..)
  , AstAltType (..)
  , AstArg (..)
  , AstBind (..)
  , AstBinder (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstLiteral (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (..)
  )
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

local :: String -> Integer -> AstIdent
local name ordinal =
  AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

caseBinder :: [String] -> AstBinder
caseBinder reps = AstBinder (local "s" 0) (map AstRep reps) Nothing

intLit :: String -> AstArg
intLit value = AstLitArg (NumberLiteral "int" value)

word8Lit :: String -> AstArg
word8Lit value = AstLitArg (NumberLiteral "word8" value)

stateVar :: AstArg
stateVar = AstVar voidTokenIdent

realWorldVar :: AstArg
realWorldVar = AstVar realWorldTokenIdent

allocScrut :: AstExpr
allocScrut = AstOp (PrimOp "newAlignedPinnedByteArray#")
  [intLit "5", intLit "64", realWorldVar] [AstRep "unlifted"] Nothing

allocVoidScrut :: AstExpr
allocVoidScrut = AstOp (PrimOp "newAlignedPinnedByteArray#")
  [intLit "5", intLit "64", stateVar] [AstRep "unlifted"] Nothing

writeScrut :: AstExpr
writeScrut = AstOp (PrimOp "writeWord8Array#")
  [AstVar (local "a" 1), intLit "0", word8Lit "1", stateVar] [] Nothing

touchScrut :: AstExpr
touchScrut = AstOp (PrimOp "touch#")
  [AstVar (local "a" 1), stateVar] [] Nothing

readScrut :: AstExpr
readScrut = AstOp (PrimOp "readWord8Array#")
  [AstVar (local "a" 1), intLit "0", stateVar] [AstRep "word8"] Nothing

word2IntScrut :: AstExpr
word2IntScrut = AstOp (PrimOp "word2Int#")
  [AstVar (local "w" 2)] [AstRep "int"] Nothing

soloBinder :: [String] -> AstBinder
soloBinder reps = AstBinder (local "x" 3) (map AstRep reps) Nothing

soloLevel :: AstExpr -> AstExpr -> AstExpr
soloLevel scrut rhs = AstCase scrut (caseBinder ["unlifted"]) (MultiAlt 1)
  [AstAlt (DataAlt soloConIdent) [soloBinder ["unlifted"]] rhs]

unitLevel :: AstExpr -> AstExpr -> AstExpr
unitLevel scrut rhs = AstCase scrut (caseBinder []) (MultiAlt 0)
  [AstAlt (DataAlt unitConIdent) [] rhs]

defaultLevel :: AstExpr -> [String] -> AstExpr -> AstExpr
defaultLevel scrut reps rhs = case reps of
  (rep : _) -> AstCase scrut (caseBinder reps) (PrimAlt (AstRep rep))
    [AstAlt DefaultAlt [] rhs]
  [] -> AstCase scrut (caseBinder ["void"]) (PrimAlt (AstRep "void"))
    [AstAlt DefaultAlt [] rhs]

terminal :: AstExpr
terminal = AstLit (NumberLiteral "int" "1")

mixedChain :: AstExpr
mixedChain = soloLevel allocScrut
  (unitLevel writeScrut (defaultLevel word2IntScrut ["int"] terminal))

twoChain :: AstExpr
twoChain = soloLevel allocScrut (unitLevel writeScrut terminal)

soloRead :: AstExpr
soloRead = AstCase readScrut (caseBinder ["word8"]) (MultiAlt 1)
  [AstAlt (DataAlt soloConIdent) [soloBinder ["word8"]] terminal]

secondAlloc :: AstExpr
secondAlloc = soloLevel allocVoidScrut terminal

touchStep :: AstExpr -> AstExpr
touchStep = unitLevel touchScrut

deepChain :: Int -> AstExpr
deepChain n = foldr ($) terminal (replicate n touchStep)

joinTerminal :: AstExpr
joinTerminal = AstLetNoEscape False [joinBind] terminal
  where
    joinBind = AstBind
      (AstBinder (local "$j" 0) [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "" []
        [AstBinder (local "arg" 0) [AstRep "int"] Nothing]
        terminal Nothing Nothing)

foreignBody :: AstExpr
foreignBody =
  let scrut = AstOp (ForeignStatic "ccall" "unsafe" "myPrim" True)
        [] [AstRep "void"] Nothing
  in AstCase scrut (caseBinder []) (MultiAlt 0)
    [AstAlt (DataAlt unitConIdent) [] terminal]

multiBody :: AstExpr
multiBody =
  let alts = [ AstAlt (DataAlt unitConIdent) [] terminal
             , AstAlt (DataAlt unitConIdent) [] terminal
             ]
  in AstCase touchScrut (caseBinder []) (MultiAlt 0) alts

foreignConBody :: AstExpr
foreignConBody =
  let evil = AstIdent ConstructorEntity (Just "evil-unit") (Just "Evil.Module")
        "d" "MkSolo#" Nothing Nothing
  in AstCase allocScrut (caseBinder ["unlifted"]) (MultiAlt 1)
    [AstAlt (DataAlt evil) [soloBinder ["unlifted"]] terminal]

arityBody :: AstExpr
arityBody =
  let bad = AstOp (PrimOp "touch#")
        [AstVar (local "a" 1), stateVar, stateVar] [] Nothing
  in unitLevel bad terminal

badVoidBody :: AstExpr
badVoidBody =
  let badTouch = AstOp (PrimOp "touch#")
        [AstVar (local "a" 1), realWorldVar] [] Nothing
  in unitLevel badTouch terminal

badLitBody :: AstExpr
badLitBody =
  let badWrite = AstOp (PrimOp "writeWord8Array#")
        [AstVar (local "a" 1), AstLitArg (NumberLiteral "word" "0")
        , word8Lit "1", stateVar] [] Nothing
  in unitLevel badWrite terminal

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W229 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

refusedWith :: IORef Int -> String -> String -> Either String b -> IO ()
refusedWith ref name fragment result = case result of
  Left why
    | fragment `isInfixOf` why -> report ref name True (take 120 why)
    | otherwise -> report ref name False ("wrong diagnostic: " ++ take 120 why)
  Right _ -> report ref name False "want Left, got Right"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact total shapes -----------------------------
  case classifyLifecycleChain mixedChain of
    Right (levels, term) -> do
      expectEq ref "r-mixed-prims"
        ["newAlignedPinnedByteArray#", "writeWord8Array#", "word2Int#"]
        (map clPrim levels)
      expectEq ref "r-mixed-alts"
        [AltSolo, AltUnit, AltDefault] (map clAlt levels)
      expectEq ref "r-mixed-sigs"
        (map clPrim levels) (map (psName . clSig) levels)
      expectEq ref "r-mixed-blocked"
        [True, True, False] (map (levelBlocked . lifecycleEmission) levels)
      expectEq ref "r-mixed-terminal" terminal term
      expectEq ref "r-shape-true" True (lifecycleChainShape mixedChain)
    Left err -> report ref "r-mixed-chain" False err
  case lifecycleWordFragment "word8ToWord#" of
    Just wf -> do
      expectEq ref "r-frag-mask" (Just 255) (wfMask wf)
      expectEq ref "r-frag-reps" ("word8", "word") (wfInputRep wf, wfOutputRep wf)
      expectEq ref "r-frag-prim" "word8ToWord#" (wfPrim wf)
    Nothing -> report ref "r-frag-word8" False "no fragment"
  expectEq ref "r-frag-identity" (Just Nothing)
    (fmap wfMask (lifecycleWordFragment "word2Int#"))
  expectEq ref "r-frag-heap" True
    (lifecycleWordFragment "writeWord8Array#" == Nothing)
  expectEq ref "r-frag-unknown" True
    (lifecycleWordFragment "plusWord#" == Nothing)
  case classifyLifecycleChain twoChain of
    Right (levels, _) -> expectEq ref "r-heapcalls"
      [ (1, HeapCall "ghcjvm.rts.AllocationCharge"
          "newAlignedPinnedByteArrayCharged"
          "(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/ByteArray;")
      , (2, HeapCall "ghcjvm.rts.ByteArrayOps" "writeWord8"
          "(Ljava/lang/Object;JJ)V")
      ]
      (chainHeapCalls levels)
    Left err -> report ref "r-heapcalls" False err
  expectEq ref "r-terminal-join" FingerprintJoinBlocked
    (classifyLifecycleTerminal joinTerminal)
  expectEq ref "r-terminal-lit" UnexpectedTerminal
    (classifyLifecycleTerminal terminal)
  expectEq ref "r-terminal-empty-lne" UnexpectedTerminal
    (classifyLifecycleTerminal (AstLetNoEscape False [] terminal))
  case classifyLifecycleChain (deepChain 128) of
    Right (levels, term) -> do
      expectEq ref "r-bound128-count" 128 (length levels)
      expectEq ref "r-bound128-terminal" terminal term
    Left err -> report ref "r-bound128" False err
  refusedWith ref "r-bound129" "exceeds 128"
    (classifyLifecycleChain (deepChain 129))
  expectEq ref "r-admitted"
    [ "newAlignedPinnedByteArray#"
    , "writeWord8Array#"
    , "copyMutableByteArray#"
    , "unsafeFreezeByteArray#"
    , "readWord8Array#"
    , "copyByteArray#"
    , "resizeMutableByteArray#"
    , "getSizeofMutableByteArray#"
    , "touch#"
    , "indexWord8Array#"
    , "word8ToWord#"
    , "word2Int#"
    ]
    admittedChainPrimops
  expectEq ref "r-primsig-unknown" True (primSigOf "plusWord#" == Nothing)
  case primSigOf "touch#" of
    Just sig -> expectEq ref "r-primsig-known" "touch#" (psName sig)
    Nothing -> report ref "r-primsig-known" False "no row"
  -- -- positive: preserved admission behavior -----------------------
  expectEq ref "p-shape-false" False (lifecycleChainShape terminal)
  case classifyLifecycleChain soloRead of
    Right ([level], term) -> case clBinders level of
      [binder] -> do
        expectEq ref "p-solo-alt" AltSolo (clAlt level)
        expectEq ref "p-solo-binder" ["word8"]
          (map repSpelling (binderReps binder))
        expectEq ref "p-solo-terminal" terminal term
      _ -> report ref "p-solo-binder-layout" False "want one binder"
    Right _ -> report ref "p-solo-level-count" False "want one level"
    Left err -> report ref "p-solo-read" False err
  case classifyLifecycleChain secondAlloc of
    Right ([level], term) -> do
      expectEq ref "p-second-alloc" "newAlignedPinnedByteArray#" (clPrim level)
      expectEq ref "p-second-terminal" terminal term
    Right _ -> report ref "p-second-level-count" False "want one level"
    Left err -> report ref "p-second-alloc" False err
  -- -- negative: fail-closed refusals --------------------------------
  refusedWith ref "n-foreign" "primcall or foreign operation"
    (classifyLifecycleChain foreignBody)
  refusedWith ref "n-multi" "single-alternative"
    (classifyLifecycleChain multiBody)
  refusedWith ref "n-nonchain" "not a primop case chain"
    (classifyLifecycleChain terminal)
  refusedWith ref "n-foreign-con" "unadmitted constructor identity"
    (classifyLifecycleChain foreignConBody)
  refusedWith ref "n-arity" "expects 2 arguments"
    (classifyLifecycleChain arityBody)
  refusedWith ref "n-state-token" "state token is not void#"
    (classifyLifecycleChain badVoidBody)
  refusedWith ref "n-lit-type" "expects an int literal operand"
    (classifyLifecycleChain badLitBody)
  fails <- readIORef ref
  putStrLn ("W229 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w229-probe: FAILURES" >> exitFailure
    else return ()
"""


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact total shapes -----------------------
    "r-mixed-prims",
    "r-mixed-alts",
    "r-mixed-sigs",
    "r-mixed-blocked",
    "r-mixed-terminal",
    "r-shape-true",
    "r-frag-mask",
    "r-frag-reps",
    "r-frag-prim",
    "r-frag-identity",
    "r-frag-heap",
    "r-frag-unknown",
    "r-heapcalls",
    "r-terminal-join",
    "r-terminal-lit",
    "r-terminal-empty-lne",
    "r-bound128-count",
    "r-bound128-terminal",
    "r-bound129",
    "r-admitted",
    "r-primsig-unknown",
    "r-primsig-known",
    # -- positive: preserved admission behavior -----------------
    "p-shape-false",
    "p-solo-alt",
    "p-solo-binder",
    "p-solo-terminal",
    "p-second-alloc",
    "p-second-terminal",
    # -- negative: fail-closed refusals --------------------------
    "n-foreign",
    "n-multi",
    "n-nonchain",
    "n-foreign-con",
    "n-arity",
    "n-state-token",
    "n-lit-type",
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
        try:
            ghc_dir = str(Path(ghc).parent)
            if _safe_isdir(Path(ghc_dir)):
                env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
        except OSError:
            pass
    return env


def _gcc_works(env: dict[str, str]) -> bool:
    try:
        proc = subprocess.run(
            ["gcc", "--version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            timeout=60,
            env=env,
            cwd=str(ROOT),
        )
    except OSError:
        return False
    except subprocess.SubprocessError:
        return False
    return proc.returncode == 0


def _ensure_working_gcc(env: dict[str, str], shimdir: str) -> dict[str, str]:
    """Prepend a working ``gcc`` when the ambient one is a dead shim.

    Inside ``nix develop`` ``/usr/bin/gcc`` resolves but cannot run
    (xcrun shim with no toolchain), so GHC fails with ``tool 'gcc'
    not found`` in its assembler/linker phases. A ``gcc`` symlink to
    the ambient ``cc``/``clang`` (the nix clang wrapper under nix)
    restores assemble+link; when ``gcc`` already runs, PATH is
    untouched.
    """
    if _gcc_works(env):
        return env
    cc = shutil.which("cc") or shutil.which("clang")
    if cc is None:
        return env
    try:
        Path(shimdir).mkdir(parents=True, exist_ok=True)
        link = Path(shimdir) / "gcc"
        if not _safe_isfile(link):
            try:
                link.symlink_to(cc)
            except FileExistsError:
                pass
        env = dict(env)
        env["PATH"] = shimdir + ":" + env.get("PATH", "")
    except OSError:
        pass
    return env


class RuntimeProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w229-plan-lifecycle-char-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W229PlanLifecycleCharProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = _ensure_working_gcc(base_env(), str(tmp / "shim"))
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and _safe_isfile(Path(ghc))
        cls.probe_bin = tmp / "bin" / "w229-plan-lifecycle-char-probe"
        if ghc is None:
            cls.build_proc = None
            cls.probe_proc = None
            cls.probe_output = ""
            return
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
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w229 probe failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w229 probe reported failures:\n" + self.probe_output[-4000:],
        )
        self.assertIn("W229 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W229 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W229 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o/executables under native-hs/."""
        self.assertEqual(stray_products(), [])

    # -- positive: preserved admission behavior ----------------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W229 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals --------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W229 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
