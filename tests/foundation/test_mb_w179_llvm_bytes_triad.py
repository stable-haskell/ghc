# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM byte-array bulk primops (w179).

Subject (owned files ``native-hs/llvm/`` only): ``copyByteArray#``,
``copyMutableByteArray#``, ``setByteArray#`` and ``compareByteArrays#``
lower through the libc ``memmove``/``memset``/``memcmp`` family
(Note [Byte-Array Bulk Operations] in ``MstgToLlvmBitcode.hs``). This
slice pins their *semantics* end to end, which no earlier triad did:
byte (not word) offsets, overlap-safe same-array copy, unsigned byte
comparison (a high-bit byte compares greater), zero-length compare,
and a high-bit fill byte surviving ``memset``.

Triad layout (INV-QUAL-007), on self-authored in-memory JSTG fixtures
(never the canonical kernels, INV-TEST-004):

* regression: each primop keeps its dispatch case and the Note anchor,
  and each scenario still lowers (a lost case would fall to the
  ``unsupported primop:`` catch-all); no pre-fix refusal exists because
  the lowering predates this slice, so there is no failing-first leg;
* positive (+): the scenarios lower deterministically, pass
  ``llvm-bcanalyzer`` / ``opt -passes=verify`` / the ``llvm-as``
  roundtrip, carry the expected ``memmove``/``memset``/``memcmp``
  calls, and run differentially against pinned native GHC oracles; one
  real ``.hs`` leg through the pinned frontend lowers and verifies;
* negative (-): wrong arity and a missing result rep fail closed
  deterministically.

No ``benchmarks/suite`` source is read, no kernel is hand-emitted, and
no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).
"""

from __future__ import annotations

import re
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import test_mb_w168_llvm_suite35_triad as base  # noqa: E402
from test_mb_w168_llvm_suite35_triad import (  # noqa: E402
    BC_MAGIC, BUILD_TIMEOUT, LOWERER, ROOT, RUN_TIMEOUT,
    assert_pinned_ghc, disassemble, find_ghc, frontend_bin,
    frontend_jstg, link_and_run_exit, llvm_tool, run_capture,
)

# scenario -> (expected exit code, libc calls its body must carry)
SCENARIOS = {
    "copy": (97, ("memmove", "memset")),
    "copymut_overlap": (49, ("memmove", "memset")),
    "set": (210, ("memset",)),
    "compare": (15, ("memcmp", "memset")),
}
DISPATCH = (
    '"copyByteArray#" -> copyByteArray',
    '"copyMutableByteArray#" -> copyMutableByteArray',
    '"compareByteArrays#" -> compareByteArrays',
    '"setByteArray#" -> setByteArray',
)


def _drop_blocks(src: str, needles: tuple[str, ...]) -> str:
    chunks = src.split("\n\n")
    return "\n\n".join(c for c in chunks
                       if not any(n in c for n in needles))


_HEADER = _drop_blocks(
    base.PROBE_SRC.split("newArr :: Integer -> AstExpr")[0],
    ("wordRep, word8Rep", "mkSoloIdent, unitZZIdent :: AstIdent",
     "litWord ::", "caseUnboxed ::", "caseState0 ::",
     "caseAddr ::", "voidIdent ::", "voidArg ::"))

PROBE_SRC = _HEADER + r"""
intRep, wordRep, word8Rep, unliftedRep :: AstRep
intRep = AstRep "int"
wordRep = AstRep "word"
word8Rep = AstRep "word8"
unliftedRep = AstRep "unlifted"

voidIdent :: AstIdent
voidIdent =
  AstIdent BindingEntity (Just "ghc-internal")
    (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

voidArg :: AstArg
voidArg = AstVar voidIdent

mkSoloIdent, unitZZIdent :: AstIdent
mkSoloIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
unitZZIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

litWord8 :: Integer -> AstArg
litWord8 n = AstLitArg (NumberLiteral "word8" (show n))

caseUnboxed :: AstRep -> AstExpr -> Integer
            -> (AstArg -> AstExpr) -> AstExpr
caseUnboxed rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (MultiAlt 1) [AstAlt (DataAlt mkSoloIdent)
      [AstBinder d' [rep] Nothing] (k (AstVar d'))]
  where
    d = localIdent ord "ds"
    d' = localIdent (ord + 100) "val"

caseState0 :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseState0 scrut ord k =
  AstCase scrut (AstBinder d [] Nothing)
    (MultiAlt 0) [AstAlt (DataAlt unitZZIdent) [] (k voidArg)]
  where
    d = localIdent ord "s"

casePure :: AstRep -> AstExpr -> Integer
         -> (AstArg -> AstExpr) -> AstExpr
casePure rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (PrimAlt rep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "p"

op :: String -> [AstArg] -> [AstRep] -> AstExpr
op name as reps = AstOp (PrimOp name) as reps Nothing

-- Each step owns the ordinal block [1000 s, 1000 s + 999].
newM :: Integer -> Integer -> (AstArg -> AstExpr) -> AstExpr
newM n s = caseUnboxed unliftedRep
  (op "newByteArray#" [litInt n, voidArg] [unliftedRep]) (1000 * s)

setM :: AstArg -> Integer -> Integer -> Integer -> Integer
     -> AstExpr -> AstExpr
setM m o l c s k = caseState0
  (op "setByteArray#" [m, litInt o, litInt l, litInt c, voidArg] [])
  (1000 * s) (const k)

wrM :: AstArg -> Integer -> Integer -> Integer -> AstExpr -> AstExpr
wrM m i v s k = caseState0
  (op "writeWord8Array#" [m, litInt i, litWord8 v, voidArg] [])
  (1000 * s) (const k)

frz :: AstArg -> Integer -> (AstArg -> AstExpr) -> AstExpr
frz m s = caseUnboxed unliftedRep
  (op "unsafeFreezeByteArray#" [m, voidArg] [unliftedRep]) (1000 * s)

rdI :: AstArg -> Integer -> Integer -> (AstArg -> AstExpr) -> AstExpr
rdI m i s k =
  caseUnboxed word8Rep
    (op "readWord8Array#" [m, litInt i, voidArg] [word8Rep]) o $ \w ->
  casePure wordRep (op "word8ToWord#" [w] [wordRep]) (o + 200) $ \w' ->
  casePure intRep (op "word2Int#" [w'] [intRep]) (o + 300) k
  where o = 1000 * s

-- sum of weight * value, ordinals from 1000 s upwards.
sumW :: Integer -> [(Integer, AstArg)] -> AstExpr
sumW s = go (1000 * s) (litInt 0)
  where
    go _ acc [] = op "+#" [acc, litInt 0] [intRep]
    go o acc ((w, a) : r) =
      casePure intRep (op "*#" [a, litInt w] [intRep]) o $ \p ->
      casePure intRep (op "+#" [acc, p] [intRep]) (o + 1) $ \t ->
      go (o + 2) t r

copyBody :: AstExpr
copyBody =
  newM 16 1 $ \src -> setM src 0 16 7 2 $ wrM src 3 9 3 $
  newM 16 4 $ \dst -> setM dst 0 16 0 5 $
  frz src 6 $ \fsrc ->
  caseState0 (op "copyByteArray#"
    [fsrc, litInt 2, dst, litInt 4, litInt 8, voidArg] []) 7000 $ \_ ->
  rdI dst 5 8 $ \a -> rdI dst 4 9 $ \b ->
  rdI dst 3 10 $ \c -> rdI dst 12 11 $ \d ->
  sumW 12 [(10, a), (1, b), (1, c), (1, d)]

-- Forward-overlapping same-array copy: a naive ascending loop would
-- smear bytes 0,1 across the range; memmove must not.
copymutBody :: AstExpr
copymutBody =
  newM 16 1 $ \a -> setM a 0 16 0 2 $
  wrM a 0 1 3 $ wrM a 1 2 4 $ wrM a 2 3 5 $ wrM a 3 4 6 $
  caseState0 (op "copyMutableByteArray#"
    [a, litInt 0, a, litInt 2, litInt 4, voidArg] []) 7000 $ \_ ->
  rdI a 2 8 $ \p -> rdI a 3 9 $ \q ->
  rdI a 4 10 $ \r -> rdI a 5 11 $ \t ->
  sumW 12 [(1, p), (2, q), (4, r), (8, t)]

-- A high-bit fill byte must stay unsigned (200, not -56).
setBody :: AstExpr
setBody =
  newM 16 1 $ \a -> setM a 0 16 0 2 $
  setM a 4 1 200 3 $ setM a 8 2 5 4 $
  rdI a 4 5 $ \p -> rdI a 8 6 $ \q -> rdI a 9 7 $ \r ->
  rdI a 3 8 $ \t -> rdI a 10 9 $ \u ->
  sumW 10 [(1, p), (1, q), (1, r), (1, t), (1, u)]

-- Unsigned comparison: byte 200 > byte 1, so cmp(a,b) > 0 and
-- cmp(b,a) < 0 over the range covering index 5; a zero-length range
-- is equal; the clean prefix is equal.
compareBody :: AstExpr
compareBody =
  newM 8 1 $ \a -> setM a 0 8 1 2 $
  newM 8 3 $ \b -> setM b 0 8 1 4 $
  setM a 5 1 200 5 $
  frz a 6 $ \fa -> frz b 7 $ \fb ->
  cmpIs "==#" fa fb 5 8 $ \c1 ->
  cmpIs ">#" fa fb 6 9 $ \c2 ->
  cmpIs "<#" fb fa 6 10 $ \c3 ->
  cmpIs "==#" fa fb 0 11 $ \c4 ->
  sumW 12 [(1, c1), (2, c2), (4, c3), (8, c4)]

cmpIs :: String -> AstArg -> AstArg -> Integer -> Integer
      -> (AstArg -> AstExpr) -> AstExpr
cmpIs rel x y n s k =
  casePure intRep (op "compareByteArrays#"
    [x, litInt 0, y, litInt 0, litInt n] [intRep]) o $ \c ->
  casePure intRep (op rel [c, litInt 0] [intRep]) (o + 1) k
  where o = 1000 * s

badCopyArity, badCopymutArity, badCompareArity, badSetArity,
  badCompareNoRet :: AstExpr
badCopyArity = op "copyByteArray#"
  [litInt 0, litInt 0, litInt 0, litInt 0, voidArg] []
badCopymutArity = op "copyMutableByteArray#"
  [litInt 0, litInt 0, litInt 0, litInt 0, voidArg] []
badCompareArity = op "compareByteArrays#"
  [litInt 0, litInt 0, litInt 0, litInt 0] [intRep]
badSetArity = op "setByteArray#"
  [litInt 0, litInt 0, litInt 0, voidArg] []
badCompareNoRet = op "compareByteArrays#"
  [litInt 0, litInt 0, litInt 0, litInt 0, litInt 0] []

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "copy" -> Just (mkMainDoc [intRep] copyBody)
  "copymut_overlap" -> Just (mkMainDoc [intRep] copymutBody)
  "set" -> Just (mkMainDoc [intRep] setBody)
  "compare" -> Just (mkMainDoc [intRep] compareBody)
  "bad_copy_arity" -> Just (mkMainDoc [intRep] badCopyArity)
  "bad_copymut_arity" -> Just (mkMainDoc [intRep] badCopymutArity)
  "bad_compare_arity" -> Just (mkMainDoc [intRep] badCompareArity)
  "bad_set_arity" -> Just (mkMainDoc [intRep] badSetArity)
  "bad_compare_noret" -> Just (mkMainDoc [intRep] badCompareNoRet)
  _ -> Nothing
""" + "\nlowerAndWrite" + base.PROBE_SRC.split("\nlowerAndWrite", 1)[1]

# Same operations through the real GHC.Exts primops.
ORACLE_PRELUDE = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO (IO (..))
import System.Exit (ExitCode (..), exitWith)

data M = M (MutableByteArray# RealWorld)

new :: Int -> IO M
new (I# n) = IO (\s -> case newByteArray# n s of
  (# s1, m #) -> (# s1, M m #))

setB :: M -> Int -> Int -> Int -> IO ()
setB (M m) (I# o) (I# l) (I# c) =
  IO (\s -> (# setByteArray# m o l c s, () #))

wr :: M -> Int -> Int -> IO ()
wr (M m) (I# i) (I# v) =
  IO (\s -> (# writeWord8Array# m i (wordToWord8# (int2Word# v)) s, () #))

rd :: M -> Int -> IO Int
rd (M m) (I# i) = IO (\s -> case readWord8Array# m i s of
  (# s1, w #) -> (# s1, I# (word2Int# (word8ToWord# w)) #))

copyB :: M -> Int -> M -> Int -> Int -> IO ()
copyB (M a) (I# ao) (M b) (I# bo) (I# n) = IO (\s ->
  case unsafeFreezeByteArray# a s of
    (# s1, fa #) -> (# copyByteArray# fa ao b bo n s1, () #))

copyM :: M -> Int -> M -> Int -> Int -> IO ()
copyM (M a) (I# ao) (M b) (I# bo) (I# n) = IO (\s ->
  (# copyMutableByteArray# a ao b bo n s, () #))

cmpB :: M -> M -> Int -> IO Int
cmpB (M a) (M b) (I# n) = IO (\s ->
  case unsafeFreezeByteArray# a s of
    (# s1, fa #) -> case unsafeFreezeByteArray# b s1 of
      (# s2, fb #) -> (# s2, I# (compareByteArrays# fa 0# fb 0# n) #))

main :: IO ()
main = do
"""

ORACLES = {
    "copy": r"""
  src <- new 16
  setB src 0 16 7
  wr src 3 9
  dst <- new 16
  setB dst 0 16 0
  copyB src 2 dst 4 8
  a <- rd dst 5
  b <- rd dst 4
  c <- rd dst 3
  d <- rd dst 12
  exitWith (ExitFailure (10 * a + b + c + d))
""",
    "copymut_overlap": r"""
  a <- new 16
  setB a 0 16 0
  wr a 0 1
  wr a 1 2
  wr a 2 3
  wr a 3 4
  copyM a 0 a 2 4
  p <- rd a 2
  q <- rd a 3
  r <- rd a 4
  t <- rd a 5
  exitWith (ExitFailure (p + 2 * q + 4 * r + 8 * t))
""",
    "set": r"""
  a <- new 16
  setB a 0 16 0
  setB a 4 1 200
  setB a 8 2 5
  p <- rd a 4
  q <- rd a 8
  r <- rd a 9
  t <- rd a 3
  u <- rd a 10
  exitWith (ExitFailure (p + q + r + t + u))
""",
    "compare": r"""
  a <- new 8
  setB a 0 8 1
  b <- new 8
  setB b 0 8 1
  setB a 5 1 200
  c1 <- cmpB a b 5
  c2 <- cmpB a b 6
  c3 <- cmpB b a 6
  c4 <- cmpB a b 0
  let f p = if p then 1 else 0 :: Int
  exitWith (ExitFailure (f (c1 == 0) + 2 * f (c2 > 0) + 4 * f (c3 < 0)
                         + 8 * f (c4 == 0)))
""",
}

REAL_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibBytes (runBytes) where
import GHC.Exts
import GHC.IO (IO (..))

{-# NOINLINE runBytes #-}
runBytes :: Int -> IO Int
runBytes (I# n) = IO (\s0 ->
  case newByteArray# n s0 of
    (# s1, a #) -> case newByteArray# n s1 of
      (# s2, b #) ->
        let s3 = setByteArray# a 0# n 7# s2
            s4 = copyMutableByteArray# a 0# b 0# n s3
        in case unsafeFreezeByteArray# a s4 of
          (# s5, fa #) -> case unsafeFreezeByteArray# b s5 of
            (# s6, fb #) ->
              let s7 = copyByteArray# fa 0# b 1# 1# s6
              in (# s7, I# (compareByteArrays# fa 0# fb 0# n) #))
"""

_PROBE: tuple[str, str] | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    global _PROBE
    if _PROBE is None:
        ghc = find_ghc()
        assert_pinned_ghc(test, ghc)
        work = tempfile.mkdtemp(prefix="mb-w179-bytes-")
        src = Path(work) / "Probe.hs"
        src.write_text(PROBE_SRC, encoding="utf-8")
        outdir = Path(work) / "build"
        outdir.mkdir()
        binary = Path(work) / "probe"
        proc = run_capture(
            [ghc, "-Wall", "-Werror", "-Wcompat",
             "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
             "-Widentities", "-Wredundant-constraints", "-j2",
             "-inative-hs/llvm", "-inative-hs/jstg", "--make", str(src),
             "-outputdir", str(outdir), "-o", str(binary)],
            BUILD_TIMEOUT, cwd=ROOT)
        test.assertEqual(
            proc.returncode, 0, "probe must build -Wall -Werror clean:\n%s"
            % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
        _PROBE = (str(binary), work)
    return _PROBE


def run_probe(test: unittest.TestCase, scenario: str):
    binary, work = ensure_probe(test)
    out = Path(work) / scenario
    out.mkdir(exist_ok=True)
    return run_capture([binary, scenario, str(out)], RUN_TIMEOUT), out


def run_lowerfile(test: unittest.TestCase, doc: Path, tag: str):
    binary, work = ensure_probe(test)
    out = Path(work) / tag
    out.mkdir(exist_ok=True)
    return run_capture([binary, "lowerfile", str(doc), str(out)],
                       RUN_TIMEOUT), out


def native_exit(test: unittest.TestCase, scenario: str, work: Path) -> int:
    ghc = find_ghc()
    src = work / ("Oracle_%s.hs" % scenario)
    src.write_text(ORACLE_PRELUDE + ORACLES[scenario], encoding="utf-8")
    obj = work / ("oracle_%s_obj" % scenario)
    obj.mkdir(exist_ok=True)
    exe = work / ("oracle_%s" % scenario)
    proc = run_capture([ghc, "-O2", "-Wall", "-Werror", "--make", str(src),
                        "-outputdir", str(obj), "-o", str(exe)],
                       BUILD_TIMEOUT)
    test.assertEqual(proc.returncode, 0, "oracle must build:\n%s"
                     % (proc.stderr or b"").decode()[-2000:])
    return run_capture([str(exe)], RUN_TIMEOUT).returncode


class BytesRegressionTest(unittest.TestCase):
    """The lowering stays wired: no scenario falls to the catch-all."""

    def test_dispatch_cases_and_note_present(self) -> None:
        text = LOWERER.read_text(encoding="utf-8")
        for case in DISPATCH:
            self.assertIn(case, text)
        self.assertIn("Note [Byte-Array Bulk Operations]", text)

    def test_probes_lower(self) -> None:
        for scenario in SCENARIOS:
            proc, out = run_probe(self, scenario)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             "%s:\n%s" % (scenario, err[-2000:]))
            self.assertNotIn("unsupported primop", err)
            self.assertTrue((out / "main.bc").is_file())


class BytesPositiveTest(unittest.TestCase):
    """Valid byte-array programs lower, verify, and run natively."""

    def test_deterministic_and_verified(self) -> None:
        bca, opt = llvm_tool("llvm-bcanalyzer"), llvm_tool("opt")
        for scenario in SCENARIOS:
            _, out = run_probe(self, scenario)
            first = (out / "main.bc").read_bytes()
            self.assertTrue(first.startswith(BC_MAGIC), scenario)
            _, out2 = run_probe(self, scenario)
            self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                             "%s emission not deterministic" % scenario)
            if bca is None or opt is None:
                continue
            self.assertEqual(run_capture(
                [bca, str(out / "main.bc")], RUN_TIMEOUT).returncode, 0,
                "%s rejected by llvm-bcanalyzer" % scenario)
            ver = run_capture([opt, "-passes=verify", "-disable-output",
                               str(out / "main.bc")], RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0, "%s: %s" % (
                scenario, (ver.stderr or b"").decode()[-2000:]))

    def test_llvm_as_roundtrip(self) -> None:
        llvmas = llvm_tool("llvm-as")
        if llvmas is None:
            raise unittest.SkipTest("llvm-as missing")
        for scenario in SCENARIOS:
            _, out = run_probe(self, scenario)
            ll = out / "roundtrip.ll"
            ll.write_text(disassemble(self, out / "main.bc"),
                          encoding="utf-8")
            proc = run_capture([llvmas, str(ll), "-o", str(out / "rt.bc")],
                               RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0, "%s: %s" % (
                scenario, (proc.stderr or b"").decode()[-2000:]))

    def test_disassembly_carries_libc_calls(self) -> None:
        for scenario, (_, calls) in SCENARIOS.items():
            _, out = run_probe(self, scenario)
            text = base.main_body(disassemble(self, out / "main.bc"))
            self.assertIsNotNone(text)
            assert text is not None
            for fn in calls:
                self.assertTrue(
                    re.search(r"call [^\n]*@%s\(" % fn, text),
                    "%s must call %s" % (scenario, fn))

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            raise unittest.SkipTest("llc/clang missing")
        for scenario, (want, _) in SCENARIOS.items():
            _, out = run_probe(self, scenario)
            got, _ = link_and_run_exit(self, out / "main.bc", out, scenario)
            oracle = native_exit(self, scenario, out)
            self.assertEqual(oracle, want, "oracle %s" % scenario)
            self.assertEqual(got, oracle, "%s exit %d != native %d"
                             % (scenario, got, oracle))

    def test_real_source_lowers_and_verifies(self) -> None:
        if frontend_bin() is None:
            raise unittest.SkipTest("ghc-jvm-frontend missing")
        _, work = ensure_probe(self)
        doc = frontend_jstg(self, REAL_SRC, Path(work), "realbytes")
        text = doc.read_text(encoding="utf-8")
        for prim in ("setByteArray#", "copyMutableByteArray#",
                     "copyByteArray#", "compareByteArrays#"):
            self.assertIn(prim, text)
        proc, out = run_lowerfile(self, doc, "realbytes")
        self.assertEqual(proc.returncode, 0,
                         (proc.stderr or b"").decode()[-2000:])
        bc = out / "main.bc"
        first = bc.read_bytes()
        _, out2 = run_lowerfile(self, doc, "realbytes")
        self.assertEqual(first, (out2 / "main.bc").read_bytes())
        opt = llvm_tool("opt")
        if opt is not None:
            self.assertEqual(run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT).returncode, 0)


class BytesNegativeTest(unittest.TestCase):
    """Malformed programs fail closed, deterministically."""

    def check(self, scenario: str, needle: str) -> None:
        errs = []
        for _ in range(2):
            proc, _ = run_probe(self, scenario)
            self.assertEqual(proc.returncode, 1, scenario)
            errs.append((proc.stderr or b"").decode("utf-8", "replace"))
        self.assertIn(needle, errs[0])
        self.assertEqual(errs[0], errs[1])

    def test_copy_arity_refuses(self) -> None:
        self.check("bad_copy_arity", "copyByteArray# needs 6 args")

    def test_copymut_arity_refuses(self) -> None:
        self.check("bad_copymut_arity",
                   "copyMutableByteArray# needs 6 args")

    def test_compare_arity_refuses(self) -> None:
        self.check("bad_compare_arity", "compareByteArrays# needs 5 args")

    def test_set_arity_refuses(self) -> None:
        self.check("bad_set_arity", "setByteArray# needs 5 args")

    def test_compare_without_result_refuses(self) -> None:
        self.check("bad_compare_noret",
                   "primop compareByteArrays# needs one result rep")

    def test_unknown_scenario_refuses(self) -> None:
        proc, _ = run_probe(self, "no_such_scenario")
        self.assertEqual(proc.returncode, 2)


if __name__ == "__main__":
    unittest.main()
