# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM fixed-width array CAS (w173).

Defect (fixed in this slice, owned files ``native-hs/llvm/`` only):
``casInt8Array#``, ``casInt16Array#``, ``casInt32Array#`` and
``casInt64Array#`` (real GHC 9.14 primops, ``Int{8,16,32,64}#``
compare-and-swap over a ``MutableByteArray#``) refused at the
``lowerPrimop`` catch-all with ``unsupported primop:``, so no
``.hs -> MSTG -> LLVM`` document using the fixed-width CAS lanes could
lower. Only the full-word ``casIntArray#`` was lowered.

Fix: each lane is one strong, sequentially consistent, system-scope
``cmpxchg`` at the lane type over the exact element slot the plain
``read*/write*Array#`` lane uses (byte, narrow, or word slot), with
natural alignment, returning the predecessor element. Anchored by
Note [Sub-Word Array CAS].

Triad layout (INV-QUAL-007), on self-authored in-memory JSTG fixtures
(never the canonical kernels, INV-TEST-004):

* regression: the eight probes refuse on the parent lowerer with
  ``unsupported primop:`` and lower post-fix;
* positive (+): eight valid programs (hit and miss at each width,
  neighbouring elements checked untouched) lower deterministically,
  pass ``llvm-bcanalyzer`` / ``opt -passes=verify`` / the ``llvm-as``
  roundtrip, carry the exact ``cmpxchg iN`` instruction, and run
  differentially against pinned native GHC oracles; one real ``.hs``
  leg through the pinned frontend lowers and verifies;
* negative (-): arity, result-count, and an absent width spelling fail
  closed deterministically.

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
    BC_MAGIC, BUILD_TIMEOUT, LLVM, JSTG, LOWERER, ROOT, RUN_TIMEOUT,
    assert_pinned_ghc, disassemble, find_ghc, frontend_bin,
    frontend_jstg, git_available, link_and_run_exit, llvm_tool,
    run_capture,
)

MARKER = '"casInt8Array#" -> casNarrowArray 8'
WIDTHS = (8, 16, 32, 64)

PROBE_SRC = base.PROBE_SRC.split("newArr :: Integer -> AstExpr")[0] + r"""
newArr :: Integer -> AstExpr
newArr n = AstOp (PrimOp "newByteArray#")
  [litInt n, voidArg] [unliftedRep] Nothing

intRep :: AstRep
intRep = AstRep "int"

-- Pure single-result primop bound with a default-only PrimAlt.
casePure :: AstRep -> AstExpr -> Integer
         -> (AstArg -> AstExpr) -> AstExpr
casePure rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (PrimAlt rep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "p"

widthRep :: Int -> AstRep
widthRep w = AstRep ("int" ++ show w)

-- Seed neighbours 1 and 2 around element 1, CAS element 1, then
-- answer old + e0 + cur + e2 (all widened to Int#).
casBody :: Int -> Integer -> Integer -> Integer -> AstExpr
casBody w seed expect new =
  caseUnboxed unliftedRep (newArr 32) 60 $ \mba ->
  caseState0 (wr mba 0 1) 61 $ \_ ->
  caseState0 (wr mba 1 seed) 62 $ \_ ->
  caseState0 (wr mba 2 2) 63 $ \_ ->
  caseUnboxed rep (AstOp (PrimOp ("casInt" ++ ws ++ "Array#"))
    [mba, litInt 1, litInt' expect, litInt' new, voidArg] [rep] Nothing) 64 $ \old ->
  casePure intRep (widen old) 65 $ \oldI ->
  caseUnboxed rep (rd mba 0) 66 $ \r0 ->
  casePure intRep (widen r0) 67 $ \i0 ->
  caseUnboxed rep (rd mba 1) 68 $ \r1 ->
  casePure intRep (widen r1) 69 $ \i1 ->
  caseUnboxed rep (rd mba 2) 70 $ \r2 ->
  casePure intRep (widen r2) 71 $ \i2 ->
  casePure intRep (plus oldI i0) 72 $ \s0 ->
  casePure intRep (plus s0 i1) 73 $ \s1 ->
  plus s1 i2
  where
    ws = show w
    rep = widthRep w
    litInt' n = AstLitArg (NumberLiteral "int" (show n))
    widen x = AstOp (PrimOp ("int" ++ ws ++ "ToInt#")) [x] [intRep] Nothing
    plus a b = AstOp (PrimOp "+#") [a, b] [intRep] Nothing
    wr mba i v = AstOp (PrimOp ("writeInt" ++ ws ++ "Array#"))
      [mba, litInt i, litInt v, voidArg] [] Nothing
    rd mba i = AstOp (PrimOp ("readInt" ++ ws ++ "Array#"))
      [mba, litInt i, voidArg] [rep] Nothing

badArityBody :: AstExpr
badArityBody = AstOp (PrimOp "casInt8Array#")
  [litInt 0, litInt 0, litInt 1, voidArg] [widthRep 8] Nothing

badResultsBody :: AstExpr
badResultsBody = AstOp (PrimOp "casInt16Array#")
  [litInt 0, litInt 0, litInt 1, litInt 2, voidArg]
  [widthRep 16, widthRep 16] Nothing

-- Verified absent from the pinned GHC.
unknownBody :: AstExpr
unknownBody = AstOp (PrimOp "casInt128Array#")
  [litInt 0, litInt 0, litInt 1, litInt 2, voidArg] [widthRep 64] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
@SCEN@
  "bad_arity" -> Just (mkMainDoc [widthRep 8] badArityBody)
  "bad_results" -> Just (mkMainDoc [widthRep 16] badResultsBody)
  "unknown_width" -> Just (mkMainDoc [widthRep 64] unknownBody)
  _ -> Nothing
""" + "\nlowerAndWrite" + base.PROBE_SRC.split("\nlowerAndWrite", 1)[1]

ORACLE_TMPL = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Internal.IO (IO (..))
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  v <- IO $ \s0 -> case newByteArray# 32# s0 of
    (# s1, a# #) -> case writeInt@W@Array# a# 0# (intToInt@W@# 1#) s1 of
     s2 -> case writeInt@W@Array# a# 1# (intToInt@W@# @SEED@#) s2 of
      s3 -> case writeInt@W@Array# a# 2# (intToInt@W@# 2#) s3 of
       s4 -> case casInt@W@Array# a# 1# (intToInt@W@# @EXPECT@#) (intToInt@W@# @NEW@#) s4 of
        (# s5, o# #) -> case readInt@W@Array# a# 0# s5 of
         (# s6, r0# #) -> case readInt@W@Array# a# 1# s6 of
          (# s7, r1# #) -> case readInt@W@Array# a# 2# s7 of
           (# s8, r2# #) ->
             (# s8, I# (int@W@ToInt# o# +# int@W@ToInt# r0# +# int@W@ToInt# r1# +# int@W@ToInt# r2#) #)
  exitWith (ExitFailure v)
"""

REAL_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibCas (runCas) where
import GHC.Exts
{-# NOINLINE runCas #-}
runCas :: MutableByteArray# RealWorld -> State# RealWorld
       -> (# State# RealWorld, Int# #)
runCas a# s0 =
  case casInt8Array# a# 1# (intToInt8# 0#) (intToInt8# 7#) s0 of
    (# s1, p# #) -> case casInt16Array# a# 1# (intToInt16# 0#) (intToInt16# 8#) s1 of
      (# s2, q# #) -> case casInt32Array# a# 1# (intToInt32# 0#) (intToInt32# 9#) s2 of
        (# s3, r# #) -> case casInt64Array# a# 1# (intToInt64# 0#) (intToInt64# 10#) s3 of
          (# s4, t# #) ->
            (# s4, int8ToInt# p# +# int16ToInt# q# +# int32ToInt# r#
                     +# int64ToInt# t# #)
"""

# (seed, expect, new, exit code); exit = old + e0(1) + cur + e2(2).
CASES = {"hit": (100, 100, 27, 100 + 1 + 27 + 2),
         "miss": (100, 1, 27, 100 + 1 + 100 + 2)}


def scen(w: int, kind: str) -> str:
    return "cas%d%s" % (w, kind)


EXEC_SCENARIOS = tuple(scen(w, k) for w in WIDTHS for k in CASES)


def oracle_src(w: int, kind: str) -> str:
    seed, expect, new, _ = CASES[kind]
    return (ORACLE_TMPL.replace("@W@", str(w)).replace("@SEED@", str(seed))
            .replace("@EXPECT@", str(expect)).replace("@NEW@", str(new)))


_PROBE: tuple[str, str] | None = None
_PREFIX: tuple[str, str] | None = None


def _prune(src: str) -> str:
    """Drop the w168 helpers this probe never uses (-Wunused-top-binds)."""
    for old, new in (
        ("wordRep, word8Rep, addrRep, unliftedRep :: AstRep\n"
         'wordRep = AstRep "word"\nword8Rep = AstRep "word8"\n'
         'addrRep = AstRep "addr"\n',
         "unliftedRep :: AstRep\n"),
        ('litWord :: Integer -> AstArg\nlitWord n = AstLitArg '
         '(NumberLiteral "word" (show n))\n', ""),
    ):
        assert old in src, old
        src = src.replace(old, new)
    start = src.index("-- PrimAlt over a raw 'Addr#'")
    end = src.index("mkDoc :: String")
    return src[:start] + src[end:]


def _probe_src() -> str:
    lines = []
    for w in WIDTHS:
        for kind, (seed, expect, new, _) in CASES.items():
            lines.append('  "%s" -> Just (mkMainDoc [intRep] (casBody %d %d %d %d))'
                         % (scen(w, kind), w, seed, expect, new))
    return _prune(PROBE_SRC).replace("@SCEN@", "\n".join(lines))


def _build(test: unittest.TestCase, work: str, incl: list[str],
           strict: bool) -> str:
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    src = Path(work) / "Probe.hs"
    src.write_text(_probe_src(), encoding="utf-8")
    outdir = Path(work) / "build"
    outdir.mkdir()
    binary = Path(work) / "probe"
    flags = ["-Wall", "-Werror"]
    if strict:
        flags += ["-Wcompat", "-Wincomplete-uni-patterns",
                  "-Wincomplete-record-updates", "-Widentities",
                  "-Wredundant-constraints"]
    proc = run_capture(
        [ghc, *flags, "-j2", *["-i" + d for d in incl], "--make", str(src),
         "-outputdir", str(outdir), "-o", str(binary)],
        BUILD_TIMEOUT, cwd=ROOT)
    test.assertEqual(
        proc.returncode, 0, "probe must build -Wall -Werror clean:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
    return str(binary)


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    global _PROBE
    if _PROBE is None:
        work = tempfile.mkdtemp(prefix="mb-w173-cas-")
        _PROBE = (_build(test, work, ["native-hs/llvm", "native-hs/jstg"],
                         True), work)
    return _PROBE


def ensure_prefix_probe(test: unittest.TestCase) -> tuple[str, str]:
    global _PREFIX
    if _PREFIX is None:
        work = tempfile.mkdtemp(prefix="mb-w173-cas-prefix-")
        for sub in ("llvm", "jstg"):
            base.shutil.copytree(ROOT / "native-hs" / sub, Path(work) / sub,
                                 symlinks=True)
        proc = run_capture(
            ["git", "log", "-S", MARKER, "--reverse", "--format=%P", "-n", "1",
             "--", "native-hs/llvm/MstgToLlvmBitcode.hs"], 60, cwd=ROOT)
        parents = (proc.stdout or b"").decode().strip().split()
        ref = parents[0] if parents else "HEAD"
        proc = run_capture(
            ["git", "show", ref + ":native-hs/llvm/MstgToLlvmBitcode.hs"],
            120, cwd=ROOT)
        test.assertEqual(proc.returncode, 0, "cannot show pre-fix lowerer")
        (Path(work) / "llvm" / "MstgToLlvmBitcode.hs").write_bytes(
            proc.stdout or b"")
        _PREFIX = (_build(test, work, [str(Path(work) / "llvm"),
                                       str(Path(work) / "jstg")], False), work)
    return _PREFIX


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


def native_exit(test: unittest.TestCase, w: int, kind: str,
                work: Path) -> int:
    ghc = find_ghc()
    src = work / ("Oracle_%d_%s.hs" % (w, kind))
    src.write_text(oracle_src(w, kind), encoding="utf-8")
    obj = work / ("oracle_%d_%s_obj" % (w, kind))
    obj.mkdir(exist_ok=True)
    exe = work / ("oracle_%d_%s" % (w, kind))
    proc = run_capture([ghc, "-O2", "-Wall", "-Werror", "--make", str(src),
                        "-outputdir", str(obj), "-o", str(exe)],
                       BUILD_TIMEOUT)
    test.assertEqual(proc.returncode, 0, "oracle must build:\n%s"
                     % (proc.stderr or b"").decode()[-2000:])
    return run_capture([str(exe)], RUN_TIMEOUT).returncode


class SubWordCasRegressionTest(unittest.TestCase):
    """Exact failing-first reproducers: refuse on the parent, lower now."""

    def test_probes_lower_post_fix(self) -> None:
        for scenario in EXEC_SCENARIOS:
            proc, out = run_probe(self, scenario)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0, "%s:\n%s" % (scenario, err[-2000:]))
            self.assertTrue((out / "main.bc").is_file())

    def test_prefix_probes_refuse_pre_fix(self) -> None:
        if not git_available():
            raise unittest.SkipTest("git unavailable")
        binary, work = ensure_prefix_probe(self)
        for w in WIDTHS:
            for kind in CASES:
                with self.subTest(width=w, kind=kind):
                    out = Path(work) / ("pre-" + scen(w, kind))
                    out.mkdir(exist_ok=True)
                    proc = run_capture([binary, scen(w, kind), str(out)],
                                       RUN_TIMEOUT)
                    err = (proc.stderr or b"").decode("utf-8", "replace")
                    self.assertEqual(proc.returncode, 1, err[-2000:])
                    self.assertIn("unsupported primop: casInt%dArray#" % w,
                                  err)

    def test_dispatch_cases_are_new(self) -> None:
        new = LOWERER.read_text(encoding="utf-8")
        for w in WIDTHS:
            self.assertIn('"casInt%dArray#" -> casNarrowArray %d' % (w, w), new)
        self.assertIn("Note [Sub-Word Array CAS]", new)


class SubWordCasPositiveTest(unittest.TestCase):
    """Valid fixed-width CAS programs lower, verify, and run natively."""

    def test_deterministic_and_verified(self) -> None:
        bca, opt = llvm_tool("llvm-bcanalyzer"), llvm_tool("opt")
        for scenario in EXEC_SCENARIOS:
            proc, out = run_probe(self, scenario)
            self.assertEqual(proc.returncode, 0)
            first = (out / "main.bc").read_bytes()
            self.assertTrue(first.startswith(BC_MAGIC), scenario)
            proc2, out2 = run_probe(self, scenario)
            self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                             "%s emission not deterministic" % scenario)
            if bca is None or opt is None:
                continue
            self.assertEqual(
                run_capture([bca, str(out / "main.bc")], RUN_TIMEOUT).returncode,
                0, "%s rejected by llvm-bcanalyzer" % scenario)
            ver = run_capture([opt, "-passes=verify", "-disable-output",
                               str(out / "main.bc")], RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0, "%s: %s" % (
                scenario, (ver.stderr or b"").decode()[-2000:]))

    def test_llvm_as_roundtrip(self) -> None:
        llvmas = llvm_tool("llvm-as")
        if llvmas is None:
            raise unittest.SkipTest("llvm-as missing")
        for scenario in EXEC_SCENARIOS:
            _, out = run_probe(self, scenario)
            ll = out / "roundtrip.ll"
            ll.write_text(disassemble(self, out / "main.bc"), encoding="utf-8")
            proc = run_capture([llvmas, str(ll), "-o", str(out / "rt.bc")],
                               RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0, "%s: %s" % (
                scenario, (proc.stderr or b"").decode()[-2000:]))

    def test_disassembly_carries_exact_cmpxchg(self) -> None:
        for w in WIDTHS:
            for kind in CASES:
                _, out = run_probe(self, scen(w, kind))
                text = base.main_body(disassemble(self, out / "main.bc"))
                self.assertIsNotNone(text)
                assert text is not None
                pin = re.compile(
                    r"cmpxchg ptr [^\n]*, i%d [^\n]*, i%d [^\n]*"
                    r"seq_cst seq_cst, align %d" % (w, w, w // 8))
                self.assertEqual(len(pin.findall(text)), 1,
                                 "%d/%s needs exactly one cmpxchg i%d"
                                 % (w, kind, w))

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            raise unittest.SkipTest("llc/clang missing")
        for w in WIDTHS:
            for kind, (_, _, _, want) in CASES.items():
                _, out = run_probe(self, scen(w, kind))
                got, _ = link_and_run_exit(self, out / "main.bc", out,
                                           scen(w, kind))
                oracle = native_exit(self, w, kind, out)
                self.assertEqual(oracle, want, "oracle %d/%s" % (w, kind))
                self.assertEqual(got, oracle,
                                 "%d/%s exit %d != native %d"
                                 % (w, kind, got, oracle))

    def test_real_source_lowers_and_verifies(self) -> None:
        if frontend_bin() is None:
            raise unittest.SkipTest("ghc-jvm-frontend missing")
        _, work = ensure_probe(self)
        doc = frontend_jstg(self, REAL_SRC, Path(work), "realcas")
        text = doc.read_text(encoding="utf-8")
        for w in WIDTHS:
            self.assertIn("casInt%dArray#" % w, text)
        proc, out = run_lowerfile(self, doc, "realcas")
        self.assertEqual(proc.returncode, 0,
                         (proc.stderr or b"").decode()[-2000:])
        bc = out / "main.bc"
        first = bc.read_bytes()
        proc2, out2 = run_lowerfile(self, doc, "realcas")
        self.assertEqual(first, (out2 / "main.bc").read_bytes())
        opt = llvm_tool("opt")
        if opt is not None:
            self.assertEqual(run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT).returncode, 0)

    def test_no_special_casing(self) -> None:
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("Note [Sub-Word Array CAS]")
        body = text[start:start + 3000].lower()
        for banned in ("fib", "nofib", "queens", "collatz", "sieve"):
            self.assertNotIn(banned, body)


class SubWordCasNegativeTest(unittest.TestCase):
    """Malformed programs fail closed, deterministically."""

    def check(self, scenario: str, needle: str) -> None:
        errs = []
        for _ in range(2):
            proc, _ = run_probe(self, scenario)
            self.assertEqual(proc.returncode, 1, scenario)
            errs.append((proc.stderr or b"").decode("utf-8", "replace"))
        self.assertIn(needle, errs[0])
        self.assertEqual(errs[0], errs[1])

    def test_arity_refuses(self) -> None:
        self.check("bad_arity", "casInt8Array# needs 5 args")

    def test_results_refuse(self) -> None:
        self.check("bad_results", "casInt16Array# needs one result rep")

    def test_absent_width_refuses(self) -> None:
        self.check("unknown_width", "unsupported primop: casInt128Array#")

    def test_unknown_scenario_refuses(self) -> None:
        proc, _ = run_probe(self, "no_such_scenario")
        self.assertEqual(proc.returncode, 2)


if __name__ == "__main__":
    unittest.main()
