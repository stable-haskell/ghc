# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM fused multiply-add primops (w175).

Defect (fixed in this slice, owned files ``native-hs/llvm/`` only):
``fmaddDouble#``, ``fmsubDouble#``, ``fnmaddDouble#``, ``fnmsubDouble#``
and the four ``Float#`` twins (real GHC 9.14 primops) refused at the
``lowerPrimop`` catch-all with ``unsupported primop:``, so no
``.hs -> MSTG -> LLVM`` document using fused multiply-add could lower.

Fix: each primop is one ``llvm.fma.f64``/``llvm.fma.f32`` call (single
rounding) with the sign variants formed by exact ``fneg`` of the
product factor and/or the addend. Anchored by Note [Fused
Multiply-Add Lowering].

Triad layout (INV-QUAL-007), on self-authored in-memory JSTG fixtures
(never the canonical kernels, INV-TEST-004):

* regression: the eight probes refuse on the parent lowerer with
  ``unsupported primop:`` and lower post-fix;
* positive (+): the eight probes lower deterministically, pass
  ``llvm-bcanalyzer`` / ``opt -passes=verify`` / the ``llvm-as``
  roundtrip, carry the exact ``llvm.fma`` call (and the right ``fneg``
  count), and run differentially against pinned native GHC oracles;
  one real ``.hs`` leg through the pinned frontend lowers and verifies;
* negative (-): arity, result-rep, and an absent spelling fail closed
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
    frontend_jstg, git_available, link_and_run_exit, llvm_tool,
    run_capture,
)

MARKER = '"fmaddDouble#" -> floatFma False False'
# (stem, negate product, negate addend, Python value of x*y+z shape)
VARIANTS = (("fmadd", False, False), ("fmsub", False, True),
            ("fnmadd", True, False), ("fnmsub", True, True))
LANES = (("Double", "double", 64), ("Float", "float", 32))
X, Y, Z = 3, 4, 5
BIAS = 100


def expected(stem: str) -> int:
    prod = X * Y
    return BIAS + {"fmadd": prod + Z, "fmsub": prod - Z,
                   "fnmadd": -prod + Z, "fnmsub": -prod - Z}[stem]


def scen(stem: str, lane: str) -> str:
    return stem + lane


EXEC_SCENARIOS = tuple(scen(s, l) for s, _, _ in VARIANTS
                       for l, _, _ in LANES)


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
intRep, doubleRep, floatRep :: AstRep
intRep = AstRep "int"
doubleRep = AstRep "double"
floatRep = AstRep "float"

-- Pure single-result primop bound with a default-only PrimAlt.
casePure :: AstRep -> AstExpr -> Integer
         -> (AstArg -> AstExpr) -> AstExpr
casePure rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (PrimAlt rep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "p"

op :: String -> [AstArg] -> AstRep -> AstExpr
op name as rep = AstOp (PrimOp name) as [rep] Nothing

-- Build x,y,z at the lane via int2<Lane>#, fuse, and answer
-- BIAS + lane2Int#(result).
fmaBody :: String -> AstRep -> String -> String -> Integer -> AstExpr
fmaBody prim rep toInt intTo bias =
  casePure rep (op intTo [litInt 3] rep) 60 $ \x ->
  casePure rep (op intTo [litInt 4] rep) 61 $ \y ->
  casePure rep (op intTo [litInt 5] rep) 62 $ \z ->
  casePure rep (op prim [x, y, z] rep) 63 $ \r ->
  casePure intRep (op toInt [r] intRep) 64 $ \i ->
  op "+#" [i, litInt bias] intRep

badArityBody :: AstExpr
badArityBody = op "fmaddDouble#" [litInt 0, litInt 1] doubleRep

badResultBody :: AstExpr
badResultBody = op "fnmsubFloat#" [litInt 0, litInt 1, litInt 2] doubleRep

-- Verified absent from the pinned GHC.
unknownBody :: AstExpr
unknownBody = op "fmaxDouble#" [litInt 0, litInt 1, litInt 2] doubleRep

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
@SCEN@
  "bad_arity" -> Just (mkMainDoc [doubleRep] badArityBody)
  "bad_result" -> Just (mkMainDoc [doubleRep] badResultBody)
  "unknown_spelling" -> Just (mkMainDoc [doubleRep] unknownBody)
  _ -> Nothing
""" + "\nlowerAndWrite" + base.PROBE_SRC.split("\nlowerAndWrite", 1)[1]

ORACLE_TMPL = r"""
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  let x = int2@L@# 3#
      y = int2@L@# 4#
      z = int2@L@# 5#
  exitWith (ExitFailure (I# (@L2I@ (@P@ x y z) +# 100#)))
"""

REAL_SRC = r"""
{-# LANGUAGE MagicHash #-}
module LibFma (runFma) where
import GHC.Exts
{-# NOINLINE runFma #-}
runFma :: Double# -> Float# -> Int#
runFma d f =
  double2Int# (fmaddDouble# d d d) +# double2Int# (fmsubDouble# d d d)
    +# double2Int# (fnmaddDouble# d d d) +# double2Int# (fnmsubDouble# d d d)
    +# float2Int# (fmaddFloat# f f f) +# float2Int# (fmsubFloat# f f f)
    +# float2Int# (fnmaddFloat# f f f) +# float2Int# (fnmsubFloat# f f f)
"""

_PROBE: tuple[str, str] | None = None
_PREFIX: tuple[str, str] | None = None


def _prim(stem: str, lane: str) -> str:
    return "%s%s#" % (stem, lane)


def _probe_src() -> str:
    lines = []
    for stem, _, _ in VARIANTS:
        for lane, low, _ in LANES:
            to_int = "double2Int#" if lane == "Double" else "float2Int#"
            int_to = "int2Double#" if lane == "Double" else "int2Float#"
            lines.append(
                '  "%s" -> Just (mkMainDoc [intRep] (fmaBody "%s" '
                '%sRep "%s" "%s" %d))'
                % (scen(stem, lane), _prim(stem, lane), low, to_int,
                   int_to, BIAS))
    return PROBE_SRC.replace("@SCEN@", "\n".join(lines))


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
        work = tempfile.mkdtemp(prefix="mb-w175-fma-")
        _PROBE = (_build(test, work, ["native-hs/llvm", "native-hs/jstg"],
                         True), work)
    return _PROBE


def ensure_prefix_probe(test: unittest.TestCase) -> tuple[str, str]:
    global _PREFIX
    if _PREFIX is None:
        work = tempfile.mkdtemp(prefix="mb-w175-fma-prefix-")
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


def native_exit(test: unittest.TestCase, stem: str, lane: str,
                work: Path) -> int:
    ghc = find_ghc()
    src = work / ("Oracle_%s%s.hs" % (stem, lane))
    text = (ORACLE_TMPL.replace("@L@", lane)
            .replace("@L2I@", "double2Int#" if lane == "Double"
                     else "float2Int#")
            .replace("@P@", _prim(stem, lane)))
    src.write_text(text, encoding="utf-8")
    obj = work / ("oracle_%s%s_obj" % (stem, lane))
    obj.mkdir(exist_ok=True)
    exe = work / ("oracle_%s%s" % (stem, lane))
    proc = run_capture([ghc, "-O2", "-Wall", "-Werror", "--make", str(src),
                        "-outputdir", str(obj), "-o", str(exe)],
                       BUILD_TIMEOUT)
    test.assertEqual(proc.returncode, 0, "oracle must build:\n%s"
                     % (proc.stderr or b"").decode()[-2000:])
    return run_capture([str(exe)], RUN_TIMEOUT).returncode


class FmaRegressionTest(unittest.TestCase):
    """Exact failing-first reproducers: refuse on the parent, lower now."""

    def test_probes_lower_post_fix(self) -> None:
        for scenario in EXEC_SCENARIOS:
            proc, out = run_probe(self, scenario)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             "%s:\n%s" % (scenario, err[-2000:]))
            self.assertTrue((out / "main.bc").is_file())

    def test_prefix_probes_refuse_pre_fix(self) -> None:
        if not git_available():
            raise unittest.SkipTest("git unavailable")
        binary, work = ensure_prefix_probe(self)
        for stem, _, _ in VARIANTS:
            for lane, _, _ in LANES:
                with self.subTest(prim=_prim(stem, lane)):
                    out = Path(work) / ("pre-" + scen(stem, lane))
                    out.mkdir(exist_ok=True)
                    proc = run_capture(
                        [binary, scen(stem, lane), str(out)], RUN_TIMEOUT)
                    err = (proc.stderr or b"").decode("utf-8", "replace")
                    self.assertEqual(proc.returncode, 1, err[-2000:])
                    self.assertIn(
                        "unsupported primop: " + _prim(stem, lane), err)

    def test_dispatch_cases_are_new(self) -> None:
        new = LOWERER.read_text(encoding="utf-8")
        for stem, neg_p, neg_a in VARIANTS:
            for lane, _, w in LANES:
                self.assertIn(
                    '"%s" -> floatFma %s %s "llvm.fma.f%d"'
                    % (_prim(stem, lane), neg_p, neg_a, w), new)
        self.assertIn("Note [Fused Multiply-Add Lowering]", new)


class FmaPositiveTest(unittest.TestCase):
    """Valid FMA programs lower, verify, and run natively."""

    def test_deterministic_and_verified(self) -> None:
        bca, opt = llvm_tool("llvm-bcanalyzer"), llvm_tool("opt")
        for scenario in EXEC_SCENARIOS:
            proc, out = run_probe(self, scenario)
            self.assertEqual(proc.returncode, 0)
            first = (out / "main.bc").read_bytes()
            self.assertTrue(first.startswith(BC_MAGIC), scenario)
            _, out2 = run_probe(self, scenario)
            self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                             "%s emission not deterministic" % scenario)
            if bca is None or opt is None:
                continue
            self.assertEqual(
                run_capture([bca, str(out / "main.bc")],
                            RUN_TIMEOUT).returncode,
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
            ll.write_text(disassemble(self, out / "main.bc"),
                          encoding="utf-8")
            proc = run_capture([llvmas, str(ll), "-o", str(out / "rt.bc")],
                               RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0, "%s: %s" % (
                scenario, (proc.stderr or b"").decode()[-2000:]))

    def test_disassembly_carries_exact_fma(self) -> None:
        for stem, neg_p, neg_a in VARIANTS:
            for lane, low, w in LANES:
                _, out = run_probe(self, scen(stem, lane))
                text = base.main_body(disassemble(self, out / "main.bc"))
                self.assertIsNotNone(text)
                assert text is not None
                calls = re.findall(
                    r"call %s @llvm\.fma\.f%d\(%s [^\n]*" % (low, w, low),
                    text)
                self.assertEqual(len(calls), 1, "%s needs one fma" % scen(
                    stem, lane))
                negs = len(re.findall(r"= fneg %s " % low, text))
                self.assertEqual(negs, int(neg_p) + int(neg_a),
                                 "%s fneg count" % scen(stem, lane))

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            raise unittest.SkipTest("llc/clang missing")
        for stem, _, _ in VARIANTS:
            for lane, _, _ in LANES:
                _, out = run_probe(self, scen(stem, lane))
                got, _ = link_and_run_exit(self, out / "main.bc", out,
                                           scen(stem, lane))
                oracle = native_exit(self, stem, lane, out)
                self.assertEqual(oracle, expected(stem),
                                 "oracle %s%s" % (stem, lane))
                self.assertEqual(got, oracle, "%s%s exit %d != native %d"
                                 % (stem, lane, got, oracle))

    def test_real_source_lowers_and_verifies(self) -> None:
        if frontend_bin() is None:
            raise unittest.SkipTest("ghc-jvm-frontend missing")
        _, work = ensure_probe(self)
        doc = frontend_jstg(self, REAL_SRC, Path(work), "realfma")
        text = doc.read_text(encoding="utf-8")
        for stem, _, _ in VARIANTS:
            for lane, _, _ in LANES:
                self.assertIn(_prim(stem, lane), text)
        proc, out = run_lowerfile(self, doc, "realfma")
        self.assertEqual(proc.returncode, 0,
                         (proc.stderr or b"").decode()[-2000:])
        bc = out / "main.bc"
        first = bc.read_bytes()
        _, out2 = run_lowerfile(self, doc, "realfma")
        self.assertEqual(first, (out2 / "main.bc").read_bytes())
        opt = llvm_tool("opt")
        if opt is not None:
            self.assertEqual(run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT).returncode, 0)

    def test_no_special_casing(self) -> None:
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("Note [Fused Multiply-Add Lowering]")
        body = text[start:start + 3000].lower()
        for banned in ("fib", "nofib", "queens", "collatz", "sieve"):
            self.assertNotIn(banned, body)


class FmaNegativeTest(unittest.TestCase):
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
        self.check("bad_arity", "fmaddDouble# needs 3 args")

    def test_result_rep_refuses(self) -> None:
        self.check("bad_result", "fnmsubFloat# needs TyFloat result")

    def test_absent_spelling_refuses(self) -> None:
        self.check("unknown_spelling", "unsupported primop: fmaxDouble#")

    def test_unknown_scenario_refuses(self) -> None:
        proc, _ = run_probe(self, "no_such_scenario")
        self.assertEqual(proc.returncode, 2)


if __name__ == "__main__":
    unittest.main()
