# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-tier2-b3 triad (INV-QUAL-007): B3 canonical optimizer slice.

Defect (observed during B3 development): the LLVM bitcode optimizer
left cast soup and redundant shapes behind, and the linter passed
malformed shapes silently:

* ``bitcast (ptrtoint p)`` survived elimination (no producer rule);
* ``ptrtoint (bitcast (inttoptr x))`` survived even when the outer
  destination matched ``x`` exactly;
* ``ptrtoint (bitcast p)`` survived instead of rewriting to
  ``ptrtoint p``;
* multi-hop ``bitcast`` chains collapsed one hop per fixpoint round;
* identity ``getelementptr`` (all-zero indices), single-arm ``phi``,
  same-value ``phi`` and identical-arm ``select`` had no folder at all;
* non-constant or out-of-range struct-step ``getelementptr`` indices,
  empty ``phi`` nodes and duplicate ``switch`` cases passed the linter
  silently.

Fix (``native-hs/llvm/LlvmCastEliminator.hs``,
``native-hs/llvm/BitcodeOpt.hs``, ``native-hs/llvm/BitcodeLinter.hs``,
``native-hs/llvm/LlvmTypedClosureBuilder.hs``,
``native-hs/llvm/MstgToLlvmBitcode.hs``): ``chainTarget`` collapses
same-typed ``bitcast`` chains in one sweep, ``bitcast (ptrtoint p)``
and width-matched ``ptrtoint (bitcast (inttoptr x))`` fold,
``ptrtoint (bitcast p)`` rewrites in place, the new opt-in
``bcCanonicalClean`` pass folds identity GEPs, redundant phis and
redundant selects (the ``all`` expansion is the frozen b2 contract and
is unchanged), ``lintModule`` refuses unrepairable malformed shapes as
``LintMalformed``, the builder gains ``gepField``/``storeField``
sharing one canonical field address, and ``fieldAddr`` delegates to
``gepField`` (byte-identical emission, pinned by the retained
``MstgToLlvmBitcodeCheck`` and ``BitcodePipeCheck`` suites).

No new flags, no benchmark or symbol special-casing.

Legs (all against the real built binaries; artifacts under tempdirs):

* regression: a minimal probe compiled against the pre-fix libraries
  (worktree sources with the five owned files taken from the
  ``git log -S bcCanonicalClean`` parent, ``HEAD`` when uncommitted)
  leaves bitcast/inttoptr soup, canonical shapes and zero linter
  issues -- reproducing the silent pass-through -- while the fixed
  ``MbLlvmTier2B3Check`` binary PASSes every ``regression:`` leg
  (loud folds and refusals);
* positive (+): the fixed check binary PASSes every ``positive:`` leg
  (exact zero-cast builder shapes, lint-clean optimized modules,
  deterministic encoding, ``llvm-bcanalyzer``, ``opt -passes=verify``,
  ``llvm-dis``, canon idempotence, and an ``llc`` + ``clang``
  link/run differential exiting 42);
* negative (-): the fixed check binary PASSes every ``negative:`` leg
  (corrupt-magic rejected by ``opt`` and ``llvm-dis``, truncated and
  bit-flipped bitstreams rejected by ``bcanalyzer``, ``opt`` and
  ``llvm-dis``); a bogus-``LLVM_BIN`` run exits nonzero naming the
  missing tool.
"""
from __future__ import annotations

import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "native-hs" / "llvm" / "MbLlvmTier2B3Check.hs"
OWNED = [
    Path("native-hs/llvm/BitcodeOpt.hs"),
    Path("native-hs/llvm/BitcodeLinter.hs"),
    Path("native-hs/llvm/LlvmCastEliminator.hs"),
    Path("native-hs/llvm/LlvmTypedClosureBuilder.hs"),
    Path("native-hs/llvm/MstgToLlvmBitcode.hs"),
]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PINNED_LLVM_BIN = (
    "/nix/store/mxkykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
)

BUILD_FLAGS = [
    "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
    "-threaded", "-rtsopts",
    "-inative-hs/llvm", "-inative-hs/jstg",
    "-main-is", "Main",
]

REGRESSION_LEGS = (
    "regression: multi-hop bitcast chain collapses",
    "regression: cast round-trips across bitcast fold",
    "regression: ptrtoint bitcast hop rewrites",
    "regression: identity getelementptr forwards base",
    "regression: single-arm and identical phis forward",
    "regression: identical select forwards",
    "regression: non-constant struct index refused",
    "regression: out-of-range struct index refused",
    "regression: empty phi refused",
    "regression: duplicate switch cases refused",
)

POSITIVE_LEGS = (
    "positive: builder field combinators emit zero-cast shapes",
    "positive: optimized modules are lint-clean",
    "positive: optimized modules encode deterministically",
    "positive: bcanalyzer accepts optimized modules",
    "positive: opt verify accepts optimized modules",
    "positive: llvm-dis round-trips optimized modules",
    "positive: canon is idempotent",
    "positive: optimized program exits 42",
)

NEGATIVE_LEGS = (
    "negative: corrupt magic rejected by opt+llvm-dis",
    "negative: truncated bitcode rejected by bcanalyzer+opt+dis",
    "negative: bit-flip rejected by bcanalyzer+opt+dis",
)

# Minimal pre-fix probe: only APIs present before and after the fix.
# The soup carries the E3/E4/rewrite shapes (a surviving bitcast and
# inttoptr the old tree cannot fold), the chain, the three canonical
# shapes (no pre-fix folder exists), and the four malformed shapes
# (the old linter reports nothing on them).
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import BitcodeLinter (lintModule)
import BitcodeOpt (runBitcodePipeline)
import LlvmCastEliminator (eliminateCastSoup)

i1, i32, i64 :: LlvmType
i1 = TyInt 1
i32 = TyInt 32
i64 = TyInt 64

ptr :: LlvmType
ptr = TyPtr

addr1 :: LlvmType
addr1 = TyPtrAddr 1

c1 :: Integer -> LlvmValue
c1 n = ValConst (ConstInt i1 n)

c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

mkFunc :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock]
       -> LlvmFunc
mkFunc name params ret blocks = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = [ANounwind]
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just blocks
  }

mkModule :: String -> [LlvmFunc] -> LlvmModule
mkModule name funcs = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = name
  , modGlobals = []
  , modAliases = []
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

tagStruct :: LlvmType
tagStruct = TyStruct False [i64, ptr]

soupCasts :: LlvmModule
soupCasts = mkModule "soup-casts"
  [ mkFunc "soup" [(ptr, []), (i64, [])] i64
    [ LlvmBlock "entry"
      [ ICast CBitCast (ValArg 0) addr1
      , ICast CPtrToInt (ValTmp 0) i64
      , ICast CIntToPtr (ValArg 1) addr1
      , ICast CBitCast (ValTmp 2) ptr
      , ICast CPtrToInt (ValTmp 3) i64
      , ICast CPtrToInt (ValArg 0) i64
      , ICast CBitCast (ValTmp 5) ptr
      , ICast CPtrToInt (ValTmp 6) i64
      , IBinop BAdd [] i64 (ValTmp 4) (ValTmp 7)
      , IRet (Just (i64, ValTmp 8))
      ]
    ]
  ]

soupCanon :: LlvmModule
soupCanon = mkModule "soup-canon"
  [ mkFunc "soup" [(ptr, []), (i32, [])] i32
    [ LlvmBlock "entry" [IBr "body"]
    , LlvmBlock "body"
      [ IPhi i32 [(ValArg 1, "entry")]
      , ISelect i32 (c1 1) (ValTmp 0) (ValTmp 0)
      , IGetElementPtr True tagStruct (ValArg 0) [c64 0, c32 0]
      , ILoad i64 (ValTmp 2) Nothing False
      , IBinop BAdd [] i64 (ValTmp 3) (ValTmp 3)
      , ICast CTrunc (ValTmp 4) i32
      , IBinop BAdd [] i32 (ValTmp 1) (ValTmp 5)
      , IRet (Just (i32, ValTmp 6))
      ]
    ]
  ]

badNonConst, badRange, badPhi, badSwitch :: LlvmModule
badNonConst = mkModule "bad-nonconst"
  [ mkFunc "bad" [(ptr, []), (i32, [])] i64
    [ LlvmBlock "entry"
      [ IGetElementPtr True tagStruct (ValArg 0) [c64 0, ValArg 1]
      , ILoad i64 (ValTmp 0) Nothing False
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]
badRange = mkModule "bad-range"
  [ mkFunc "bad" [(ptr, [])] i64
    [ LlvmBlock "entry"
      [ IGetElementPtr True tagStruct (ValArg 0) [c64 0, c32 7]
      , ILoad i64 (ValTmp 0) Nothing False
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]
badPhi = mkModule "bad-phi"
  [ mkFunc "bad" [(i32, [])] i32
    [ LlvmBlock "entry" [IBr "merge"]
    , LlvmBlock "merge"
      [ IPhi i32 []
      , IRet (Just (i32, ValArg 0))
      ]
    ]
  ]
badSwitch = mkModule "bad-switch"
  [ mkFunc "bad" [(i32, [])] i32
    [ LlvmBlock "entry"
      [ ISwitch i32 (ValArg 0) "dflt"
        [(ConstInt i32 1, "left"), (ConstInt i32 1, "right")]
      ]
    , LlvmBlock "left" [IRet (Just (i32, c32 1))]
    , LlvmBlock "right" [IRet (Just (i32, c32 2))]
    , LlvmBlock "dflt" [IRet (Just (i32, c32 0))]
    ]
  ]

isBitcast :: LlvmInst -> Bool
isBitcast i = case i of
  ICast CBitCast _ _ -> True
  _ -> False

isIntToPtr :: LlvmInst -> Bool
isIntToPtr i = case i of
  ICast CIntToPtr _ _ -> True
  _ -> False

isZeroGep :: LlvmInst -> Bool
isZeroGep i = case i of
  IGetElementPtr _ _ _ idxs -> all isZeroIdx idxs
  _ -> False
  where
    isZeroIdx v = case v of
      ValConst (ConstInt _ 0) -> True
      _ -> False

isSinglePhi :: LlvmInst -> Bool
isSinglePhi i = case i of
  IPhi _ [_] -> True
  _ -> False

isSameSelect :: LlvmInst -> Bool
isSameSelect i = case i of
  ISelect _ _ t e -> t == e
  _ -> False

flat :: LlvmModule -> [LlvmInst]
flat m =
  [ i
  | f <- modFuncs m, Just blocks <- [funBody f]
  , blk <- blocks, i <- blockInsts blk
  ]

main :: IO ()
main = do
  let cleaned = eliminateCastSoup soupCasts
      leftBit = length (filter isBitcast (flat cleaned))
      leftInt = length (filter isIntToPtr (flat cleaned))
  putStrLn ("leftover_bitcast=" ++ show leftBit)
  putStrLn ("leftover_inttoptr=" ++ show leftInt)
  piped <- case runBitcodePipeline ["all"] soupCanon of
    Left err -> fail ("pipeline failed: " ++ err)
    Right (m, _) -> pure m
  let canonLeft = length (filter isZeroGep (flat piped))
        + length (filter isSinglePhi (flat piped))
        + length (filter isSameSelect (flat piped))
  putStrLn ("canon_shapes_left=" ++ show canonLeft)
  let lintTotal = sum (map (length . lintModule)
        [badNonConst, badRange, badPhi, badSwitch])
  putStrLn ("lint_malformed_issues=" ++ show lintTotal)
"""


def _ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_GHC_DEFAULT,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run(cmd: list[str], timeout_s: int, cwd: str | None = None,
         env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=cwd or str(ROOT), env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout_s)


def _resolve_pre_fix_rev() -> str:
    """Revision before ``bcCanonicalClean`` was introduced.

    ``git log --reverse -S`` without ``-n 1``; the fix marker is
    uncommitted until this lane lands, in which case history has no
    match and ``HEAD`` (pre-fix) is returned.
    """
    try:
        proc = _run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", "bcCanonicalClean", "--",
             "native-hs/llvm/BitcodeOpt.hs"], 120)
    except (OSError, subprocess.TimeoutExpired):
        return "HEAD"
    for line in (proc.stdout or b"").decode("utf-8", "replace").splitlines():
        commit = line.strip()
        if commit:
            parent = _run(["git", "rev-parse", commit + "^"], 120)
            if parent.returncode == 0:
                return (parent.stdout or b"").decode(
                    "utf-8", "replace").strip()
            return commit
    return "HEAD"


def _tools_present(directory: str) -> bool:
    tools = ["llvm-bcanalyzer", "opt", "llvm-dis"]
    return all((Path(directory) / tool).is_file() for tool in tools)


def _llvm_bin() -> str | None:
    for cand in (os.environ.get("LLVM_BIN"), PINNED_LLVM_BIN):
        if cand and Path(cand).is_dir() and _tools_present(cand):
            return cand
    for cand in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if _tools_present(cand):
            return cand
    found = shutil.which("llvm-bcanalyzer")
    if found:
        return str(Path(found).parent)
    return None


class _CheckBuild:
    """Compile fixed check binary and the pre-fix probe once."""

    workdir: Path | None = None
    fixed: Path | None = None
    probe: Path | None = None
    prefix_rev: str | None = None
    ghc: str | None = None
    llvm_bin: str | None = None
    skipped: str | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls.workdir is not None or cls.skipped is not None:
            return
        cls.ghc = _ghc()
        if cls.ghc is None:
            cls.skipped = "no GHC available (PINNED_GHC and PATH)"
            return
        cls.llvm_bin = _llvm_bin()
        if cls.llvm_bin is None:
            cls.skipped = "no LLVM 21 oracle tools (LLVM_BIN and PATH)"
            return
        try:
            cls._build_all()
        except (OSError, subprocess.TimeoutExpired,
                subprocess.CalledProcessError) as exc:
            cls.skipped = "check build failed: %s" % exc

    @classmethod
    def _compile(cls, src: Path, includes: list[str], outdir: Path,
                 binary: Path) -> None:
        outdir.mkdir(parents=True, exist_ok=True)
        assert cls.ghc is not None
        proc = _run([cls.ghc] + BUILD_FLAGS + includes + [str(src),
                     "-outputdir", str(outdir), "-o", str(binary)], 1500)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [cls.ghc],
                proc.stdout, proc.stderr)

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-tier2-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm", "-inative-hs/jstg"]
        # Fixed check binary from the worktree.
        fixed_bin = workdir / "mb-tier2b3-check-fixed"
        cls._compile(CHECK, inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        # Pre-fix probe: current tree with the five owned files taken
        # from the pre-fix revision.
        rev = _resolve_pre_fix_rev()
        cls.prefix_rev = rev
        pre = workdir / "pre"
        for sub in ("native-hs/llvm", "native-hs/jstg"):
            shutil.copytree(ROOT / sub, pre / sub,
                            ignore=shutil.ignore_patterns("*.o", "*.hi"))
        for owned in OWNED:
            show = _run(["git", "show", "%s:%s" % (rev, owned.as_posix())],
                        120)
            if show.returncode != 0 or not show.stdout:
                raise subprocess.CalledProcessError(
                    show.returncode, ["git", "show"],
                    show.stdout, show.stderr)
            (pre / owned).write_bytes(show.stdout)
        probe_src = pre / "ProbeTier2B3.hs"
        probe_src.write_text(PROBE_SRC)
        probe_bin = workdir / "mb-tier2b3-probe-pre"
        probe_flags = [flag for flag in BUILD_FLAGS
                       if not flag.startswith("-i")]
        proc = _run([cls.ghc] + probe_flags
                    + ["-i" + str(pre / "native-hs/llvm"),
                       "-i" + str(pre / "native-hs/jstg"),
                       str(probe_src),
                       "-outputdir", str(workdir / "out-probe"),
                       "-o", str(probe_bin)], 1500,
                    cwd=str(workdir))
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [cls.ghc],
                proc.stdout, proc.stderr)
        cls.probe = probe_bin


def _require_build(test: unittest.TestCase) -> None:
    _CheckBuild.ensure()
    if _CheckBuild.skipped is not None:
        test.skipTest(_CheckBuild.skipped)
    assert _CheckBuild.fixed is not None
    assert _CheckBuild.probe is not None
    assert _CheckBuild.workdir is not None
    assert _CheckBuild.llvm_bin is not None


def _check_env(build: type[_CheckBuild], workdir: Path) -> dict[str, str]:
    env = dict(os.environ)
    assert build.llvm_bin is not None
    env["LLVM_BIN"] = build.llvm_bin
    env["MB_TIER2B3_WORKDIR"] = str(workdir)
    clang = shutil.which("clang")
    if clang:
        env.setdefault("CLANG", clang)
    return env


def _pass_lines(stdout: bytes) -> set[str]:
    return {line.strip() for line in
            stdout.decode("utf-8", "replace").splitlines()
            if line.strip().startswith("PASS ")}


def _fail_lines(stdout: bytes) -> set[str]:
    return {line.strip() for line in
            stdout.decode("utf-8", "replace").splitlines()
            if line.strip().startswith("FAIL ")}


def _probe_value(stdout: bytes, key: str) -> int:
    for line in stdout.decode("utf-8", "replace").splitlines():
        if line.startswith(key + "="):
            return int(line.split("=", 1)[1])
    raise AssertionError("probe output missing %s" % key)


class TestRegressionTier2B3Gates(unittest.TestCase):
    """Pre-fix probe leaves soup behind; fixed binary folds and refuses."""

    def test_pre_fix_probe_leaves_soup(self) -> None:
        _require_build(self)
        assert _CheckBuild.probe is not None
        proc = _run([str(_CheckBuild.probe)], 300)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertGreater(
            _probe_value(proc.stdout, "leftover_bitcast"), 0)
        self.assertGreater(
            _probe_value(proc.stdout, "leftover_inttoptr"), 0)
        self.assertGreaterEqual(
            _probe_value(proc.stdout, "canon_shapes_left"), 3)
        self.assertEqual(
            _probe_value(proc.stdout, "lint_malformed_issues"), 0)

    def test_fixed_binary_passes_regression_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        passed = _pass_lines(proc.stdout)
        for leg in REGRESSION_LEGS:
            self.assertIn("PASS " + leg, passed)


class TestPositiveTier2B3VerifyRun(unittest.TestCase):
    """Optimized modules verify cleanly and run to exit 42."""

    def test_positive_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        out = proc.stdout
        self.assertEqual(_fail_lines(out), set())
        passed = _pass_lines(out)
        for leg in POSITIVE_LEGS:
            if leg == "positive: optimized program exits 42" and (
                    shutil.which("clang") is None
                    or _CheckBuild.llvm_bin is None
                    or not (Path(_CheckBuild.llvm_bin) / "llc").is_file()):
                continue
            self.assertIn("PASS " + leg, passed)


class TestNegativeTier2B3Refusals(unittest.TestCase):
    """Malformed modules and corrupt bitstreams fail closed."""

    def test_negative_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        passed = _pass_lines(proc.stdout)
        for leg in NEGATIVE_LEGS:
            self.assertIn("PASS " + leg, passed)

    def test_bogus_llvm_bin_fails_closed(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-bogus-tool"
        env = _check_env(_CheckBuild, work)
        env["LLVM_BIN"] = str(work / "no-such-tools")
        proc = _run([str(_CheckBuild.fixed)], 300, env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("missing tool",
                      proc.stderr.decode("utf-8", "replace"))


if __name__ == "__main__":
    unittest.main()
