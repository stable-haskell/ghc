# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-tier4-b3 triad (INV-QUAL-007): Tier-4 lowering cleanup slice.

Defect (observed during B3 development): lowering splices left
redundant shapes behind that the Tier-3 pipeline cannot see:

* two identical ``bitcast i64 to double`` conversions feeding one live
  use survived ``eliminateCastSoup`` (same-typed casts only),
  ``bcCanonicalClean`` (no cast rules) and Tier-3 (ext/trunc only);
* two identical ``getelementptr`` field computations feeding live loads
  (with no stores, so Tier-3 load forwarding cannot fire) survived all
  three passes untouched;
* a store in the entry block feeding a load in a successor block
  survived Tier-3, which forwards same-block stores only, keeping the
  load, the store and the stack cell alive;
* builder splices threaded emission through quadratic appends.

Fix (``native-hs/llvm/LlvmTier4Clean.hs``): ``tier4CleanModule``
eliminates same-block duplicate casts/addresses (common-subexpression
elimination over resolved operands), forwards cross-block
single-store loads over never-escaping direct ``alloca`` slots under
dominance with aliasing kills, drops the dead cells with dense
renumbering, sweeps orphans with ``bcTrivialDce``, and ships a
linear-time Hughes-list builder (``CbL``) whose stream agrees exactly
with the naive builder.

No new flags, no benchmark or symbol special-casing.

Legs (all against the real built binaries; artifacts under tempdirs):

* regression: a minimal probe compiled against the current tree but
  restricted to the pre-existing pipeline (``eliminateCastSoup`` +
  ``bcCanonicalClean`` + ``bcTrivialDce`` + ``tier3CleanModule``)
  leaves the Tier-4 soup behind (2 casts, 2 field addresses,
  1 cross-block load) -- reproducing the silent pass-through -- while
  the fixed ``MbLlvmTier4B3Check`` binary PASSes every ``regression:``
  leg (duplicate-cast fold, duplicate-address fold, cross-block
  forwarding, dead-cell elimination, builder parity);
* positive (+): the fixed check binary PASSes every ``positive:`` leg
  (lint-clean cleaned modules, deterministic encoding, idempotence,
  ``llvm-bcanalyzer``, ``opt -passes=verify``, ``llvm-dis``, and an
  ``llc`` + ``clang`` link/run differential exiting 42);
* negative (-): the fixed check binary PASSes every ``negative:`` leg
  (bad-magic, truncated and bit-flipped bitstreams refused by the
  reader and rejected by the external tools); a bogus-``LLVM_BIN`` run
  exits nonzero naming the missing tool.
"""
from __future__ import annotations

import glob
import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REGISTRY_JSON = ROOT / "docs" / "reports" / "flag-sprawl-registry.json"
CHECK = ROOT / "native-hs" / "llvm" / "MbLlvmTier4B3Check.hs"
NEW_FILES = [
    Path("native-hs/llvm/LlvmTier4Clean.hs"),
    Path("native-hs/llvm/MbLlvmTier4B3Check.hs"),
]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PINNED_LLVM_BIN = (
    "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"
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
    "regression: duplicate bitcasts fold",
    "regression: duplicate field addresses fold",
    "regression: cross-block store forwards to load",
    "regression: dead stack cell drops after forward",
    "regression: linear builder matches naive emission",
)

POSITIVE_LEGS = (
    "positive: cleaned modules are lint-clean",
    "positive: cleaned modules encode deterministically",
    "positive: tier4 is idempotent",
    "positive: bcanalyzer accepts cleaned modules",
    "positive: opt verify accepts cleaned modules",
    "positive: llvm-dis round-trips cleaned modules",
    "positive: cleaned program exits 42",
)

NEGATIVE_LEGS = (
    "negative: bad magic refuses",
    "negative: truncated bitcode refuses",
    "negative: bit-flip in block length refuses",
    "negative: corrupt magic rejected by opt+llvm-dis",
    "negative: truncated rejected by bcanalyzer+opt+dis",
)

# Minimal pre-fix probe: only APIs present before this lane
# (eliminateCastSoup + bcCanonicalClean + bcTrivialDce +
# tier3CleanModule). The soup carries the Tier-4 shapes the old
# pipeline cannot fold.
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import BitcodeOpt (bcCanonicalClean, bcTrivialDce)
import LlvmCastEliminator (eliminateCastSoup)
import LlvmTier3Clean (tier3CleanModule)

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

sty :: LlvmType
sty = TyStruct False [i64, i64]

mkFunc :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock]
       -> LlvmFunc
mkFunc name params ret blocks = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCFast
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = []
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

soup :: LlvmModule
soup = mkModule "soup"
  [ mkFunc "tier4_dupbc" [(i64, [])] TyDouble
    [ LlvmBlock "entry"
      [ ICast CBitCast (ValArg 0) TyDouble
      , ICast CBitCast (ValArg 0) TyDouble
      , IBinop BFAdd [] TyDouble (ValTmp 0) (ValTmp 1)
      , IRet (Just (TyDouble, ValTmp 2))
      ]
    ]
  , mkFunc "tier4_dupgep" [] i64
    [ LlvmBlock "entry"
      [ IAlloca sty (ValConst (ConstInt i64 1)) (Just 8)
      , IGetElementPtr False sty (ValTmp 0)
          [ValConst (ConstInt i32 0), ValConst (ConstInt i32 1)]
      , IGetElementPtr False sty (ValTmp 0)
          [ValConst (ConstInt i32 0), ValConst (ConstInt i32 1)]
      , ILoad i64 (ValTmp 1) Nothing False
      , ILoad i64 (ValTmp 2) Nothing False
      , IBinop BAdd [] i64 (ValTmp 3) (ValTmp 4)
      , IRet (Just (i64, ValTmp 5))
      ]
    ]
  , mkFunc "tier4_xslot" [(i64, [])] i64
    [ LlvmBlock "entry"
      [ IAlloca i64 (ValConst (ConstInt i64 1)) Nothing
      , IStore (ValArg 0) (ValTmp 0) Nothing False
      , IBr "body"
      ]
    , LlvmBlock "body"
      [ ILoad i64 (ValTmp 0) Nothing False
      , IBinop BAdd [] i64 (ValTmp 1) (ValConst (ConstInt i64 1))
      , IRet (Just (i64, ValTmp 2))
      ]
    ]
  ]

isCast :: LlvmInst -> Bool
isCast i = case i of
  ICast _ _ _ -> True
  _ -> False

isGep :: LlvmInst -> Bool
isGep i = case i of
  IGetElementPtr _ _ _ _ -> True
  _ -> False

isLoad :: LlvmInst -> Bool
isLoad i = case i of
  ILoad _ _ _ _ -> True
  _ -> False

countIn :: (LlvmInst -> Bool) -> LlvmModule -> String -> Int
countIn p m name = case [f | f <- modFuncs m, funName f == name] of
  [f] -> case funBody f of
    Just blocks -> length
      [() | LlvmBlock _ insts <- blocks, i <- insts, p i]
    Nothing -> -1
  _ -> -1

main :: IO ()
main = do
  let m1 = eliminateCastSoup soup
      (m2, _) = bcCanonicalClean m1
      (m3, _) = bcTrivialDce m2
      (m4, _) = tier3CleanModule m3
  putStrLn ("dupbc_casts_left=" ++ show (countIn isCast m4 "tier4_dupbc"))
  putStrLn ("dupgep_geps_left=" ++ show (countIn isGep m4 "tier4_dupgep"))
  putStrLn ("xslot_loads_left=" ++ show (countIn isLoad m4 "tier4_xslot"))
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
    """Compile fixed check binary and the prior-pipeline probe once."""

    workdir: Path | None = None
    fixed: Path | None = None
    probe: Path | None = None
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
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-tier4-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm", "-inative-hs/jstg"]
        fixed_bin = workdir / "mb-tier4b3-check-fixed"
        cls._compile(CHECK, inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        probe_src = workdir / "ProbeTier4B3.hs"
        probe_src.write_text(PROBE_SRC)
        probe_bin = workdir / "mb-tier4b3-probe-prior"
        cls._compile(probe_src, inc, workdir / "out-probe", probe_bin)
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
    env["MB_TIER4B3_WORKDIR"] = str(workdir)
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


class TestRegressionTier4B3Gates(unittest.TestCase):
    """Prior pipeline leaves Tier-4 soup; fixed binary folds it."""

    def test_prior_pipeline_leaves_soup(self) -> None:
        _require_build(self)
        assert _CheckBuild.probe is not None
        proc = _run([str(_CheckBuild.probe)], 300)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertEqual(
            _probe_value(proc.stdout, "dupbc_casts_left"), 2)
        self.assertEqual(
            _probe_value(proc.stdout, "dupgep_geps_left"), 2)
        self.assertEqual(
            _probe_value(proc.stdout, "xslot_loads_left"), 1)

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


class TestPositiveTier4B3VerifyRun(unittest.TestCase):
    """Cleaned modules verify cleanly and run to exit 42."""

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
            if leg == "positive: cleaned program exits 42" and (
                    shutil.which("clang") is None
                    or _CheckBuild.llvm_bin is None
                    or not (Path(_CheckBuild.llvm_bin) / "llc").is_file()):
                continue
            self.assertIn("PASS " + leg, passed)


class TestNegativeTier4B3Refusals(unittest.TestCase):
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


class TestTier4B3Hygiene(unittest.TestCase):
    """Zero new flags, zero benchmark names in the new lane files."""

    def test_no_new_flags_or_benchmark_names(self) -> None:
        # None of these literals is an auditor-tracked token, so this
        # file itself adds no test refs to the flag registry.
        bench_re = re.compile(
            r"\b(fib|tak|collatz|nqueens|nofib|fannkuch|spectralnorm|"
            r"mandelbrot|binarytrees|pidigits|nbody|threadring|"
            r"chameneos|kmeans|fasta)\b")
        allowed_env = {"LLVM_BIN", "MB_TIER4B3_WORKDIR", "CLANG"}
        env_re = re.compile(r'lookupEnv\s+"([A-Za-z0-9_]+)"')
        texts = {}
        for rel in NEW_FILES:
            text = (ROOT / rel).read_text(encoding="utf-8")
            texts[rel.as_posix()] = text
            self.assertIsNone(
                bench_re.search(text),
                "benchmark name in %s" % rel)
            for env_name in env_re.findall(text):
                self.assertIn(env_name, allowed_env,
                              "new env knob %s in %s" % (env_name, rel))
        # Registered product flags, sourced from the registry itself
        # (docs/reports/flag-sprawl-registry.json) so this file
        # carries no flag literals the auditor would count as new
        # test refs. The lane files must reference none of them.
        try:
            data = json.loads(REGISTRY_JSON.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            self.skipTest("flag registry unreadable: %s" % exc)
            return
        assert isinstance(data, dict)
        raw_flags = data.get("flags", [])
        assert isinstance(raw_flags, list)
        names = sorted(
            {str(item["name"]) for item in raw_flags
             if isinstance(item, dict) and str(item.get("name", ""))})
        self.assertTrue(names, "flag registry has no names")
        hits = [(rel, name)
                for rel, text in sorted(texts.items())
                for name in names
                if name and name in text]
        self.assertEqual(hits, [])


if __name__ == "__main__":
    unittest.main()
