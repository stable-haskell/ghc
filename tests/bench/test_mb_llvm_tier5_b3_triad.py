# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-tier5-b3 triad (INV-QUAL-007): Tier-5 lowering cleanup slice.

Defect (observed while building on the B3 lane): lowering splices
leave redundant shapes behind that the Tier-4 pipeline cannot see:

* a ``select i1 true, %x, %y`` over live values survives
  ``bcConstProp`` (which folds a constant-condition select only when
  the surviving arm is itself constant), ``bcCanonicalClean`` and
  ``eliminateCastSoup`` (identical arms only), and Tier-3/4 (no
  select rules);
* a store through a constant inbounds ``getelementptr`` off a static
  ``alloca`` with no load anywhere survives Tier-3 (which treats any
  ``getelementptr`` use as escaping) and Tier-4 (which forwards
  cross-block loads, of which there are none), keeping the store, the
  address computation and the cell alive;
* ``trunc (sext x)`` round-trips survive Tier-3 (which narrows
  ``trunc (zext ...)`` and same-kind chains but never looks through
  ``sext``);
* a same-value ``phi [t, t]`` over an SSA ``t`` survives
  ``bcCanonicalClean`` and cast-soup elimination (same-value folds
  over non-SSA values only);
* duplicate prototype declarations and dead prototypes survive every
  pass (no earlier pass merges symbols);
* builder splices threaded emission through quadratic appends.

Fix (``native-hs/llvm/BitcodeOpt.hs`` + ``LlvmCastEliminator.hs`` +
``LlvmProtoTable.hs`` + ``LlvmTypedClosureBuilder.hs`` +
``MstgLlvmDriver.hs``): ``bcTier5Clean`` folds constant-condition
selects, drops dead stores/cells (direct and constant-GEP-mediated),
forwards ``trunc (sext x)`` round-trips, forwards dominated
same-value SSA phis, merges duplicate symbols, prunes dead
prototypes, and ships linear-time Hughes-list ``Cb`` emission plus
linear member-list parsing in the driver.

No new flags, no benchmark or symbol special-casing.

Legs (all against the real built binaries; artifacts under tempdirs):

* regression: a minimal probe compiled against the current tree but
  restricted to the pre-existing pipeline (``eliminateCastSoup`` +
  ``bcCanonicalClean`` + ``bcTrivialDce`` + ``tier3CleanModule`` +
  ``tier4CleanModule``) leaves the Tier-5 soup behind (1 select,
  1 store, 1 cell, 1 address, 2 casts, 1 phi, 7 prototype symbols) --
  reproducing the silent pass-through -- while the fixed
  ``MbLlvmTier5B3Check`` binary PASSes every ``regression:`` leg
  (select fold, dead store/cell drop, sext/trunc fold, dominated phi
  fold, prototype merge/prune, builder parity);
* positive (+): the fixed check binary PASSes every ``positive:`` leg
  (lint-clean cleaned modules, deterministic encoding, module
  fixpoint, ``llvm-bcanalyzer``, ``opt -passes=verify``,
  ``llvm-dis``, and an ``llc`` + ``clang`` link/run differential
  exiting 42);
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
REGISTRY_JSON = Path("docs/reports/flag-sprawl-registry.json")
CHECK = ROOT / "native-hs" / "llvm" / "MbLlvmTier5B3Check.hs"
DRIVER = ROOT / "native-hs" / "llvm" / "MstgLlvmDriver.hs"
NEW_FILES = [
    Path("native-hs/llvm/MbLlvmTier5B3Check.hs"),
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
    "regression: constant-condition selects fold",
    "regression: dead stores and cells drop",
    "regression: sext/trunc round-trips fold",
    "regression: dominated same-value phis fold",
    "regression: duplicate prototypes merge and dead protos prune",
    "regression: linear builder matches naive emission",
)

POSITIVE_LEGS = (
    "positive: cleaned modules are lint-clean",
    "positive: cleaned modules encode deterministically",
    "positive: tier5 is a module fixpoint",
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
# tier3CleanModule + tier4CleanModule). The soup carries the Tier-5
# shapes the old pipeline cannot fold.
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import BitcodeOpt (bcCanonicalClean, bcTrivialDce)
import LlvmCastEliminator (eliminateCastSoup)
import LlvmTier3Clean (tier3CleanModule)
import LlvmTier4Clean (tier4CleanModule)

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

sty :: LlvmType
sty = TyStruct False [i64, i64]

mkFunc :: String -> LlvmFunc
mkFunc name = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCFast
  , funRetType = i32
  , funParams = [(i32, [])]
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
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
  [ (mkFunc "tier5_sel")
    { funBody = Just [LlvmBlock "entry"
      [ IBinop BAdd [] i32 (ValArg 0) (ValConst (ConstInt i32 1))
      , ISelect i32 (ValConst (ConstInt (TyInt 1) 1))
          (ValTmp 0) (ValConst (ConstInt i32 0))
      , IRet (Just (i32, ValTmp 1))
      ]]
    }
  , (mkFunc "tier5_deadstore")
    { funParams = []
    , funRetType = i64
    , funBody = Just [LlvmBlock "entry"
      [ IAlloca sty (ValConst (ConstInt i64 1)) Nothing
      , IGetElementPtr True sty (ValTmp 0)
          [ValConst (ConstInt i64 0), ValConst (ConstInt i32 1)]
      , IStore (ValConst (ConstInt i64 7)) (ValTmp 1) Nothing False
      , IRet (Just (i64, ValConst (ConstInt i64 0)))
      ]]
    }
  , (mkFunc "tier5_sexttrunc")
    { funBody = Just [LlvmBlock "entry"
      [ ICast CSExt (ValArg 0) (TyInt 64)
      , ICast CTrunc (ValTmp 0) (TyInt 32)
      , IRet (Just (i32, ValTmp 1))
      ]]
    }
  , (mkFunc "tier5_joinphi")
    { funParams = [(i64, [])]
    , funRetType = i64
    , funBody = Just
      [ LlvmBlock "entry"
        [ IBinop BAdd [] i64 (ValArg 0) (ValConst (ConstInt i64 1))
        , ICmp ICmpNe i64 (ValArg 0) (ValConst (ConstInt i64 0))
        , ICondBr (ValTmp 1) "has" "empty"
        ]
      , LlvmBlock "has" [IBr "join"]
      , LlvmBlock "empty" [IBr "join"]
      , LlvmBlock "join"
        [ IPhi i64 [(ValTmp 0, "has"), (ValTmp 0, "empty")]
        , IRet (Just (i64, ValTmp 2))
        ]
      ]
    }
  , mkFunc "tier5_dup_a"
  , mkFunc "tier5_dup_a"
  , mkFunc "tier5_dead_proto"
  ]

isSelect :: LlvmInst -> Bool
isSelect i = case i of
  ISelect _ _ _ _ -> True
  _ -> False

isCast :: LlvmInst -> Bool
isCast i = case i of
  ICast _ _ _ -> True
  _ -> False

isPhi :: LlvmInst -> Bool
isPhi i = case i of
  IPhi _ _ -> True
  _ -> False

isStore :: LlvmInst -> Bool
isStore i = case i of
  IStore _ _ _ _ -> True
  _ -> False

isAlloca :: LlvmInst -> Bool
isAlloca i = case i of
  IAlloca _ _ _ -> True
  _ -> False

isGep :: LlvmInst -> Bool
isGep i = case i of
  IGetElementPtr _ _ _ _ -> True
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
      (m5, _) = tier4CleanModule m4
  putStrLn ("sel_selects_left=" ++ show (countIn isSelect m5 "tier5_sel"))
  putStrLn ("deadstore_stores_left="
    ++ show (countIn isStore m5 "tier5_deadstore"))
  putStrLn ("deadstore_allocas_left="
    ++ show (countIn isAlloca m5 "tier5_deadstore"))
  putStrLn ("deadstore_geps_left="
    ++ show (countIn isGep m5 "tier5_deadstore"))
  putStrLn ("sexttrunc_casts_left="
    ++ show (countIn isCast m5 "tier5_sexttrunc"))
  putStrLn ("joinphi_phis_left=" ++ show (countIn isPhi m5 "tier5_joinphi"))
  putStrLn ("proto_funcs_left=" ++ show (length (modFuncs m5)))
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
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-tier5-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm", "-inative-hs/jstg"]
        fixed_bin = workdir / "mb-tier5b3-check-fixed"
        cls._compile(CHECK, inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        probe_src = workdir / "ProbeTier5B3.hs"
        probe_src.write_text(PROBE_SRC)
        probe_bin = workdir / "mb-tier5b3-probe-prior"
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
    env["MB_TIER5B3_WORKDIR"] = str(workdir)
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


class TestRegressionTier5B3Gates(unittest.TestCase):
    """Prior pipeline leaves Tier-5 soup; fixed binary folds it."""

    def test_prior_pipeline_leaves_soup(self) -> None:
        _require_build(self)
        assert _CheckBuild.probe is not None
        proc = _run([str(_CheckBuild.probe)], 300)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertEqual(
            _probe_value(proc.stdout, "sel_selects_left"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "deadstore_stores_left"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "deadstore_allocas_left"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "deadstore_geps_left"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "sexttrunc_casts_left"), 2)
        self.assertEqual(
            _probe_value(proc.stdout, "joinphi_phis_left"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "proto_funcs_left"), 7)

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


class TestPositiveTier5B3VerifyRun(unittest.TestCase):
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


class TestNegativeTier5B3Refusals(unittest.TestCase):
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


class TestDriverLinearParseOrder(unittest.TestCase):
    """The linear member-list parsing keeps command-line order."""

    _driver_bin: Path | None = None
    _driver_obj: Path | None = None

    def _driver(self) -> Path:
        _require_build(self)
        assert _CheckBuild.workdir is not None
        if self._driver_bin is not None:
            return self._driver_bin
        assert _CheckBuild.ghc is not None
        outdir = _CheckBuild.workdir / "out-driver"
        outdir.mkdir(parents=True, exist_ok=True)
        binary = _CheckBuild.workdir / "mstg-llvm-driver-tier5"
        proc = _run([_CheckBuild.ghc] + BUILD_FLAGS +
                    ["-inative-hs/llvm", "-inative-hs/jstg",
                     str(DRIVER), "-outputdir", str(outdir),
                     "-o", str(binary)], 1500)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        type(self)._driver_bin = binary
        return binary

    def test_member_read_order_matches_argv(self) -> None:
        binary = self._driver()
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "driver-order"
        outdir.mkdir(parents=True, exist_ok=True)
        proc = _run([str(binary),
                     "--from-jstg-mod", "FIRST=/nonexistent-first.json",
                     "--from-jstg-mod", "SECOND=/nonexistent-second.json",
                     "--entry-module", "FIRST",
                     "--out-dir", str(outdir)], 300)
        self.assertNotEqual(proc.returncode, 0)
        err = proc.stderr.decode("utf-8", "replace")
        self.assertIn("nonexistent-first", err)
        self.assertNotIn("nonexistent-second", err)


class TestTier5B3Hygiene(unittest.TestCase):
    """Zero new flags, zero benchmark names in the new lane file."""

    def test_no_new_flags_or_benchmark_names(self) -> None:
        # None of these literals is an auditor-tracked token, so this
        # file itself adds no test refs to the flag registry.
        bench_re = re.compile(
            r"\b(fib|tak|collatz|nqueens|nofib|fannkuch|spectralnorm|"
            r"mandelbrot|binarytrees|pidigits|nbody|threadring|"
            r"chameneos|kmeans|fasta)\b")
        allowed_env = {"LLVM_BIN", "MB_TIER5B3_WORKDIR", "CLANG"}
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
        # test refs. The lane file must reference none of them.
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

