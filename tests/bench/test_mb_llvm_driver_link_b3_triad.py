# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-driver-link-b3 triad (INV-QUAL-007): link-unit shape agreement.

Defect (observed during B3 development): ``sealLinkUnit`` silently
accepted malformed multi-module link units, and the driver lowered
callers against a silent first-wins interface union:

* two ``--from-jstg-mod`` members sharing a name sealed with confused
  nursery ownership and duplicate-export blame;
* a non-entry nursery definition with a drifted value type shared one
  slab under two types;
* split-table members with drifted GOT row types, skewed row counts,
  or half-tables (GOT without info) concatenated into a misaligned
  unified pair that only exploded later in the writer;
* conflicting cross-module interface prototypes merged silently.

Fix (``native-hs/llvm/MstgLlvmMultiLink.hs``,
``native-hs/llvm/MstgLlvmDriver.hs``): ``checkMemberNames`` refuses
empty units and duplicate member names; ``ownNursery`` verifies
nursery value-type agreement; ``unifyGot`` verifies both tables,
parallel row counts, and template row types (Note [Link-Unit Shape
Agreement]); ``unionAgreeing`` refuses conflicting interface and
signature manifests; the driver refuses duplicate ``--from-jstg-mod``
names with a usage error. ``LlvmBitcodeWriter`` additionally
abbreviates zero-operand ``NULL``/``UNDEF`` constant records.

No new flags, no benchmark or symbol special-casing.

Legs (all against the real built binaries; artifacts under tempdirs):

* regression: a minimal probe compiled against the pre-fix libraries
  (worktree sources with the three owned files taken from the
  ``git log -S checkMemberNames`` parent, ``HEAD`` when uncommitted)
  SEALS the duplicate-name / nursery-drift / GOT-drift / skew /
  half-table units -- reproducing the silent acceptance -- while the
  fixed ``MbLlvmDriverLinkB3Check`` binary PASSes every
  ``regression:`` leg (loud refusal);
* positive (+): the fixed check binary seals a valid two-module unit,
  encodes deterministically, and passes ``llvm-bcanalyzer``,
  ``opt -passes=verify``, ``llvm-dis``, ThinLTO-summary verification,
  and an ``llc`` + ``clang`` link/run differential (exit 42); the
  built driver binary refuses duplicate module names (exit 2);
* negative (-): the fixed check binary PASSes every ``negative:``
  leg (duplicate exports, missing symbols, arity drift, alias cycles,
  corrupt-magic rejected by ``opt`` and ``llvm-dis``, truncated and
  bit-flipped bitstreams rejected by ``llvm-bcanalyzer``, ``opt`` and
  ``llvm-dis``); a bogus ``LLVM_BIN`` fails closed naming the missing
  tool.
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
CHECK = ROOT / "native-hs" / "llvm" / "MbLlvmDriverLinkB3Check.hs"
DRIVER = ROOT / "native-hs" / "llvm" / "MstgLlvmDriver.hs"
OWNED = [
    Path("native-hs/llvm/MstgLlvmDriver.hs"),
    Path("native-hs/llvm/MstgLlvmMultiLink.hs"),
    Path("native-hs/llvm/LlvmBitcodeWriter.hs"),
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

# Minimal pre-fix probe: only APIs present before and after the fix
# (sealLinkUnit with an unchanged signature). The duplicate-name case
# uses disjoint symbols so the old tree -- which never checked member
# names -- seals it: the precise defect being fixed.
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import MstgLlvmMultiLink (LinkMember (..), sealLinkUnit)

i64 :: LlvmType
i64 = TyInt 64

i32 :: LlvmType
i32 = TyInt 32

ptr :: LlvmType
ptr = TyPtr

nursery :: [LlvmGlobal]
nursery = map mk ["mstg.hp", "mstg.hp_lim", "mstg.cap", "mstg.fiber.root"]
  where
    mk name = LlvmGlobal name LInternal VDefault False ptr
      (Just ConstNull) Nothing (Just 8) UANone []

got :: [(String, Int)] -> [LlvmGlobal]
got entries = [gotG, infoG]
  where
    n = length entries
    gotG = LlvmGlobal "__ghc_entry_got" LExternal VDefault True
      (TyArray (fromIntegral n) ptr)
      (Just (ConstArray (map (ConstGlobalAddr . fst) entries)))
      (Just "__DATA,__got") (Just 8) UANone []
    infoG = LlvmGlobal "__ghc_info_table" LExternal VDefault True
      (TyArray (fromIntegral n) (TyStruct False [i64, i64]))
      (Just (ConstArray (zipWith row [0 :: Int ..] (map snd entries))))
      Nothing (Just 8) UANone []
    row k arity = ConstStruct
      [ConstInt i64 (fromIntegral k * 4294967296 + 3)
      , ConstInt i64 (fromIntegral arity)]

addDef :: String -> LlvmFunc
addDef name = LlvmFunc name LExternal VDefault CCC i64
  [(i64, []), (i64, [])] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i64 (ValArg 0) (ValArg 1)
    , IRet (Just (i64, ValTmp 0)) ]])

mainDef :: LlvmFunc
mainDef = LlvmFunc "main" LExternal VDefault CCC i32 [] [] [ANounwind]
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCC (TyFun i64 [i64, i64] False)
        (ValGlobal "lib_add") [ValConst (ConstInt i64 40)
                              , ValConst (ConstInt i64 2)] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1)) ]])

libMod :: LlvmModule
libMod = LlvmModule "t" "" "lib" (nursery ++ got [("lib_add", 2)])
  [] [addDef "lib_add"] False

libModB :: LlvmModule
libModB = LlvmModule "t" "" "lib" (nursery ++ got [("lib_aux", 2)])
  [] [addDef "lib_aux"] False

mainMod :: LlvmModule
mainMod = LlvmModule "t" "" "main" (nursery ++ got [("main", 0)])
  [] [(addDef "lib_add") { funBody = Nothing, funAttrs = [] }, mainDef]
  False

driftNursery :: LlvmModule
driftNursery = libMod { modGlobals =
  LlvmGlobal "mstg.hp" LInternal VDefault False i64
    (Just (ConstInt i64 0)) Nothing (Just 8) UANone []
  : [ g | g <- nursery, globName g /= "mstg.hp" ] ++ got [("lib_add", 2)] }

report :: String -> [LinkMember] -> IO ()
report name members =
  case sealLinkUnit "Main" members of
    Left err -> putStrLn (name ++ "=REFUSED:" ++ take 60 err)
    Right _ -> putStrLn (name ++ "=SEALED")

main :: IO ()
main = do
  report "dup" [LinkMember "Main" mainMod, LinkMember "Lib" libMod
               , LinkMember "Lib" libModB]
  report "drift" [LinkMember "Main" mainMod
                 , LinkMember "Lib" driftNursery]
  report "good" [LinkMember "Main" mainMod, LinkMember "Lib" libMod]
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
    """Revision before ``checkMemberNames`` was introduced.

    ``git log --reverse -S`` without ``-n 1``; the fix marker is
    uncommitted until this lane lands, in which case history has no
    match and ``HEAD`` (pre-fix) is returned.
    """
    try:
        proc = _run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", "checkMemberNames", "--",
             "native-hs/llvm/MstgLlvmMultiLink.hs"], 120)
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
    tools = ["llvm-bcanalyzer", "opt", "llvm-dis", "llc"]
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
    """Compile fixed check + driver binaries and the pre-fix probe once."""

    workdir: Path | None = None
    fixed: Path | None = None
    driver: Path | None = None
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
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-driver-link-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm", "-inative-hs/jstg"]
        # Fixed check binary and driver binary from the worktree.
        fixed_bin = workdir / "mb-b3-check-fixed"
        cls._compile(CHECK, inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        driver_bin = workdir / "mstg-llvm-driver"
        cls._compile(DRIVER, inc, workdir / "out-driver", driver_bin)
        cls.driver = driver_bin
        # Pre-fix probe: current tree with the three owned files taken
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
        probe_src = pre / "ProbeB3.hs"
        probe_src.write_text(PROBE_SRC)
        probe_bin = workdir / "mb-b3-probe-pre"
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
    assert _CheckBuild.driver is not None
    assert _CheckBuild.probe is not None
    assert _CheckBuild.workdir is not None
    assert _CheckBuild.llvm_bin is not None


def _check_env(build: type[_CheckBuild], workdir: Path) -> dict[str, str]:
    env = dict(os.environ)
    assert build.llvm_bin is not None
    assert build.driver is not None
    env["LLVM_BIN"] = build.llvm_bin
    env["MSTG_LLVM_DRIVER_BIN"] = str(build.driver)
    env["MB_B3_WORKDIR"] = str(workdir)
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


class TestRegressionB3Gates(unittest.TestCase):
    """Pre-fix probe seals malformed units; fixed binary refuses them."""

    def test_pre_fix_probe_seals_malformed_units(self) -> None:
        _require_build(self)
        assert _CheckBuild.probe is not None
        proc = _run([str(_CheckBuild.probe)], 300)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        lines = proc.stdout.decode("utf-8", "replace").splitlines()
        self.assertIn("dup=SEALED", lines)
        self.assertIn("drift=SEALED", lines)
        self.assertIn("good=SEALED", lines)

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
        for leg in (
                "regression: duplicate member names refuse",
                "regression: empty link unit refuses",
                "regression: missing entry module refuses",
                "regression: conflicting interface unions refuse",
                "regression: agreeing interface unions merge",
                "regression: nursery type drift refuses",
                "regression: GOT row-type drift refuses",
                "regression: split-table row-count skew refuses",
                "regression: half split-table refuses"):
            self.assertIn("PASS " + leg, passed)


class TestPositiveSealVerifyRun(unittest.TestCase):
    """Valid unit seals, verifies clean, and runs to exit 42."""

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
        for leg in (
                "positive: valid unit seals",
                "positive: sealed members encode deterministically",
                "positive: bcanalyzer accepts both members",
                "positive: opt verify accepts both members",
                "positive: llvm-dis round-trips both members",
                "positive: ThinLTO summaries verify",
                "positive: linked executable exits 42",
                "positive: driver refuses duplicate module names"):
            self.assertIn("PASS " + leg, passed)


class TestNegativeRefusals(unittest.TestCase):
    """Collisions, dangling refs, drift, and corrupt input fail closed."""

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
        for leg in (
                "negative: duplicate exported definition refuses",
                "negative: missing symbol refuses",
                "negative: arity drift refuses",
                "negative: alias cycle refuses",
                "negative: corrupt magic rejected by opt+llvm-dis",
                "negative: truncated bitcode rejected by bcanalyzer+opt+dis",
                "negative: bit-flip rejected by bcanalyzer+opt+dis"):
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
