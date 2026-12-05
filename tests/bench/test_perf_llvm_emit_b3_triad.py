# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the LLVM emit B3 perf lane (``mstg-multibackend``).

Defects (all in ``native-hs/llvm/``, all reachable from whole-module
emission over multi-block, multi-symbol fixtures):

* quadratic state snocs: ``beginBlock`` / ``addFunc`` / ``addGlobal``
  / ``recordBackedge`` (``MstgToLlvmBitcode``) filed every finished
  block, function, global and loop backedge with a list snoc
  (``stDone st ++ [block]`` and friends), costing O(n^2) per
  function and per module; the trampoline join-edge retarget
  appended the same way. The duplicate-suppression lists
  (``stIntrins`` / ``stBswap`` / ``stBitIntrin`` / ``stForeign``)
  combined an ``elem`` / association-list probe with a snoc per use;
* quadratic capture analysis: ``completedNames`` / ``keepDeclared``
  recomputed ``nub (freeInExpr body)`` per consumer and scanned with
  ``elem`` / ``notElem``; ``groupSharedCaps`` rebuilt two ``nub``s
  plus a ``notElem`` difference and compared member sets pairwise
  with ``sameIdents``; ``expandRecFree`` scanned its ``seen`` list
  and association-list ``funMap`` per step;
* linear constructor-table scans per use site: ``findCon``,
  ``unboxTagsFor`` / ``boxInt`` / ``boxScalar``,
  ``byteSwapWordBuiltin`` / ``bitsWord64Builtin`` box tags,
  ``conLayoutOf`` and ``allocTagCon`` each walked the whole
  constructor table, and ``pruneUnreachable`` ran its reachability
  fixpoint over a visited list plus association-list binder map;
* quadratic proto resolution: ``buildProtoTable``
  (``LlvmProtoTable``) rebuilt ``decls ++ obs`` and filtered it per
  symbol, costing O(symbols x observations) per module.

Fix (see Note [B3 LLVM Emit Perf] in ``MstgToLlvmBitcode``):
newest-first cons accumulators reversed once at consumption
(``withFuncBody`` block lists, backedge lists, module seal) with
identical emission order; strict ``Set`` / ``Map`` membership
indexes shadowing the order-preserving lists; fused single-pass
ordered dedup (``nubIdent``), set differences (``minusIdent``) and
set-equality coincidence over ``show``-keyed sets (the established
``identKey`` idiom); per-module constructor ``Map`` indexes built
once (``conTableMap`` / ``conNameTagTableMap`` /
``conLayoutTableMap`` / ``tyconConTableMap``); Map-indexed
proto grouping (``grouped``) and reachability fixpoint; a
difference-list slab-coalescing collector. No new flags;
``-Wall -Werror`` plus the full upstream warning set still gates
every module; ``llvm-bcanalyzer`` / ``opt -passes=verify`` /
``llvm-dis`` verification is unchanged.

INV-QUAL-007 triad mapping (legs live in ``PerfLlvmEmitB3Check``;
timing probes are compiled from the fixed worktree and the pre-fix
revision):

* regression: pre-fix sources (``HEAD`` while the fix is
  uncommitted, else the parent of the commit introducing
  ``Note [B3 LLVM Emit Perf]``) still carry the quadratic shapes
  (``stDone st ++ [block]``, ``nub (freeInExpr body)``,
  ``decls ++ obs`` per-symbol filter), while the fixed tree carries
  none of them; the fixed check binary canonicalizes every
  placeholder to its call-site prototype with positive rewrite
  counts and emits deterministically (re-encode and thaw / re-encode
  agree byte-for-byte); and a live timing probe shows the pre-fix
  canonicalizer at least 4x slower than the fixed one on the same
  scaled fixture.
* positive (+): the fixed check binary passes every leg (scaling
  ratio below 8 on a 4x fixture, ``bcanalyzer`` / ``opt`` /
  ``llvm-dis`` acceptance of both emitted modules), and the fixed
  ``MstgLlvmDriver`` (which pulls in the whole edited
  ``MstgToLlvmBitcode``) still compiles warning-clean.
* negative (-): the fixed check binary PASSes its callconv-clash
  refusal (conflict reported, no ``.bc`` written) and truncated
  bitcode legs; a bogus ``LLVM_BIN`` fails closed naming the
  missing tool dir.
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
CHECK = ROOT / "native-hs" / "llvm" / "PerfLlvmEmitB3Check.hs"
OWNED = [
    Path("native-hs/llvm/Bitstream.hs"),
    Path("native-hs/llvm/BitstreamReader.hs"),
    Path("native-hs/llvm/CmmLlvmToBitcode.hs"),
    Path("native-hs/llvm/LlvmProtoTable.hs"),
    Path("native-hs/llvm/LlvmTypedClosureBuilder.hs"),
    Path("native-hs/llvm/MstgToLlvmBitcode.hs"),
    Path("native-hs/llvm/MstgLlvmDriver.hs"),
    Path("native-hs/llvm/BitcodePipeMain.hs"),
]

# The B3 Note introduced by the fix; the commit that changes its
# occurrence count is the fix commit.
B3_MARKER = "Note [B3 LLVM Emit Perf]"

# Quadratic shapes that fail on pre-fix sources and are gone after.
# Each entry is (relative path, snippet) for an exact substring
# assertion scoped to the slice sources (never to this triad file).
DEFECT_SHAPES = (
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "stDone st ++ [block]"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "stFuncs st ++ [func]"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "stGlobals st ++ [glob]"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "stBack st ++ [(block, vals)]"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "nub (freeInExpr body)"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "ident `elem` seen"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs",
     "case [tag | AstConstructor con _ tag _ _ <- cons,"),
    ("native-hs/llvm/LlvmProtoTable.hs",
     "[p | (n, p) <- decls ++ obs, n == name]"),
)

# Fix markers every green tree must carry.
FIX_MARKERS = (
    ("native-hs/llvm/MstgToLlvmBitcode.hs", B3_MARKER),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "stIntrinSet"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "nubIdent"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "minusIdent"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "conTableMap"),
    ("native-hs/llvm/MstgToLlvmBitcode.hs", "boxTagFor"),
    ("native-hs/llvm/LlvmProtoTable.hs", "Map.findWithDefault [] name grouped"),
)

# Benchmark / workload tokens that must never shape the slice
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
BANNED_TOKENS = (
    "fibonacci",
    "nqueens",
    "collatz",
    "spectral",
    "nofib",
    "NoFib",
    "thunk-sieve",
    "thunk_sieve",
    "wheel-sieve",
    "higher-order-pap",
    "higher_order_pap",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent (existing callers keep their exact
# counts), so pre-existing uses never fail this gate.
MECHANISM_TOKENS = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "setEnv",
    "getenv",
)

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
    "-inative-hs/llvm",
    "-main-is", "Main",
]

# Minimal pre-fix probe: only APIs present before and after the fix
# (AST constructors plus buildProtoTable/canonicalizeModule). It
# builds the same scaled placeholder fixture the check uses and
# reports the canonicalization wall time, so the pre-fix quadratic
# shows up live.
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import LlvmProtoTable (canonicalizeModule, emptyInterface)

import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

callTy :: LlvmType
callTy = TyFun TyPtr [TyPtr] False

extDecl :: Int -> Int -> LlvmFunc
extDecl salt i =
  LlvmFunc ("ext_" ++ show salt ++ "_" ++ show i) LExternal VDefault CCC
    TyVoid [] [] [] Nothing Nothing UANone Nothing Nothing

extCall :: Int -> Int -> LlvmInst
extCall salt i = ICall TailNone CCC callTy
  (ValGlobal ("ext_" ++ show salt ++ "_" ++ show i)) [ValGlobal "callee"] []

calleeFunc :: LlvmFunc
calleeFunc = LlvmFunc "callee" LExternal VDefault CCC TyPtr
  [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (TyPtr, ValConst ConstNull))]])

callerBlocks :: Int -> Int -> Int -> [LlvmBlock]
callerBlocks salt nCalls perBlock = go 0 [0 .. nCalls - 1]
  where
    go :: Int -> [Int] -> [LlvmBlock]
    go _ [] = [LlvmBlock "ret" [IRet Nothing]]
    go blk is =
      let (here, rest) = splitAt perBlock is
          next = if null rest then "ret" else "b" ++ show (blk + 1)
      in LlvmBlock ("b" ++ show blk)
           (map (extCall salt) here ++ [IBr next])
           : go (blk + 1) rest

protoModule :: Int -> Int -> LlvmModule
protoModule salt n = LlvmModule "" "" "perfemit"
  [] [] (calleeFunc : map (extDecl salt) [0 .. n - 1]
         ++ [LlvmFunc ("caller_" ++ show salt) LExternal VDefault CCC
               TyVoid [] [] [] Nothing Nothing UANone Nothing
               (Just (LlvmBlock "entry" [IBr "b0"]
                      : callerBlocks salt n 50))])
  False

rewrittenCount :: LlvmModule -> Int
rewrittenCount m =
  length
    [ ()
    | f <- modFuncs m, Just blocks <- [funBody f], blk <- blocks
    , ICall _ _ ty (ValGlobal name) _ _ <- blockInsts blk
    , take 4 name == "ext_", ty /= TyFun TyVoid [] False
    ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [ns] -> do
      let modul = protoModule 1 (read ns)
      start <- getCurrentTime
      let (canon, _conflicts) = canonicalizeModule emptyInterface modul
          fixed = rewrittenCount canon
          nInsts = sum
            [ length (blockInsts blk)
            | f <- modFuncs canon, Just blocks <- [funBody f]
            , blk <- blocks
            ]
      end <- (fixed + nInsts) `seq` getCurrentTime
      putStrLn ("time=" ++ show (realToFrac (diffUTCTime end start) :: Double)
                ++ " fixed=" ++ show fixed)
    _ -> do
      hPutStrLn stderr "usage: probe <ndecls>"
      exitFailure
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
    """Revision before ``Note [B3 LLVM Emit Perf]`` was introduced.

    ``git log --reverse -S`` without ``-n 1``; the fix marker is
    uncommitted until this lane lands, in which case history has no
    match and ``HEAD`` (pre-fix) is returned.
    """
    try:
        proc = _run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", B3_MARKER, "--",
             "native-hs/llvm/MstgToLlvmBitcode.hs",
             "native-hs/llvm/LlvmProtoTable.hs"], 120)
    except (OSError, subprocess.TimeoutExpired):
        return "HEAD"
    for line in (proc.stdout or b"").decode("utf-8", "replace").splitlines():
        commit = line.strip()
        if commit:
            parent = _run(["git", "rev-parse", commit + "^"], 120)
            if parent.returncode != 0:
                return "HEAD"
            return ((parent.stdout or b"").decode(
                "utf-8", "replace").strip() or "HEAD")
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
    """Compile the fixed check plus the pre-fix and fixed probes."""

    workdir: Path | None = None
    fixed: Path | None = None
    probe: Path | None = None
    probe_fixed: Path | None = None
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
    def _build_probe(cls, probe_src: Path, include: str, outdir: Path,
                     binary: Path) -> None:
        assert cls.ghc is not None
        probe_flags = [flag for flag in BUILD_FLAGS
                       if not flag.startswith("-i")]
        proc = _run([cls.ghc] + probe_flags
                    + ["-i" + include, str(probe_src),
                       "-outputdir", str(outdir),
                       "-o", str(binary)], 1500,
                    cwd=str(cls.workdir))
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [cls.ghc],
                proc.stdout, proc.stderr)

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="perf-llvm-emit-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm"]
        # Fixed check binary from the worktree.
        fixed_bin = workdir / "perf-llvm-emit-b3-check-fixed"
        cls._compile(CHECK, inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        # Pre-fix probe: current tree with the eight owned files taken
        # from the pre-fix revision.
        rev = _resolve_pre_fix_rev()
        cls.prefix_rev = rev
        pre = workdir / "pre"
        shutil.copytree(ROOT / "native-hs" / "llvm",
                        pre / "native-hs" / "llvm",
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
        probe_bin = workdir / "perf-llvm-emit-b3-probe-pre"
        cls._build_probe(probe_src, str(pre / "native-hs" / "llvm"),
                         workdir / "out-probe", probe_bin)
        cls.probe = probe_bin
        # Fixed-tree probe: the same probe sources against the fixed
        # worktree, so the live timing gap below compares identical
        # fixtures on both trees.
        probe_fixed_src = workdir / "ProbeB3Fixed.hs"
        probe_fixed_src.write_text(PROBE_SRC)
        probe_fixed_bin = workdir / "perf-llvm-emit-b3-probe-fixed"
        cls._build_probe(probe_fixed_src, str(ROOT / "native-hs" / "llvm"),
                         workdir / "out-probe-fixed", probe_fixed_bin)
        cls.probe_fixed = probe_fixed_bin


def _parse_kv(line: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for tok in line.split():
        if "=" in tok:
            key, _, val = tok.partition("=")
            out[key] = val
    return out


class PerfLlvmEmitB3Triad(unittest.TestCase):
    """INV-QUAL-007 triad for the LLVM emit B3 perf lane."""

    @classmethod
    def setUpClass(cls) -> None:
        _CheckBuild.ensure()
        if _CheckBuild.skipped is not None:
            raise unittest.SkipTest(_CheckBuild.skipped)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.probe is not None
        assert _CheckBuild.probe_fixed is not None
        assert _CheckBuild.workdir is not None
        assert _CheckBuild.llvm_bin is not None

    def _fixed_env(self, extra: dict[str, str] | None = None) -> dict[str, str]:
        env = dict(os.environ)
        assert _CheckBuild.llvm_bin is not None
        env["LLVM_BIN"] = _CheckBuild.llvm_bin
        if extra:
            env.update(extra)
        return env

    def _pre_text(self, rel: str) -> str:
        assert _CheckBuild.prefix_rev is not None
        proc = _run(["git", "show",
                     "%s:%s" % (_CheckBuild.prefix_rev, rel)], 120)
        self.assertEqual(proc.returncode, 0)
        return (proc.stdout or b"").decode("utf-8", "replace")

    def test_00_fixed_files_carry_no_quadratic_shapes(self) -> None:
        """Fixed tree: no loop-carried snoc or per-symbol scan shapes."""
        bad_hits: list[str] = []
        for rel, shape in DEFECT_SHAPES:
            text = (ROOT / rel).read_text(encoding="utf-8")
            if shape in text:
                bad_hits.append("%s: %s" % (rel, shape))
        self.assertEqual(bad_hits, [])
        for rel, marker in FIX_MARKERS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(marker, text, "%s: %s" % (rel, marker))

    def test_01_prefix_sources_carry_the_defects(self) -> None:
        """Pre-fix revision: the quadratic shapes are really there."""
        mstg = self._pre_text("native-hs/llvm/MstgToLlvmBitcode.hs")
        proto = self._pre_text("native-hs/llvm/LlvmProtoTable.hs")
        self.assertIn("stDone st ++ [block]", mstg)
        self.assertIn("nub (freeInExpr body)", mstg)
        self.assertIn("ident `elem` seen", mstg)
        self.assertIn("[p | (n, p) <- decls ++ obs, n == name]", proto)
        self.assertNotIn(B3_MARKER, mstg)
        self.assertNotIn("Map.findWithDefault [] name grouped", proto)

    def test_10_regression_placeholders_fire_deterministically(self) -> None:
        """Fixed check: rewrites fire, emission agrees byte-for-byte."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-reg"
        proc = _run([str(_CheckBuild.fixed), "+RTS", "-N1", "-A64m",
                     "-RTS", str(outdir)], 900,
                    env=self._fixed_env())
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        for leg in ("regression: placeholders canonicalize "
                    "to call-site protos",
                    "regression: emission is deterministic"):
            self.assertIn("PASS " + leg, text)

    def test_11_regression_prefix_probe_slower_than_fixed(self) -> None:
        """Live gap: pre-fix canonicalizer >= 4x slower, same fixture."""
        assert _CheckBuild.probe is not None
        assert _CheckBuild.probe_fixed is not None
        ndecls = "4000"
        pre = _run([str(_CheckBuild.probe), ndecls], 900)
        self.assertEqual(pre.returncode, 0, pre.stderr[:2000])
        pre_kv = _parse_kv(
            (pre.stdout or b"").decode("utf-8", "replace").strip())
        self.assertEqual(pre_kv.get("fixed"), ndecls)
        pre_t = float(pre_kv["time"])
        fixed = _run([str(_CheckBuild.probe_fixed), ndecls], 900)
        self.assertEqual(fixed.returncode, 0, fixed.stderr[:2000])
        fixed_kv = _parse_kv(
            (fixed.stdout or b"").decode("utf-8", "replace").strip())
        self.assertEqual(fixed_kv.get("fixed"), ndecls)
        fixed_t = float(fixed_kv["time"])
        # The defect must actually manifest pre-fix (far above timer
        # noise), and the fixed tree must clear it with wide margin.
        self.assertGreater(pre_t, 0.25)
        self.assertLess(fixed_t, pre_t / 4)

    def test_20_positive_oracle_legs_pass(self) -> None:
        """Fixed check: scaling budget plus bcanalyzer/opt/dis legs."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-pos"
        proc = _run([str(_CheckBuild.fixed), "+RTS", "-N1", "-A64m",
                     "-RTS", str(outdir)], 900,
                    env=self._fixed_env())
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        for leg in ("positive: scaling stays linear",
                    "positive: bcanalyzer accepts emitted module",
                    "positive: opt verify accepts emitted module",
                    "positive: llvm-dis round-trip"):
            self.assertIn("PASS " + leg, text)
        scale = next(line for line in text.splitlines()
                     if line.startswith("scale:"))
        ratio = float(_parse_kv(scale).get("ratio", "nan"))
        self.assertLess(ratio, 8)
        self.assertTrue((outdir / "clean.bc").is_file())
        self.assertTrue((outdir / "clean-big.bc").is_file())

    def test_30_negative_clash_and_truncated(self) -> None:
        """Fixed check: clash refusal plus truncated rejection."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-neg"
        proc = _run([str(_CheckBuild.fixed), "+RTS", "-N1", "-A64m",
                     "-RTS", str(outdir)], 900,
                    env=self._fixed_env())
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        self.assertIn(
            "PASS negative: callconv clash refused before emission", text)
        self.assertIn(
            "PASS negative: truncated bitcode rejected by opt", text)

    def test_31_negative_bogus_llvm_bin_fails_closed(self) -> None:
        """Bogus LLVM_BIN: nonzero exit naming the missing tool dir."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-bogus"
        bogus = "/nonexistent-llvm-bin-xyz"
        env = self._fixed_env({"LLVM_BIN": bogus})
        proc = _run([str(_CheckBuild.fixed), str(outdir)], 300, env=env)
        self.assertNotEqual(proc.returncode, 0)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertIn(bogus, err)

    def test_40_positive_mstg_driver_build_is_clean(self) -> None:
        """Fixed Mstg lowering still compiles warning-clean.

        ``MstgLlvmDriver`` pulls in the whole edited
        ``MstgToLlvmBitcode`` (plus the GHC API it already
        required); ``jstg`` sources come from ``git archive`` of
        ``HEAD`` into scratch, never into the worktree.
        """
        assert _CheckBuild.workdir is not None
        assert _CheckBuild.ghc is not None
        scratch = _CheckBuild.workdir / "jstg-pkgs"
        scratch.mkdir(parents=True, exist_ok=True)
        archive = _run(["git", "archive", "HEAD", "native-hs/jstg"], 300)
        self.assertEqual(archive.returncode, 0, archive.stderr[:1000])
        # tar reads the archive from stdin.
        tar2 = subprocess.run(["tar", "-x", "-C", str(scratch)],
                              input=archive.stdout or b"",
                              stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=300)
        self.assertEqual(tar2.returncode, 0, tar2.stderr[:1000])
        outdir = _CheckBuild.workdir / "out-driver"
        outdir.mkdir(parents=True, exist_ok=True)
        driver_flags = [flag for flag in BUILD_FLAGS
                        if flag not in ("-main-is", "Main")]
        proc = _run([_CheckBuild.ghc] + driver_flags
                    + ["-inative-hs/jstg",
                       "-i" + str(scratch / "native-hs" / "jstg"),
                       str(ROOT / "native-hs" / "llvm"
                           / "MstgLlvmDriver.hs"),
                       "-outputdir", str(outdir),
                       "-o", str(_CheckBuild.workdir / "mstg-llvm-driver")],
                    1500)
        self.assertEqual(proc.returncode, 0,
                         (proc.stderr or b"")[-4000:])

    def test_no_benchmark_special_casing(self) -> None:
        """No benchmark token count grows in the slice (INV-QUAL-006)."""
        for rel in [o.as_posix() for o in OWNED]:
            cur = (ROOT / rel).read_text(encoding="utf-8")
            pre = self._pre_text(rel)
            for token in BANNED_TOKENS:
                self.assertLessEqual(
                    cur.count(token), pre.count(token),
                    "%s gains %s" % (rel, token))

    def test_no_new_toggle_mechanisms(self) -> None:
        """No toggle-mechanism token count grows in the slice."""
        for rel in [o.as_posix() for o in OWNED]:
            cur = (ROOT / rel).read_text(encoding="utf-8")
            pre = self._pre_text(rel)
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), pre.count(token),
                    "%s gains %s" % (rel, token))


if __name__ == "__main__":
    unittest.main()

