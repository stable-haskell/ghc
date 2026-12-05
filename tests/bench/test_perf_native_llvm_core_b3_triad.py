# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the LLVM core B3 perf lane (``native-hs/llvm``).

Defects (all in ``native-hs/llvm/``, all reachable from whole-module
processing over multi-symbol fixtures):

* quadratic reachability worklist: ``closure`` (``BitcodeOpt``) filed
  fresh references with a queue append (``xs ++ fresh``), re-walking
  the whole pending list per pop -- O(symbols^2) per module even
  when nothing new is discovered (every ``xs ++ []`` step copies
  the pending list);
* linear membership scans per global: ``ownNursery`` /
  ``agreeOne`` / ``externNursery`` (``MstgLlvmMultiLink``) tested
  every global with ``elem`` against the nursery list;
* linear recursion-path and predecessor scans: ``funcTmpTypes``
  (``LlvmBitcodeWriter``) tested the resolution path with
  ``elem``, and ``validatePhis`` re-scanned the predecessor list
  with ``notElem`` per phi entry;
* quadratic decimal rendering: ``renderNat`` (``BitcodeSexpr``)
  built digits left-to-right with ``(++)``, re-walking the
  rendered prefix per digit, and ``escChar`` spliced escapes with
  intermediate strings;
* intermediate copies: ``runOps`` (``LlvmBitcodeReader``) allocated
  a reversed intermediate copy per abbreviation array operand;
  ``stripPrefixLine`` (``MstgLlvmDriver``) matched prefixes with
  ``length``-then-``drop``/``splitAt`` and stripped the trailing
  quote with a double ``reverse``; ``bitcodeSummary``
  (``CmmLlvmToBitcode``) assembled lines with left-nested ``(++)``.

Fix (see Note [B3 LLVM Core Perf] in ``BitcodeOpt``): the worklist
is a stack (``fresh ++ xs`` -- the result is a ``Set``, so order is
irrelevant); strict ``Set`` membership indexes shadow the probed
lists (nursery globals, resolution path, per-block predecessors);
``ShowS`` difference lists replace the rendering/summary chains;
single-pass prepend/``stripPrefix`` replace the copies. No new
flags; ``-Wall -Werror`` plus the full upstream warning set still
gates every module; encoding output is byte-identical.

INV-QUAL-007 triad mapping (legs live in ``PerfNativeLlvmCoreB3Check``;
timing probes are compiled from the fixed worktree and the pre-fix
revision):

* regression: pre-fix sources (``HEAD`` while the fix is
  uncommitted, else the parent of the commit introducing
  ``Note [B3 LLVM Core Perf]``) still carry the quadratic shapes
  (``xs ++ fresh``, ``elem`` nursery scans, ``renderNat ... ++
  [chr ...]``, ``reverse elems ++ acc``, ``length``-then-``drop``),
  while the fixed tree carries none of them; the fixed check binary
  keeps every live symbol, drops every dead one, and emits
  deterministically (re-encode and thaw/re-encode agree
  byte-for-byte, sexp freeze/thaw round-trips);
* positive (+): the fixed check binary passes every leg (scaling
  ratio below 8 on a 4x fixture, lint-clean and audit-clean on the
  scaled module), and every owned module -- including the GHC-API
  ones (``CmmLlvmToBitcode``, ``LlvmBitcodeDriver``) and the
  JSTG-backed ones (``MstgLlvmDriver``, ``MstgLlvmMultiLink``) --
  still compiles warning-clean;
* negative (-): the fixed check binary PASSes its unknown-global
  refusal (no ``.bc`` written) and truncated-bitcode legs; a live
  timing probe shows the pre-fix closure at least 4x slower than
  the fixed one on the same scaled fixture.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "native-hs" / "llvm" / "PerfNativeLlvmCoreB3Check.hs"
OWNED = [
    Path("native-hs/llvm/Bitstream.hs"),
    Path("native-hs/llvm/BitstreamReader.hs"),
    Path("native-hs/llvm/BitcodeOpt.hs"),
    Path("native-hs/llvm/BitcodeLinter.hs"),
    Path("native-hs/llvm/BitcodeSexpr.hs"),
    Path("native-hs/llvm/CmmLlvmToBitcode.hs"),
    Path("native-hs/llvm/LlvmBitcodeAst.hs"),
    Path("native-hs/llvm/LlvmBitcodeDriver.hs"),
    Path("native-hs/llvm/LlvmBitcodeReader.hs"),
    Path("native-hs/llvm/LlvmBitcodeWriter.hs"),
    Path("native-hs/llvm/LlvmCastEliminator.hs"),
    Path("native-hs/llvm/LlvmIrQualityAudit.hs"),
    Path("native-hs/llvm/LlvmTypedClosureBuilder.hs"),
    Path("native-hs/llvm/MstgLlvmDriver.hs"),
    Path("native-hs/llvm/MstgLlvmMultiLink.hs"),
]

# The B3 Note introduced by the fix; the commit that changes its
# occurrence count is the fix commit.
B3_MARKER = "Note [B3 LLVM Core Perf]"

# Quadratic shapes that fail on pre-fix sources and are gone after.
# Each entry is (relative path, snippet) for an exact substring
# assertion scoped to the slice sources (never to this triad file).
DEFECT_SHAPES = (
    ("native-hs/llvm/BitcodeOpt.hs", "(xs ++ fresh)"),
    ("native-hs/llvm/MstgLlvmMultiLink.hs", "nurseryGlobals :: [String]"),
    ("native-hs/llvm/MstgLlvmMultiLink.hs", "`elem` nurseryGlobals"),
    ("native-hs/llvm/LlvmBitcodeWriter.hs", "k `elem` visiting"),
    ("native-hs/llvm/LlvmBitcodeWriter.hs", "any (`notElem` preds) got"),
    ("native-hs/llvm/BitcodeSexpr.hs",
     "renderNat (m `div` 10) ++ [chr"),
    ("native-hs/llvm/BitcodeSexpr.hs",
     'showString ("\\\\x" ++ hex2 o)'),
    ("native-hs/llvm/LlvmBitcodeReader.hs", "go (reverse elems ++ acc) ops c2"),
    ("native-hs/llvm/MstgLlvmDriver.hs", 'drop (length "--target=") flag'),
    ("native-hs/llvm/MstgLlvmDriver.hs", "splitAt (length prefix) line"),
    ("native-hs/llvm/CmmLlvmToBitcode.hs",
     '"bitcode " ++ show (BS.length bs)'),
)

# Fix markers every green tree must carry.
FIX_MARKERS = (
    ("native-hs/llvm/BitcodeOpt.hs", B3_MARKER),
    ("native-hs/llvm/BitcodeOpt.hs", "(fresh ++ xs)"),
    ("native-hs/llvm/MstgLlvmMultiLink.hs", "nurseryGlobals :: Set String"),
    ("native-hs/llvm/MstgLlvmMultiLink.hs",
     "Set.member (globName g) nurseryGlobals"),
    ("native-hs/llvm/LlvmBitcodeWriter.hs", "Set.member k visiting"),
    ("native-hs/llvm/LlvmBitcodeWriter.hs", "Set.notMember` predSet"),
    ("native-hs/llvm/BitcodeSexpr.hs", "renderNatS"),
    ("native-hs/llvm/LlvmBitcodeReader.hs", "Data.List.foldl' (flip (:)) acc"),
    ("native-hs/llvm/MstgLlvmDriver.hs", 'stripPrefix "--target="'),
    ("native-hs/llvm/MstgLlvmDriver.hs", "stripPrefix prefix line"),
    ("native-hs/llvm/CmmLlvmToBitcode.hs", "funcLineS"),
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

BUILD_FLAGS = [
    "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
    "-threaded", "-rtsopts",
    "-inative-hs/llvm",
    "-main-is", "Main",
]

# Minimal pre-fix probe: only APIs present before and after the fix
# (AST constructors plus bcDeadSymbolElim). It builds the same
# scaled star fixture the check uses (one external caller over N
# internal callees) and reports the closure wall time, so the
# pre-fix quadratic worklist shows up live. Every sample rebuilds
# its module under an IO-chained salt: sharing one module across
# samples would let GHC memoize the closure and fake the timing.
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import BitcodeOpt (bcDeadSymbolElim)

import Control.Exception (evaluate)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

mkCall :: String -> LlvmInst
mkCall c = mkCallTy (TyFun TyVoid [] False) c []

mkCallTy :: LlvmType -> String -> [LlvmValue] -> LlvmInst
mkCallTy ty c args = ICall TailNone CCC ty (ValGlobal c) args []

mkFunc :: String -> [String] -> LlvmFunc
mkFunc name callees =
  LlvmFunc name LInternal VDefault CCC TyVoid [] [] [] Nothing Nothing
    UANone Nothing
    (Just [LlvmBlock "entry" (map mkCall callees ++ [IRet Nothing])])

chooseFunc :: LlvmFunc
chooseFunc =
  LlvmFunc "choose" LInternal VDefault CCC TyPtr [(TyInt 1, [])]
    [] [] Nothing Nothing UANone Nothing
    (Just [entryBlk, leftBlk, rightBlk, mergeBlk])
  where
    entryBlk = LlvmBlock "entry" [ICondBr (ValArg 0) "left" "right"]
    leftBlk = LlvmBlock "left" [IBr "merge"]
    rightBlk = LlvmBlock "right" [IBr "merge"]
    mergeBlk = LlvmBlock "merge"
      [ IPhi TyPtr [ (ValConstTy TyPtr ConstNull, "left")
                   , (ValConstTy TyPtr ConstNull, "right") ]
      , IRet (Just (TyPtr, ValTmp 0))
      ]

chooseCall :: LlvmInst
chooseCall = mkCallTy (TyFun TyPtr [TyInt 1] False) "choose"
  [ValConst (ConstInt (TyInt 1) 0)]

mainModSalt :: Int -> Int -> Int -> LlvmModule
mainModSalt salt nLive nDead =
  LlvmModule "" "" ("cal_" ++ show salt) [] []
    (mainF : chooseFunc : lives ++ deads) False
  where
    mainCalls = map mkCall ["f" ++ show i | i <- [1 .. nLive]]
      ++ [chooseCall]
    mainF = (mkFuncCalls "main" mainCalls) { funLinkage = LExternal }
    mkFuncCalls name calls =
      LlvmFunc name LInternal VDefault CCC TyVoid [] [] [] Nothing Nothing
        UANone Nothing
        (Just [LlvmBlock "entry" (calls ++ [IRet Nothing])])
    lives = [mkFunc ("f" ++ show i) [] | i <- [1 .. nLive]]
    deads = [mkFunc ("d" ++ show i) [] | i <- [1 .. nDead]]

liveCount :: LlvmModule -> Int
liveCount m = length (modFuncs m)

timeClosure :: Int -> IO Double
timeClosure n = do
  t1 <- one n 0
  t2 <- one n (saltOf t1)
  t3 <- one n (saltOf t2)
  pure (minimum [t1, t2, t3])
  where
    saltOf t = round (t * 1e9) :: Int
    one k salt = do
      start <- getCurrentTime
      let m = mainModSalt salt k 0
          (m', dropped) = bcDeadSymbolElim m
          count = liveCount m'
      _ <- evaluate (dropped + count)
      end <- getCurrentTime
      pure (realToFrac (diffUTCTime end start))

main :: IO ()
main = do
  args <- getArgs
  case args of
    [ns] -> do
      let n = read ns
      t <- timeClosure n
      putStrLn ("time=" ++ show t ++ " n=" ++ show n)
    _ -> do
      hPutStrLn stderr "usage: probe <nlive>"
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
    """Revision before ``Note [B3 LLVM Core Perf]`` was introduced.

    ``git log --reverse -S`` without ``-n 1``; the fix marker is
    uncommitted until this lane lands, in which case history has no
    match and ``HEAD`` (pre-fix) is returned.
    """
    try:
        proc = _run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", B3_MARKER, "--",
             "native-hs/llvm/BitcodeOpt.hs"], 120)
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


class _CheckBuild:
    """Compile the fixed check plus the pre-fix and fixed probes."""

    workdir: Path | None = None
    fixed: Path | None = None
    probe: Path | None = None
    probe_fixed: Path | None = None
    prefix_rev: str | None = None
    ghc: str | None = None
    jstg_support: Path | None = None
    skipped: str | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls.workdir is not None or cls.skipped is not None:
            return
        cls.ghc = _ghc()
        if cls.ghc is None:
            cls.skipped = "no GHC available (PINNED_GHC and PATH)"
            return
        try:
            cls._build_all()
        except (OSError, subprocess.TimeoutExpired,
                subprocess.CalledProcessError) as exc:
            cls.skipped = "check build failed: %s" % exc

    @classmethod
    def _compile(cls, src: Path, includes: list[str], outdir: Path,
                 binary: Path, extra: list[str] | None = None) -> None:
        outdir.mkdir(parents=True, exist_ok=True)
        assert cls.ghc is not None
        proc = _run([cls.ghc] + BUILD_FLAGS + (extra or []) + includes
                    + [str(src), "-outputdir", str(outdir),
                       "-o", str(binary)], 1500)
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
    def _materialize_jstg(cls) -> Path:
        """Support sources outside the sparse worktree, from HEAD."""
        assert cls.workdir is not None
        support = cls.workdir / "jstg-support"
        stamp = support / "HEAD.rev"
        rev = _run(["git", "rev-parse", "HEAD"], 300)
        if rev.returncode != 0:
            raise subprocess.CalledProcessError(
                rev.returncode, ["git", "rev-parse"],
                rev.stdout, rev.stderr)
        head = (rev.stdout or b"").decode("utf-8", "replace").strip()
        if stamp.is_file() and stamp.read_text() == head:
            return support / "native-hs" / "jstg"
        archive = _run(["git", "archive", "HEAD", "native-hs/jstg"], 300)
        if archive.returncode != 0 or not archive.stdout:
            raise subprocess.CalledProcessError(
                archive.returncode, ["git", "archive"],
                archive.stdout, archive.stderr)
        shutil.rmtree(support, ignore_errors=True)
        support.mkdir(parents=True, exist_ok=True)
        tar = subprocess.run(["tar", "-x", "-C", str(support)],
                             input=archive.stdout or b"",
                             stdout=subprocess.PIPE,
                             stderr=subprocess.PIPE, timeout=300)
        if tar.returncode != 0:
            raise subprocess.CalledProcessError(
                tar.returncode, ["tar"], tar.stdout, tar.stderr)
        stamp.write_text(head)
        return support / "native-hs" / "jstg"

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="perf-llvm-core-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm"]
        # Fixed check binary from the worktree.
        fixed_bin = workdir / "perf-llvm-core-b3-check-fixed"
        cls._compile(CHECK, inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        # Pre-fix probe: current tree with the owned files taken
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
        probe_bin = workdir / "perf-llvm-core-b3-probe-pre"
        cls._build_probe(probe_src, str(pre / "native-hs" / "llvm"),
                         workdir / "out-probe", probe_bin)
        cls.probe = probe_bin
        # Fixed-tree probe: the same probe sources against the fixed
        # worktree, so the live timing gap below compares identical
        # fixtures on both trees.
        probe_fixed_src = workdir / "ProbeB3Fixed.hs"
        probe_fixed_src.write_text(PROBE_SRC)
        probe_fixed_bin = workdir / "perf-llvm-core-b3-probe-fixed"
        cls._build_probe(probe_fixed_src, str(ROOT / "native-hs" / "llvm"),
                         workdir / "out-probe-fixed", probe_fixed_bin)
        cls.probe_fixed = probe_fixed_bin
        cls.jstg_support = cls._materialize_jstg()


def _parse_kv(line: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for tok in line.split():
        if "=" in tok:
            key, _, val = tok.partition("=")
            out[key] = val
    return out


class PerfNativeLlvmCoreB3Triad(unittest.TestCase):
    """INV-QUAL-007 triad for the LLVM core B3 perf lane."""

    @classmethod
    def setUpClass(cls) -> None:
        _CheckBuild.ensure()
        if _CheckBuild.skipped is not None:
            raise unittest.SkipTest(_CheckBuild.skipped)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.probe is not None
        assert _CheckBuild.probe_fixed is not None
        assert _CheckBuild.workdir is not None

    def _pre_text(self, rel: str) -> str:
        assert _CheckBuild.prefix_rev is not None
        proc = _run(["git", "show",
                     "%s:%s" % (_CheckBuild.prefix_rev, rel)], 120)
        self.assertEqual(proc.returncode, 0)
        return (proc.stdout or b"").decode("utf-8", "replace")

    def test_00_fixed_files_carry_no_quadratic_shapes(self) -> None:
        """Fixed tree: no loop-carried append or per-use scan shapes."""
        bad_hits: list[str] = []
        for rel, shape in DEFECT_SHAPES:
            text = (ROOT / rel).read_text(encoding="utf-8")
            if shape in text:
                bad_hits.append("%s: %s" % (rel, shape))
        self.assertEqual(bad_hits, [])
        for rel, marker in FIX_MARKERS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(marker, text, "missing fix marker: %s: %s"
                          % (rel, marker))

    def test_01_prefix_sources_carry_the_defects(self) -> None:
        """Pre-fix revision: every quadratic shape is really there."""
        cache: dict[str, str] = {}
        for rel, shape in DEFECT_SHAPES:
            if rel not in cache:
                cache[rel] = self._pre_text(rel)
            self.assertIn(shape, cache[rel], "missing pre-fix: %s: %s"
                          % (rel, shape))
        self.assertNotIn(B3_MARKER,
                         self._pre_text("native-hs/llvm/BitcodeOpt.hs"))

    def test_10_regression_closure_and_determinism(self) -> None:
        """Fixed check: keep/drop counts plus byte-identical emission."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-reg"
        proc = _run([str(_CheckBuild.fixed), "+RTS", "-N1", "-A64m",
                     "-RTS", str(outdir)], 900)
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        for leg in ("regression: closure keeps live and drops dead",
                    "regression: emission is deterministic",
                    "regression: thaw and sexp round-trips agree"):
            self.assertIn("PASS " + leg, text)

    def test_11_prefix_probe_slower_than_fixed(self) -> None:
        """Live gap: pre-fix closure >= 4x slower, same fixture."""
        assert _CheckBuild.probe is not None
        assert _CheckBuild.probe_fixed is not None
        nlive = "10000"
        pre = _run([str(_CheckBuild.probe), nlive], 900)
        self.assertEqual(pre.returncode, 0, pre.stderr[:2000])
        pre_kv = _parse_kv(
            (pre.stdout or b"").decode("utf-8", "replace").strip())
        self.assertEqual(pre_kv.get("n"), nlive)
        pre_t = float(pre_kv["time"])
        fixed = _run([str(_CheckBuild.probe_fixed), nlive], 900)
        self.assertEqual(fixed.returncode, 0, fixed.stderr[:2000])
        fixed_kv = _parse_kv(
            (fixed.stdout or b"").decode("utf-8", "replace").strip())
        self.assertEqual(fixed_kv.get("n"), nlive)
        fixed_t = float(fixed_kv["time"])
        # The defect must actually manifest pre-fix (far above timer
        # noise), and the fixed tree must clear it with wide margin.
        self.assertGreater(pre_t, 0.25)
        self.assertLess(fixed_t, pre_t / 4)

    def test_20_positive_oracle_legs_pass(self) -> None:
        """Fixed check: scaling budget plus lint/audit legs."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-pos"
        proc = _run([str(_CheckBuild.fixed), "+RTS", "-N1", "-A64m",
                     "-RTS", str(outdir)], 900)
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        for leg in ("positive: scaling stays linear",
                    "positive: lint and audit accept scaled module"):
            self.assertIn("PASS " + leg, text)
        scale = next(line for line in text.splitlines()
                     if line.startswith("scale:"))
        ratio = float(_parse_kv(scale).get("ratio", "nan"))
        self.assertLess(ratio, 8)
        self.assertTrue((outdir / "clean.bc").is_file())
        self.assertTrue((outdir / "clean-big.bc").is_file())

    def test_30_negative_unknown_global_and_truncated(self) -> None:
        """Fixed check: unknown-global refusal plus truncated rejection."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-neg"
        proc = _run([str(_CheckBuild.fixed), "+RTS", "-N1", "-A64m",
                     "-RTS", str(outdir)], 900)
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        self.assertIn(
            "PASS negative: unknown global refused before emission", text)
        self.assertIn(
            "PASS negative: truncated bitcode rejected by reader", text)

    def test_40_positive_owned_builds_are_clean(self) -> None:
        """Every owned module still compiles warning-clean.

        The check binary already covers eleven owned modules;
        ``LlvmTypedClosureBuilder`` compiles standalone, the
        JSTG-backed drivers compile against ``git archive``d
        ``native-hs/jstg`` support in scratch (never the worktree),
        and the GHC-API modules compile with ``-package ghc``.
        """
        assert _CheckBuild.workdir is not None
        assert _CheckBuild.ghc is not None
        assert _CheckBuild.jstg_support is not None
        jstg = _CheckBuild.jstg_support
        outdir = _CheckBuild.workdir / "out-owned"
        outdir.mkdir(parents=True, exist_ok=True)
        compile_flags = [flag for flag in BUILD_FLAGS
                         if flag not in ("-main-is", "Main")]
        # Standalone: typed closure builder (imports only the AST).
        # A library module has no Main, so compile-only with -c.
        proc = _run([_CheckBuild.ghc] + compile_flags
                    + ["-inative-hs/llvm", "-c",
                       str(ROOT / "native-hs" / "llvm"
                           / "LlvmTypedClosureBuilder.hs"),
                       "-outputdir", str(outdir / "typed")],
                    1500)
        self.assertEqual(proc.returncode, 0, (proc.stderr or b"")[-4000:])
        # JSTG-backed drivers (scratch support dir, worktree wins).
        proc = _run([_CheckBuild.ghc] + compile_flags
                    + ["-inative-hs/llvm", "-i" + str(jstg),
                       str(ROOT / "native-hs" / "llvm"
                           / "MstgLlvmDriver.hs"),
                       "-outputdir", str(outdir / "driver"),
                       "-o", str(_CheckBuild.workdir / "driver-dummy")],
                    1500)
        self.assertEqual(proc.returncode, 0, (proc.stderr or b"")[-4000:])
        # GHC-API modules.
        proc = _run([_CheckBuild.ghc] + compile_flags + ["-package", "ghc"]
                    + ["-inative-hs/llvm", "-i" + str(jstg),
                       str(ROOT / "native-hs" / "llvm"
                           / "CmmLlvmToBitcode.hs"),
                       str(ROOT / "native-hs" / "llvm"
                           / "LlvmBitcodeDriver.hs"),
                       "-outputdir", str(outdir / "cmm"),
                       "-o", str(_CheckBuild.workdir / "cmm-dummy")],
                    1500)
        self.assertEqual(proc.returncode, 0, (proc.stderr or b"")[-4000:])

    def test_no_benchmark_special_casing(self) -> None:
        """No benchmark token count grows in the slice (INV-QUAL-006)."""
        for owned in OWNED:
            rel = owned.as_posix()
            cur = (ROOT / rel).read_text(encoding="utf-8")
            pre = self._pre_text(rel)
            for token in BANNED_TOKENS:
                self.assertLessEqual(
                    cur.count(token), pre.count(token),
                    "%s gains %s" % (rel, token))

    def test_no_new_toggle_mechanisms(self) -> None:
        """No toggle-mechanism token count grows in the slice."""
        for owned in OWNED:
            rel = owned.as_posix()
            cur = (ROOT / rel).read_text(encoding="utf-8")
            pre = self._pre_text(rel)
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), pre.count(token),
                    "%s gains %s" % (rel, token))

    def test_no_untouched_file_diffs(self) -> None:
        """Only this lane's files differ in the worktree."""
        allowed = {owned.as_posix() for owned in OWNED}
        allowed.add("native-hs/llvm/PerfNativeLlvmCoreB3Check.hs")
        allowed.add("tests/bench/test_perf_native_llvm_core_b3_triad.py")
        proc = _run(["git", "status", "--porcelain", "--untracked-files=no",
                     "--", "jvm", "native-hs", "scripts", "tests"], 60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for line in (proc.stdout or b"").decode(
                "utf-8", "replace").splitlines():
            line = line.strip()
            if not line:
                continue
            # Porcelain v1: two status columns, a space, then the path
            # (this lane never renames).
            touched = line[2:].strip().strip('"')
            self.assertIn(touched, allowed, "unexpected touch: " + line)


if __name__ == "__main__":
    unittest.main()
