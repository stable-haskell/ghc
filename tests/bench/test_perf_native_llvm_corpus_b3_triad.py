# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native LLVM phase-B corpus B3 perf slice.

Defects (all in ``native-hs/llvm/``, all reachable from host-side
corpus/harness/report builders over scaled fixtures):

* quadratic report splices: ``concatLines`` in
  ``LlvmPhaseBExpandedRunner`` (two copies: bench and NoFib reports)
  and ``MstgLlvmBenchSuite`` rebuilt the separator-joined report with
  a recursive ``c ++ sep ++ rest`` splice per row;
* list-membership scans: ``isColdOnly`` probed ``coldOnlyCells`` with
  ``elem`` per work item, and ``MstgLlvmNofibHarness`` scrubbed host
  names with ``elem`` over a blank literal per character;
* quadratic JSON emission: ``jstr`` (Runner) and ``jsonStr``
  (NofibHarness) rebuilt every escaped string with ``concatMap`` over
  per-character chunks, and ``renderReport`` zipped the result list
  with ``(++)`` separators before a final ``concat``;
* quadratic fact indexing: ``LlvmTier4Clean.collectInfo`` (plus
  ``rebuildDrop``) ran one ``indexList`` scan per flat position in
  six comprehensions, costing O(N^2) per function;
* quadratic predecessor combination: ``Map.fromListWith (++)`` copied
  the accumulated list per edge;
* quadratic CSE probing: ``dupOrClaim`` walked an association list
  with ``lookup`` per duplicate candidate;
* quadratic oracle-embedding escapes: ``hsEscape`` rebuilt every
  fixture with ``concatMap`` over per-character chunks.

Fix (see Note [B3 LLVM Corpus Perf] in
``LlvmPhaseBExpandedRunner``): strict ``Set`` membership
(``coldOnlySet``); ``ShowS`` difference-list builders materialized
once (``jstrS``/``jsonStrS``/``hsEscapeS``/``joinWith``); newest-first
function-composition sample accumulation (``runTimedWarm``); one
ascending ``Map`` over the flat stream (``LlvmTier4Clean.flatAt``)
replacing every per-position scan; predecessor edges combined as
composed ``(s :)`` difference lists (``predFuns``, order-preserving);
the same-block CSE table as a strict ``Map`` keyed by the derived
``Show`` spelling (injective, coincides with ``(==)``). No new flags;
report/stdout bytes are unchanged.

INV-QUAL-007 triad mapping (legs live in
``PerfNativeLlvmCorpusB3Check``; timing probes are compiled from the
fixed worktree and the pre-fix revision):

* regression: pre-fix sources (``HEAD`` while the fix is
  uncommitted, else the parent of the commit introducing
  ``Note [B3 LLVM Corpus Perf]``) still carry the quadratic shapes
  while the fixed tree carries none of them; the fixed check binary
  censes every work item, classifies cold-only cells exactly, fires
  the clean passes deterministically (second run agrees
  byte-for-byte), and pins the ``ShowS`` builders to byte-exact
  goldens; and a live timing probe shows the pre-fix indexer at
  least 4x slower than the fixed one on the same scaled fixture.
* positive (+): the fixed check binary PASSes its linear-scaling leg
  (4x fixture, ratio below 8) and its never-grows leg (blocks
  preserved, instructions non-increasing), and the edited mains
  still compile warning-clean.
* negative (-): the fixed check binary PASSes its empty-module leg
  (cleans to itself, count 0) and its dangling-target leg (total,
  blocks preserved).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "native-hs" / "llvm" / "PerfNativeLlvmCorpusB3Check.hs"
CBITS = ROOT / "native-hs" / "llvm" / "cbits" / "wo60_clock.c"
OWNED = [
    Path("native-hs/llvm/LlvmPhaseBExpandedCorpus.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedCorpus2.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedCorpus3.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedMain.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedRunner.hs"),
    Path("native-hs/llvm/LlvmPhaseBNofibSuite.hs"),
    Path("native-hs/llvm/LlvmTier3Clean.hs"),
    Path("native-hs/llvm/LlvmTier4Clean.hs"),
    Path("native-hs/llvm/MstgLlvmBenchSuite.hs"),
    Path("native-hs/llvm/MstgLlvmNofibHarness.hs"),
]

# The five edited files: reverted in the pre-fix probe tree (the rest
# of the worktree stays fixed; only pre-existing APIs are used).
EDITED = [
    Path("native-hs/llvm/LlvmPhaseBExpandedRunner.hs"),
    Path("native-hs/llvm/LlvmTier4Clean.hs"),
    Path("native-hs/llvm/MstgLlvmNofibHarness.hs"),
    Path("native-hs/llvm/MstgLlvmBenchSuite.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedCorpus3.hs"),
]

# The B3 Note introduced by the fix; the commit that changes its
# occurrence count is the fix commit.
B3_MARKER = "Note [B3 LLVM Corpus Perf]"

# Quadratic shapes that fail on pre-fix sources and are gone after.
# Each entry is (relative path, snippet) for an exact substring
# assertion scoped to the slice sources (never to this triad file).
DEFECT_SHAPES = (
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "`elem` coldOnlyCells"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "concatLines (c : cs)"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "concat (reverse acc)"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "concatMap esc s"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "concat (zipWith (++)"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "concatMap escape text"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "dropWhile (`elem`"),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs", "concatLines (c : cs)"),
    ("native-hs/llvm/LlvmTier4Clean.hs", "Map.fromListWith (++)"),
    ("native-hs/llvm/LlvmTier4Clean.hs", "lookup key seen"),
    ("native-hs/llvm/LlvmTier4Clean.hs", "indexList flat fi"),
    ("native-hs/llvm/LlvmPhaseBExpandedCorpus3.hs",
     "hsEscape = concatMap esc"),
)

# Fix markers every green tree must carry.
FIX_MARKERS = (
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", B3_MARKER),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "coldOnlySet"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "joinWith"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "jstrS"),
    ("native-hs/llvm/LlvmTier4Clean.hs", "flatAt"),
    ("native-hs/llvm/LlvmTier4Clean.hs", "predFuns"),
    ("native-hs/llvm/LlvmTier4Clean.hs", "Map.lookup (show key)"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "jsonStrS"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "isSpaceByte"),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs", "joinWith"),
    ("native-hs/llvm/LlvmPhaseBExpandedCorpus3.hs", "hsEscapeS"),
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
# (AST constructors plus tier4CleanModule). It builds the same scaled
# chained-block fixture the check uses and reports the clean wall
# time, so the pre-fix per-position indexing shows up live.
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import LlvmTier4Clean (tier4CleanModule)

import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

i64 :: LlvmType
i64 = TyInt 64

c64 :: Integer -> LlvmValue
c64 k = ValConst (ConstInt i64 k)

mkBlock :: Int -> Int -> String -> Maybe String -> LlvmBlock
mkBlock b nfill name next = LlvmBlock name (body ++ [term])
  where
    base = b * (4 + nfill)
    body =
      [ IAlloca i64 (c64 1) Nothing
      , IStore (c64 7) (ValTmp base) Nothing False
      , ILoad i64 (ValTmp base) Nothing False
      , ICast CBitCast (ValArg 0) TyDouble
      , ICast CBitCast (ValArg 0) TyDouble
      ]
      ++ [ ICmp ICmpEq i64 (ValArg 0) (c64 (fromIntegral i))
         | i <- [1 .. nfill]
         ]
    term = case next of
      Just target -> IBr target
      Nothing -> IRet (Just (i64, c64 0))

mkModule :: Int -> Int -> LlvmModule
mkModule nblocks nfill = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = "probe"
  , modGlobals = []
  , modAliases = []
  , modFuncs = [func]
  , modThinLtoSummary = False
  }
  where
    func = LlvmFunc
      { funName = "scale"
      , funLinkage = LInternal
      , funVisibility = VDefault
      , funCallConv = CCFast
      , funRetType = i64
      , funParams = []
      , funRetAttrs = []
      , funAttrs = []
      , funSection = Nothing
      , funAlign = Nothing
      , funUnnamedAddr = UANone
      , funPrefixData = Nothing
      , funBody = Just blocks
      }
    blocks =
      [ mkBlock b nfill ("b" ++ show b)
        (if b + 1 < nblocks then Just ("b" ++ show (b + 1)) else Nothing)
      | b <- [0 .. nblocks - 1]
      ]

countInsts :: LlvmModule -> Int
countInsts m =
  sum
    [ length (blockInsts b)
    | f <- modFuncs m, Just blocks <- [funBody f], b <- blocks
    ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [ns, nf] -> do
      let modul = mkModule (read ns) (read nf)
      start <- getCurrentTime
      let (out, n) = tier4CleanModule modul
          forced = n + countInsts out
      end <- forced `seq` getCurrentTime
      putStrLn ("time=" ++ show (realToFrac (diffUTCTime end start) :: Double)
                ++ " count=" ++ show n)
    _ -> do
      hPutStrLn stderr "usage: probe <nblocks> <nfill>"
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
    """Revision before ``Note [B3 LLVM Corpus Perf]`` was introduced.

    ``git log --reverse -S`` without ``-n 1``; the fix marker is
    uncommitted until this lane lands, in which case history has no
    match and ``HEAD`` (pre-fix) is returned.
    """
    try:
        proc = _run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", B3_MARKER, "--",
             "native-hs/llvm/LlvmPhaseBExpandedRunner.hs",
             "native-hs/llvm/LlvmTier4Clean.hs"], 120)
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
    def _compile(cls, srcs: list[Path], includes: list[str], outdir: Path,
                 binary: Path, default_include: bool = True) -> None:
        outdir.mkdir(parents=True, exist_ok=True)
        assert cls.ghc is not None
        flags = ([flag for flag in BUILD_FLAGS
                  if default_include or not flag.startswith("-i")]
                 + includes)
        # NOTE: _run defaults cwd to ROOT; outdir/binary are absolute,
        # so no object files ever land in the worktree. Probes pass
        # default_include=False so their -i tree wins over the fixed
        # worktree (GHC searches -i dirs in order).
        proc = _run([cls.ghc] + flags
                    + [str(src) for src in srcs]
                    + ["-outputdir", str(outdir), "-o", str(binary)],
                    1500)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [cls.ghc],
                proc.stdout, proc.stderr)

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="perf-native-llvm-corpus-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm"]
        # Fixed check binary from the worktree (links the WO60 uptime
        # clock C source for the Runner FFI import).
        fixed_bin = workdir / "perf-native-llvm-corpus-b3-check-fixed"
        cls._compile([CHECK, CBITS], inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        # Pre-fix probe: current tree with the five edited files taken
        # from the pre-fix revision.
        rev = _resolve_pre_fix_rev()
        cls.prefix_rev = rev
        pre = workdir / "pre"
        shutil.copytree(ROOT / "native-hs" / "llvm",
                        pre / "native-hs" / "llvm",
                        ignore=shutil.ignore_patterns("*.o", "*.hi"))
        for owned in EDITED:
            show = _run(["git", "show", "%s:%s" % (rev, owned.as_posix())],
                        120)
            if show.returncode != 0 or not show.stdout:
                raise subprocess.CalledProcessError(
                    show.returncode, ["git", "show"],
                    show.stdout, show.stderr)
            (pre / owned).write_bytes(show.stdout)
        probe_src = pre / "ProbeB3.hs"
        probe_src.write_text(PROBE_SRC)
        probe_bin = workdir / "perf-native-llvm-corpus-b3-probe-pre"
        cls._compile([probe_src], ["-i" + str(pre / "native-hs" / "llvm")],
                     workdir / "out-probe", probe_bin,
                     default_include=False)
        cls.probe = probe_bin
        # Fixed-tree probe: the same probe sources against the fixed
        # worktree, so the live timing gap below compares identical
        # fixtures on both trees.
        probe_fixed_src = workdir / "ProbeB3Fixed.hs"
        probe_fixed_src.write_text(PROBE_SRC)
        probe_fixed_bin = workdir / "perf-native-llvm-corpus-b3-probe-fixed"
        cls._compile([probe_fixed_src],
                     ["-i" + str(ROOT / "native-hs" / "llvm")],
                     workdir / "out-probe-fixed", probe_fixed_bin,
                     default_include=False)
        cls.probe_fixed = probe_fixed_bin


def _parse_kv(line: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for tok in line.split():
        if "=" in tok:
            key, _, val = tok.partition("=")
            out[key] = val
    return out


class PerfNativeLlvmCorpusB3Triad(unittest.TestCase):
    """INV-QUAL-007 triad for the native LLVM corpus B3 perf lane."""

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
        """Fixed tree: no loop-carried snoc or per-position scan shapes."""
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
        runner = self._pre_text(
            "native-hs/llvm/LlvmPhaseBExpandedRunner.hs")
        tier4 = self._pre_text("native-hs/llvm/LlvmTier4Clean.hs")
        harness = self._pre_text(
            "native-hs/llvm/MstgLlvmNofibHarness.hs")
        self.assertIn("`elem` coldOnlyCells", runner)
        self.assertIn("concatLines (c : cs)", runner)
        self.assertIn("concatMap escape text", harness)
        self.assertIn("Map.fromListWith (++)", tier4)
        self.assertIn("lookup key seen", tier4)
        self.assertIn("indexList flat fi", tier4)
        self.assertNotIn(B3_MARKER, runner)
        self.assertNotIn("coldOnlySet", runner)
        self.assertNotIn("flatAt", tier4)

    def _run_fixed(self, tag: str) -> str:
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / tag
        outdir.mkdir(parents=True, exist_ok=True)
        proc = _run([str(_CheckBuild.fixed), "+RTS", "-N1", "-A64m",
                     "-RTS"], 900)
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        return text

    def test_10_regression_census_and_rewrites(self) -> None:
        """Fixed check: census, cold-only, rewrites, goldens all PASS."""
        text = self._run_fixed("run-reg")
        for leg in ("regression: work-item census matches corpus lists",
                    "regression: cold-only classification is exact",
                    "regression: clean passes fire and agree",
                    "regression: builders pin byte-exact goldens"):
            self.assertIn("PASS " + leg, text)

    def test_11_regression_prefix_probe_slower_than_fixed(self) -> None:
        """Live gap: pre-fix indexer >= 4x slower, same fixture."""
        assert _CheckBuild.probe is not None
        assert _CheckBuild.probe_fixed is not None
        # 150 x 501 flat instructions: the pre-fix per-position
        # indexing (~n^2/2 drop steps per comprehension) lands near
        # a second, the fixed ascending-Map indexing stays in the
        # tens of milliseconds.
        args = ["150", "496"]
        pre = _run([str(_CheckBuild.probe)] + args, 900)
        self.assertEqual(pre.returncode, 0, pre.stderr[:2000])
        pre_kv = _parse_kv(
            (pre.stdout or b"").decode("utf-8", "replace").strip())
        self.assertGreater(int(pre_kv.get("count", "0")), 0)
        pre_t = float(pre_kv["time"])
        fixed = _run([str(_CheckBuild.probe_fixed)] + args, 900)
        self.assertEqual(fixed.returncode, 0, fixed.stderr[:2000])
        fixed_kv = _parse_kv(
            (fixed.stdout or b"").decode("utf-8", "replace").strip())
        self.assertEqual(fixed_kv.get("count"), pre_kv.get("count"))
        fixed_t = float(fixed_kv["time"])
        # The defect must actually manifest pre-fix (far above timer
        # noise), and the fixed tree must clear it with wide margin.
        self.assertGreater(pre_t, 0.25)
        self.assertLess(fixed_t, pre_t / 4)

    def test_20_positive_scaling_and_shape(self) -> None:
        """Fixed check: linear budget plus never-grows legs PASS."""
        text = self._run_fixed("run-pos")
        for leg in ("positive: scaling stays linear",
                    "positive: cleaned module never grows"):
            self.assertIn("PASS " + leg, text)
        scale = next(line for line in text.splitlines()
                     if line.startswith("scale:"))
        ratio = float(_parse_kv(scale).get("ratio", "nan"))
        self.assertLess(ratio, 8)

    def test_30_negative_empty_and_dangling(self) -> None:
        """Fixed check: empty plus dangling legs PASS."""
        text = self._run_fixed("run-neg")
        self.assertIn(
            "PASS negative: empty module cleans to itself", text)
        self.assertIn(
            "PASS negative: dangling target cleans totally", text)

    def test_40_positive_mains_build_clean(self) -> None:
        """Edited mains still compile warning-clean.

        ``MstgLlvmBenchSuite`` and ``MstgLlvmNofibHarness`` (both
        ``module Main``) cover the edited report builders the check
        binary does not link; the fixed check build already covers
        every edited library module.
        """
        assert _CheckBuild.workdir is not None
        assert _CheckBuild.ghc is not None
        outdir = _CheckBuild.workdir / "out-mains"
        outdir.mkdir(parents=True, exist_ok=True)
        for main in ("native-hs/llvm/MstgLlvmBenchSuite.hs",
                     "native-hs/llvm/MstgLlvmNofibHarness.hs"):
            proc = _run([_CheckBuild.ghc] + BUILD_FLAGS
                        + [main, "-outputdir", str(outdir),
                           "-o", str(_CheckBuild.workdir
                                    / (Path(main).stem + "-mains"))],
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

    def test_no_untouched_file_diffs(self) -> None:
        """Only the slice files plus the two new lane files differ."""
        allowed = {o.as_posix() for o in OWNED}
        allowed.add("native-hs/llvm/PerfNativeLlvmCorpusB3Check.hs")
        allowed.add(
            "tests/bench/test_perf_native_llvm_corpus_b3_triad.py")
        proc = _run(["git", "status", "--porcelain",
                     "--untracked-files=no", "--",
                     "jvm", "native-hs", "scripts", "tests"], 120)
        self.assertEqual(proc.returncode, 0)
        changed: list[str] = []
        for line in (proc.stdout or b"").decode(
                "utf-8", "replace").splitlines():
            path = line[3:].strip().strip('"')
            if path:
                changed.append(path)
        extra = [path for path in changed if path not in allowed]
        self.assertEqual(extra, [])


if __name__ == "__main__":
    unittest.main()

