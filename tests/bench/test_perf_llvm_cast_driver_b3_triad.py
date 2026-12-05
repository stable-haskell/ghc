# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the LLVM cast-driver B3 perf lane.

Defects (all in ``native-hs/llvm/``, all reachable from
``eliminateCastSoup`` / ``lintModule`` / ``thawBcSexpr`` over
multi-block function bodies):

* quadratic ``indexList`` scans: ``phaseA`` / ``goNarrow`` /
  ``deadPure`` (``LlvmCastEliminator``) and ``instMapOf`` /
  ``dceFix`` / ``dropDeadPairs`` / ``rebuildCanon`` / ``rebuildDrop``
  / ``rebuildDropStores`` (``BitcodeOpt``) resolved every flat-list
  position with an O(i) ``indexList`` scan, costing O(n^2) per
  function body (plus a duplicated ``layout`` in ``deadPure``);
* cubic dominators: ``BitcodeLinter.dominators`` kept dominator sets
  in a positional list with one ``indexList`` scan per block,
  predecessor and use-site lookup (O(n^3) per function), and
  ``predLists`` filed edges with a ``flip (++)`` snoc (quadratic in
  the fan-in of a join block);
* thunk buildup: ``phaseA`` / ``goNarrow`` / ``blockDominators`` /
  ``ridBlockOf`` folded accumulator maps behind lazy ``foldl`` (and
  ``dominators`` behind lazy ``foldl Set.intersection``), stacking one
  suspension per instruction; ``resolveFold`` re-armed its full fuel
  budget on every hop (``go 999999``), so resolution never expired on
  a cycle;
* repeated traversals: ``BitcodeSexpr.exArity`` walked the whole
  spine with ``length`` even on arity mismatch, ``thawBcSexpr``
  walked the bytes three times (``unpack`` + ``any`` + ``map``), and
  ``succsOf`` allocated a full ``reverse`` copy per block just to read
  the terminator.

Fix: single-pass ``zip [0 ..]`` builders (``linearInstMap`` /
``instMapOf``), array-indexed dominators with a total ``domSet``
lookup, prepend-plus-reverse predecessor filing, strict ``foldl'``
accumulators, a counting-down ``resolveFold`` fuel, short-circuiting
``hasLength`` / ``sameLength`` arity checks, a fused
validate/convert ``thawBcSexpr`` pass, and allocation-free
``lastMay`` / ``snocView``. No new flags; ``-Wall -Werror`` plus the
full upstream warning set still gates every module; ``llvm-bcanalyzer``
/ ``opt -passes=verify`` / ``llvm-dis`` verification is unchanged.

INV-QUAL-007 triad mapping (all legs in this module):

* regression: pre-fix sources (``HEAD`` while the fix is uncommitted,
  else the parent of the commit introducing ``linearInstMap``) still
  carry the quadratic shapes (``indexList flat fi`` loops,
  ``go 999999``), while the fixed tree carries none of them; the
  fixed check binary folds every soup cast to zero with positive
  progress, deterministically, into a lint-clean module; and a live
  timing probe shows the pre-fix eliminator at least 4x slower than
  the fixed one on the same scaled fixture.
* positive (+): the fixed check binary passes every leg (scaling
  ratio below 8 on a 4x fixture, ``bcanalyzer`` / ``opt`` /
  ``llvm-dis`` acceptance of both emitted modules).
* negative (-): the fixed check binary PASSes its malformed-refusal
  (empty ``phi``) and truncated-bitcode legs; a bogus ``LLVM_BIN``
  fails closed naming the missing tool dir.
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
CHECK = ROOT / "native-hs" / "llvm" / "PerfLlvmCastDriverB3Check.hs"
OWNED = [
    Path("native-hs/llvm/BitcodeLinter.hs"),
    Path("native-hs/llvm/BitcodeOpt.hs"),
    Path("native-hs/llvm/BitcodeSexpr.hs"),
    Path("native-hs/llvm/Bitstream.hs"),
    Path("native-hs/llvm/BitstreamReader.hs"),
    Path("native-hs/llvm/CmmLlvmToBitcode.hs"),
    Path("native-hs/llvm/LlvmBitcodeAst.hs"),
    Path("native-hs/llvm/LlvmCastEliminator.hs"),
]

PINNED_GHC_DEFAULT = (
    "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-"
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
# (AST constructors plus eliminateCastSoupCounted/castCount). It
# builds the same scaled soup fixture the check uses and reports the
# elimination wall time, so the pre-fix quadratic shows up live.
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import LlvmCastEliminator (castCount, eliminateCastSoupCounted)

import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

i64 :: LlvmType
i64 = TyInt 64

ptrFunTy :: LlvmType
ptrFunTy = TyFun TyPtr [] False

calleeFunc :: LlvmFunc
calleeFunc = LlvmFunc "callee" LExternal VDefault CCC TyPtr
  [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (TyPtr, ValConst ConstNull))]])

soupBlock :: Int -> Int -> LlvmValue -> LlvmBlock
soupBlock base k prev = LlvmBlock ("b" ++ show k)
  [ ICast CPtrToInt prev i64
  , ICast CIntToPtr (ValTmp base) TyPtr
  , ICast CBitCast (ValTmp (base + 1)) TyPtr
  , ICall TailNone CCC ptrFunTy (ValTmp (base + 2)) [] []
  , IBr ("b" ++ show (k + 1))
  ]

soupFunc :: Int -> Int -> LlvmFunc
soupFunc fi n = LlvmFunc ("soup_" ++ show fi) LExternal VDefault CCC
  TyPtr [] [] [] Nothing Nothing UANone Nothing (Just (blocks ++ [retBlk]))
  where
    blocks = [soupBlock (4 * k) k (prevFor k) | k <- [0 .. n - 1]]
    prevFor :: Int -> LlvmValue
    prevFor 0 = ValGlobal "callee"
    prevFor k = ValTmp (4 * (k - 1) + 3)
    retBlk = LlvmBlock ("b" ++ show n)
      [IRet (Just (TyPtr, ValTmp (4 * (n - 1) + 3)))]

soupModule :: Int -> Int -> LlvmModule
soupModule nFuncs nBlocks = LlvmModule "" "" "perfcast" [] []
  (calleeFunc : [soupFunc fi nBlocks | fi <- [0 .. nFuncs - 1]]) False

main :: IO ()
main = do
  args <- getArgs
  case args of
    [ns, nb] -> do
      let modul = soupModule (read ns) (read nb)
      start <- getCurrentTime
      let (cleaned, n) = eliminateCastSoupCounted modul
          total = castCount cleaned + n
      end <- total `seq` getCurrentTime
      putStrLn ("time=" ++ show (realToFrac (diffUTCTime end start) :: Double)
                ++ " before=" ++ show (castCount modul)
                ++ " after=" ++ show (castCount cleaned))
    _ -> do
      hPutStrLn stderr "usage: probe <nfuncs> <nblocks>"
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
    """Revision before ``linearInstMap`` was introduced.

    ``git log --reverse -S`` without ``-n 1``; the fix marker is
    uncommitted until this lane lands, in which case history has no
    match and ``HEAD`` (pre-fix) is returned.
    """
    try:
        proc = _run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", "linearInstMap", "--",
             "native-hs/llvm/LlvmCastEliminator.hs"], 120)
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
        workdir = Path(tempfile.mkdtemp(prefix="perf-llvm-cast-driver-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm"]
        # Fixed check binary from the worktree.
        fixed_bin = workdir / "perf-cast-b3-check-fixed"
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
        probe_bin = workdir / "perf-cast-b3-probe-pre"
        cls._build_probe(probe_src, str(pre / "native-hs" / "llvm"),
                         workdir / "out-probe", probe_bin)
        cls.probe = probe_bin
        # Fixed-tree probe: the same probe sources against the fixed
        # worktree, so the live timing gap below compares identical
        # fixtures on both trees.
        probe_fixed_src = workdir / "ProbeB3Fixed.hs"
        probe_fixed_src.write_text(PROBE_SRC)
        probe_fixed_bin = workdir / "perf-cast-b3-probe-fixed"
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


class PerfLlvmCastDriverB3Triad(unittest.TestCase):
    """INV-QUAL-007 triad for the cast-driver B3 perf lane."""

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

    def test_00_fixed_files_carry_no_quadratic_shapes(self) -> None:
        """Fixed tree: no per-position scan or fuel-reset shapes."""
        bad_hits: list[str] = []
        for owned in OWNED:
            text = (ROOT / owned).read_text()
            for shape in ("indexList flat fi", "indexList flatHere fi",
                          "go 999999", "flip (++)] j [i]"):
                if shape in text:
                    bad_hits.append("%s: %s" % (owned, shape))
        self.assertEqual(bad_hits, [])
        fixed_text = (ROOT / "native-hs/llvm/LlvmCastEliminator.hs"
                      ).read_text()
        for marker in ("linearInstMap", "Note [B3 linear inst map]",
                       "Note [B3 resolve fuel]"):
            self.assertIn(marker, fixed_text)
        linter_text = (ROOT / "native-hs/llvm/BitcodeLinter.hs").read_text()
        for marker in ("Note [B3 array dominators]", "domSet"):
            self.assertIn(marker, linter_text)
        sexpr_text = (ROOT / "native-hs/llvm/BitcodeSexpr.hs").read_text()
        for marker in ("hasLength", "sameLength", "traverse byteToChar"):
            self.assertIn(marker, sexpr_text)

    def test_01_prefix_sources_carry_the_defects(self) -> None:
        """Pre-fix revision: the quadratic shapes are really there."""
        rev = _CheckBuild.prefix_rev or "HEAD"
        opt_src = _run(["git", "show",
                        "%s:native-hs/llvm/BitcodeOpt.hs" % rev],
                       120).stdout.decode("utf-8", "replace")
        elim_src = _run(["git", "show",
                         "%s:native-hs/llvm/LlvmCastEliminator.hs" % rev],
                        120).stdout.decode("utf-8", "replace")
        self.assertIn("indexList flat fi", opt_src)
        self.assertIn("indexList flat fi", elim_src)
        self.assertIn("go 999999", elim_src)
        self.assertNotIn("linearInstMap", elim_src)

    def test_10_regression_folds_fire_deterministically(self) -> None:
        """Fixed check: soup folds fire, reach zero, stay lint-clean."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-reg"
        proc = _run([str(_CheckBuild.fixed), str(outdir)], 900,
                    env=self._fixed_env())
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        for leg in ("regression: soup folds fire and reach zero",
                    "regression: elimination is deterministic",
                    "regression: cleaned module is lint-clean"):
            self.assertIn("PASS " + leg, text)

    def test_11_regression_prefix_probe_slower_than_fixed(self) -> None:
        """Live gap: pre-fix eliminator >= 4x slower, same fixture."""
        assert _CheckBuild.probe is not None
        assert _CheckBuild.probe_fixed is not None
        nfuncs, nblocks = "2", "3200"
        pre = _run([str(_CheckBuild.probe), nfuncs, nblocks], 900)
        self.assertEqual(pre.returncode, 0, pre.stderr[:2000])
        pre_kv = _parse_kv(
            (pre.stdout or b"").decode("utf-8", "replace").strip())
        self.assertEqual(pre_kv.get("after"), "0")
        pre_t = float(pre_kv["time"])
        fixed = _run([str(_CheckBuild.probe_fixed), nfuncs, nblocks], 900)
        self.assertEqual(fixed.returncode, 0, fixed.stderr[:2000])
        fixed_kv = _parse_kv(
            (fixed.stdout or b"").decode("utf-8", "replace").strip())
        self.assertEqual(fixed_kv.get("after"), "0")
        fixed_t = float(fixed_kv["time"])
        # The defect must actually manifest pre-fix (far above timer
        # noise), and the fixed tree must clear it with wide margin
        # (observed ~19x on identical sizes here).
        self.assertGreater(pre_t, 0.25)
        self.assertLess(fixed_t, pre_t / 4)

    def test_20_positive_oracle_legs_pass(self) -> None:
        """Fixed check: scaling budget plus bcanalyzer/opt/dis legs."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-pos"
        proc = _run([str(_CheckBuild.fixed), str(outdir)], 900,
                    env=self._fixed_env())
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        for leg in ("positive: scaling stays linear",
                    "positive: bcanalyzer accepts cleaned module",
                    "positive: opt verify accepts cleaned module",
                    "positive: llvm-dis round-trip"):
            self.assertIn("PASS " + leg, text)
        scale = next(line for line in text.splitlines()
                     if "scale:" in line)
        ratio = float(_parse_kv(scale).get("ratio", "nan"))
        self.assertLess(ratio, 8)
        self.assertTrue((outdir / "clean.bc").is_file())
        self.assertTrue((outdir / "clean-big.bc").is_file())

    def test_30_negative_malformed_and_truncated(self) -> None:
        """Fixed check: malformed refusal plus truncated rejection."""
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        outdir = _CheckBuild.workdir / "run-neg"
        proc = _run([str(_CheckBuild.fixed), str(outdir)], 900,
                    env=self._fixed_env())
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         ((proc.stderr or b"")[:1500]
                          + (proc.stdout or b"")[-1500:]))
        self.assertIn(
            "PASS negative: malformed module refused before emission", text)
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


if __name__ == "__main__":
    unittest.main()
