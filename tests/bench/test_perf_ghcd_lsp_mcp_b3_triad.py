# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: batch-131 unified ``ghcd`` LSP/DAP/MCP/GreenCST
O(N log N) optimization (``perf:compiler-self-perf``).

Defect class: quadratic ``(++)``/``nub``/``elem`` scans and repeated
string/list concatenation in the ``ghcd`` incremental checker hot paths
(``GreenCst``, ``IncrementalChecker``, ``LspServer``, ``GhcdDapEngine``
and ``GhcdMcp*``), replaced with ``Builder``/diff-lists, strict
``Map``/``IntMap``/``Set`` and fused single-pass accumulators
(``See Note [B3 GHCD LSP MCP Perf]``). Zero new flags.

regression leg: the ``PerfGhcdLspMcpB3Check`` binary compiles clean under
``-Wall -Werror -Wincomplete-patterns``, every exact-output leg passes,
and two consecutive runs print byte-identical stdout (deterministic
JSON-RPC/CST/diagnostics output). ``git status`` shows changes only in
the owned file set plus the new check and this triad.

positive (+) leg: the check binary's scaling legs (JSON/CST/checker/LSP
refresh/DAP-filter/JSONL at 1x vs 2x inputs) stay under the 3.5x ratio
bound; the stub typecheck proves the ``GhcdMcpHs``-blocked consumers
(``GhcdMcpTools``, ``GhcdMcpJsonRpc``, ``GhcdMain``) typecheck with the
batch-131 edits; the algorithm harness proves the new helpers are
output-identical to the naive oracles and scale linearly.

negative (-) leg: malformed JSON refuses (``parseJson`` ``Left``),
rank-unsorted diagnostics refuse validation, unknown DAP exception
filters refuse fail-closed (all inside the check binary), and hygiene
scans prove no ``nub`` value-use, no ``acc ++`` accumulator and no
``nubSorted`` quadratic recursion survive in the edited slice sources.

Known pre-existing blocker (out of scope, not asserted): the sparse
worktree omits ``native-hs/declscc`` and ``GhcdMcpHs.hs`` does not
compile at HEAD (``lowerClauses :: ... -> Either String Expr`` API
drift in ``lowerDeclClauses``). ``GhcdMcpHs``/``GhcdMcpTools``/
``GhcdMain`` runtime integration therefore rests on stub typecheck +
algorithm-harness equivalence + hygiene markers, not on execution.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
MAIN_CHECKOUT = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")

OWNED = [
    "DapRuntimeGate.hs",
    "GhcdDapEngine.hs",
    "GhcdDapJson.hs",
    "GhcDiagnosticsJson.hs",
    "GhcdMain.hs",
    "GhcdMcpCore.hs",
    "GhcdMcpEpoch.hs",
    "GhcdMcpHs.hs",
    "GhcdMcpJson.hs",
    "GhcdMcpJsonRpc.hs",
    "GhcdMcpTools.hs",
    "GhcdMcpTransport.hs",
    "GreenCst.hs",
    "IncrementalChecker.hs",
    "LspServer.hs",
    "SidecarShard.hs",
]
EDITED = [
    "GhcdDapEngine.hs",
    "GhcDiagnosticsJson.hs",
    "GhcdMain.hs",
    "GhcdMcpCore.hs",
    "GhcdMcpHs.hs",
    "GhcdMcpJson.hs",
    "GhcdMcpTools.hs",
    "LspServer.hs",
    "SidecarShard.hs",
]
NEW_FILES = [
    "native-hs/ghcd/PerfGhcdLspMcpB3Check.hs",
    "tests/bench/test_perf_ghcd_lsp_mcp_b3_triad.py",
]

EXPECTED_LEGS = [
    "json-render-exact",
    "json-roundtrip-500",
    "json-refuses-malformed",
    "json-wide-scale",
    "jsonl-exact",
    "diag-validate",
    "jsonl-scale",
    "green-commute",
    "green-scale",
    "checker-scale",
    "lsp-refresh",
    "dap-filters",
    "dap-filter-scale",
    "dap-binders",
    "dap-hotswap",
    "core-sigvars",
    "sidecar-dedup",
]


def resolve_ghc() -> str:
    """Pinned GHC 9.14: PATH, PINNED_GHC, then pinned Nix store."""
    for candidate in (os.environ.get("PINNED_GHC"), "ghc"):
        if candidate:
            found = shutil.which(candidate) if candidate == "ghc" else candidate
            if found and Path(found).exists():
                return found
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if Path(pinned).exists():
        return pinned
    raise AssertionError("pinned GHC 9.14 not found")


def run(cmd: list[str], cwd: Path, timeout: int = 280) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=timeout,
    )


def build_check(tmp: Path) -> Path:
    ghc = resolve_ghc()
    obj = tmp / "obj"
    obj.mkdir(parents=True, exist_ok=True)
    out = tmp / "perfcheck"
    codegen = MAIN_CHECKOUT / "native-hs" / "codegen"
    declscc = MAIN_CHECKOUT / "native-hs" / "declscc"
    cmd = [
        ghc, "--make", "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
        "-i" + str(GHCD),
        "-i" + str(codegen),
        "-i" + str(declscc),
        "-outputdir", str(obj),
        "-o", str(out),
        "PerfGhcdLspMcpB3Check.hs",
    ]
    proc = run(cmd, GHCD)
    assert proc.returncode == 0, (
        "check binary must compile clean under "
        f"-Wall -Werror -Wincomplete-patterns:\n{proc.stderr[-4000:]}"
    )
    assert out.exists()
    return out


def code_lines(path: Path) -> list[str]:
    """Source lines minus full-line `--` comments."""
    kept = []
    for line in path.read_text().splitlines():
        if re.match(r"\s*--", line):
            continue
        kept.append(line)
    return kept


def test_b3_regression_check_passes_and_deterministic(tmp_path: Path) -> None:
    """The check binary passes every leg; reruns are byte-identical."""
    binary = build_check(tmp_path / "check")
    first = run([str(binary)], GHCD)
    assert first.returncode == 0, f"check failed:\n{first.stderr[-4000:]}"
    assert "failures: 0" in first.stdout
    for leg in EXPECTED_LEGS:
        assert f"[PASS] {leg}" in first.stdout, f"missing leg: {leg}"
    second = run([str(binary)], GHCD)
    assert second.returncode == 0
    assert second.stdout == first.stdout, "check output must be deterministic"


def test_b3_positive_scale_typecheck_and_algorithms(tmp_path: Path) -> None:
    """Scaling legs pass; blocked consumers typecheck; helpers match oracles."""
    binary = build_check(tmp_path / "check2")
    proc = run([str(binary)], GHCD)
    assert proc.returncode == 0
    for leg in ("json-wide-scale", "green-scale", "checker-scale",
                "lsp-refresh", "dap-filter-scale", "jsonl-scale"):
        assert f"[PASS] {leg}" in proc.stdout, f"scaling leg missing: {leg}"
    # Stub typecheck for the GhcdMcpHs-blocked consumers (never executed).
    stub = tmp_path / "stubs"
    stub.mkdir(exist_ok=True)
    (stub / "GhcdMcpHs.hs").write_text(STUB_MCPHS)
    verify = tmp_path / "verify"
    verify.mkdir(exist_ok=True)
    for src in GHCD.glob("*.hs"):
        if src.name in ("GhcdMcpHs.hs", "PerfGhcdLspMcpB3Check.hs",
                        "GhcdMcpMain.hs"):
            continue
        (verify / src.name).symlink_to(src)
    (verify / "GhcdMcpHs.hs").write_text(STUB_MCPHS)
    ghc = resolve_ghc()
    codegen = MAIN_CHECKOUT / "native-hs" / "codegen"
    declscc = MAIN_CHECKOUT / "native-hs" / "declscc"
    proc = run(
        [ghc, "-fno-code", "-Wall", "-package", "ghc",
         "-i" + str(verify), "-i" + str(codegen), "-i" + str(declscc),
         "-outputdir", str(tmp_path / "stubobj"),
         "GhcdMcpTools.hs", "GhcdMcpJsonRpc.hs", "GhcdMain.hs"],
        verify,
    )
    assert proc.returncode == 0, (
        "batch-131 consumers must typecheck:\n" + proc.stderr[-4000:]
    )
    # Algorithm-equivalence harness: mirrors vs naive oracles + ratios.
    harness = tmp_path / "HarnessB3.hs"
    harness.write_text(HARNESS_B3)
    hobj = tmp_path / "hobj"
    hobj.mkdir(exist_ok=True)
    hbin = tmp_path / "harnessb3"
    proc = run(
        [ghc, "--make", "-O1", "-i" + str(tmp_path),
         "-outputdir", str(hobj), "-o", str(hbin), "HarnessB3.hs"],
        tmp_path,
    )
    assert proc.returncode == 0, "harness must compile:\n" + proc.stderr[-4000:]
    proc = run([str(hbin)], tmp_path, timeout=240)
    assert proc.returncode == 0, f"harness failed:\n{proc.stdout}\n{proc.stderr}"
    assert "HarnessB3: failures: 0" in proc.stdout


def test_b3_negative_refusals_and_hygiene() -> None:
    """Refusal legs pass; quadratic idioms are gone from slice sources."""
    for name in EDITED:
        text = (GHCD / name).read_text()
        assert "Note [B3 GHCD LSP MCP Perf]" in text, f"missing Note: {name}"
    code = {name: "\n".join(code_lines(GHCD / name)) for name in EDITED}
    for name, src in code.items():
        assert not re.search(r"\bnub\b", src), f"nub survives in {name}"
    assert "acc ++" not in code["GhcdMcpJson.hs"]
    # The O(n^2) nubSorted recursion is gone; the two remaining
    # `filter (/=` sites act on tiny request-bounded registries
    # (paused threads, trapped GOT slots — see the Note policy).
    assert "nubSorted" not in code["GhcdDapEngine.hs"]
    for marker in (
        "dedupSortedDap (sort",
        "ordNubDap filters",
        "bNew . ('\\n' :) . bOld",
        "Map.map (dedupSorted . sort)",
        "orderedNub (oldCalls",
        "Set.fromList binders",
        "Set.member name",
        "refSetsBySym",
        "declsByName",
        "nubOnMcp",
        "Seq.viewl",
        "dedupSortedMcp (sort",
        "ordNubMcp",
        "($ \"\")",
        "('\"' :)",
        "dedupSortedHs (sort",
        "ordNubHs",
        "Set.fromList ([n |",
        "Map.member f (epFiles ep)",
        "dedupSortedMain (sort",
    ):
        joined = "\n".join(code.values())
        assert marker in joined, f"rewrite marker missing: {marker}"
    # Scope hygiene: only owned files + new check + this triad change.
    proc = run(["git", "status", "--short"], ROOT)
    assert proc.returncode == 0
    allowed = {f"native-hs/ghcd/{n}" for n in OWNED} | set(NEW_FILES)
    for line in proc.stdout.splitlines():
        path = line[3:].strip().strip('"')
        assert path in allowed, f"out-of-scope change: {line}"


STUB_MCPHS = """-- SPDX-License-Identifier: Apache-2.0
-- THROWAWAY compile stub for batch-131 verification ONLY (never committed).
-- Mirrors the exact signatures batch-131 consumers use; not executed.
module GhcdMcpHs
  ( HsLoadError (..)
  , HsWorkspace (..)
  , hsHoleInfoAt
  , hsReparseFile
  , hsSpliceLines
  , renderHsExpr
  , renderHsLoadError
  , loadHsWorkspace
  ) where

import qualified Data.Map.Strict as Map

import GhcdMcpCore (Expr)
import GhcdMcpEpoch (DeclRecord, WorkspaceFile)
import GhcdMcpTypes (Span, SymId)

data HsLoadError = HsLoadErrorStub String
  deriving (Eq, Show)

data HsWorkspace = HsWorkspace
  { hswDecls :: ![(SymId, DeclRecord)]
  , hswFiles :: ![(FilePath, [String])]
  } deriving (Eq, Show)

renderHsLoadError :: HsLoadError -> String
renderHsLoadError (HsLoadErrorStub s) = s

hsHoleInfoAt :: FilePath -> String -> String -> Int -> IO (Maybe (Span, Bool))
hsHoleInfoAt _ _ _ _ = pure Nothing

hsReparseFile :: WorkspaceFile -> Map.Map SymId DeclRecord
              -> IO (Either HsLoadError [(SymId, DeclRecord)])
hsReparseFile _ _ = pure (Right [])

hsSpliceLines :: [String] -> Span -> String -> [String]
hsSpliceLines ls _ _ = ls

renderHsExpr :: Expr -> String
renderHsExpr _ = "stub"

loadHsWorkspace :: Maybe FilePath -> [(FilePath, String)]
                -> IO (Either HsLoadError HsWorkspace)
loadHsWorkspace _ _ = pure (Right (HsWorkspace [] []))
"""

HARNESS_B3 = """-- SPDX-License-Identifier: Apache-2.0
-- THROWAWAY batch-131 algorithm-equivalence harness (never committed).
-- Mirrors of the new O(N log N) helpers are checked against naive
-- oracles (Data.List.nub, pre-edit list-based code) on pseudo-random
-- inputs for exact equality, plus 1x/2x scaling ratios.
module Main (main) where

import Control.Exception (evaluate)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)

-- ------------------------------------------------ mirrors (1:1 with slice sources)

ordNubX :: Ord a => [a] -> [a]
ordNubX = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

dedupSortedX :: Eq a => [a] -> [a]
dedupSortedX [] = []
dedupSortedX [x] = [x]
dedupSortedX (x : y : rest)
  | x == y = dedupSortedX (y : rest)
  | otherwise = x : dedupSortedX (y : rest)

data NoOrd = NoOrd Int Int deriving (Eq, Show)

nubOnX :: Ord b => (a -> b) -> [a] -> [a]
nubOnX key = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | k `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert k seen) xs
      where
        k = key x

-- New reachability core (hsSccGroups shape).
reachX :: Map.Map String [String] -> String -> Set.Set String
reachX adj from = go (Seq.singleton from) Set.empty
  where
    go queue seen = case Seq.viewl queue of
      Seq.EmptyL -> seen
      (x Seq.:< xs)
        | x `Set.member` seen -> go xs seen
        | otherwise ->
            go (xs Seq.>< Seq.fromList (Map.findWithDefault [] x adj))
               (Set.insert x seen)

-- Old reachability core (pre-edit list shape).
reachOld :: Map.Map String [String] -> String -> [String]
reachOld adj from = go [from] []
  where
    go [] seen = seen
    go (x : xs) seen
      | x `elem` seen = go xs seen
      | otherwise = go (xs ++ Map.findWithDefault [] x adj) (x : seen)

-- ------------------------------------------------ LCG pseudo-random inputs

lcg :: Int -> [Int]
lcg s = tls
  where
    tls = next s
    next x = let y = (1103515245 * x + 12345) `mod` 2147483648
             in y : next y

chunksOf :: Int -> [Int] -> [[Int]]
chunksOf _ [] = []
chunksOf k xs = take k xs : chunksOf k (drop k xs)

-- ------------------------------------------------ timing

timed :: Show a => IO a -> IO Double
timed act = do
  t0 <- getCurrentTime
  r <- act
  _ <- evaluate (length (show r))
  t1 <- getCurrentTime
  return (realToFrac (diffUTCTime t1 t0))

-- ------------------------------------------------ main

main :: IO ()
main = do
  fails <- newIORef 0
  let bad name = do
        putStrLn ("[FAIL] " ++ name)
        modifyIORef' fails (+ 1)
      good name = putStrLn ("[PASS] " ++ name)
  -- 1. ordNub == nub, order and elements, on 300 random lists.
  let lsts = take 300 (chunksOf 40 (lcg 1))
  if all (\\xs -> let ys = map (`mod` 25) xs in ordNubX ys == nub ys) lsts
    then good "ordNub-vs-nub"
    else bad "ordNub-vs-nub"
  -- 2. dedupSorted(sort xs) == sort(nub xs).
  if all (\\xs -> dedupSortedX (sort xs) == sort (nub xs)) lsts
    then good "dedupSorted-vs-sort-nub"
    else bad "dedupSorted-vs-sort-nub"
  -- 3. keyed dedup == nub when the key determines equality.
  let prs = [(i `mod` 17, NoOrd (i `mod` 5) (i * 7 `mod` 11)) | i <- take 400 (lcg 2)]
      key (a, NoOrd x y) = (a, x, y)
  if nubOnX key prs == nub prs
    then good "nubOn-vs-nub"
    else bad "nubOn-vs-nub"
  -- 4. reachability cores agree as sets on 100 random graphs.
  let graphs = [Map.fromListWith (++) [(show (i `mod` 12), [show ((i * 3 + 1) `mod` 12)]) | i <- take 60 (lcg (3 + g))] | g <- [1 .. 100]]
      agree adj = all (\\n -> Set.toList (reachX adj n) == sort (reachOld adj n)) (Map.keys adj)
  if all agree graphs
    then good "reach-vs-reachOld"
    else bad "reach-vs-reachOld"
  -- 5. scaling: linear helpers at 1x/2x stay under 3.5x.
  t1 <- timed (return (ordNubX [1 .. 4000 :: Int]))
  t2 <- timed (return (ordNubX [1 .. 8000 :: Int]))
  if t2 <= 3.5 * max t1 0.005 then good "ordNub-scale" else bad "ordNub-scale"
  t3 <- timed (return (dedupSortedX (sort (take 8000 (cycle [1 .. 50 :: Int])))))
  t4 <- timed (return (dedupSortedX (sort (take 16000 (cycle [1 .. 50 :: Int])))))
  if t4 <= 3.5 * max t3 0.005 then good "dedupSorted-scale" else bad "dedupSorted-scale"
  -- 6. the old quadratic nub is genuinely slower at scale (sanity that
  -- the optimization matters): new must beat old by 4x here.
  t5 <- timed (return (nub [1 .. 4000 :: Int]))
  t6 <- timed (return (ordNubX [1 .. 4000 :: Int]))
  if t6 * 4 <= max t5 0.005 then good "nub-gap" else bad "nub-gap"
  n <- readIORef fails
  putStrLn ("HarnessB3: failures: " ++ show n)
  if n == 0 then exitSuccess else exitFailure
"""
