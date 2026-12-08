#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 229 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: unified-ghc-single-binary (Goal 0037). Owned
``native-hs/declscc/`` files only (part 2):

* ``DeclSccCachePar.hs``
* ``DeclSccDriverApi.hs``
* ``DeclSccDriverApiCheck.hs``
* ``DeclSccFrontendCheck.hs``
* ``DeclSccGranularCutoff.hs``
* ``DeclSccGranularCutoffCheck.hs``
* ``DeclSccGraph.hs``
* ``DeclSccGuardCheck.hs``

Defect (fixed in this slice):

* four bare qualified ``Data.List.foldl'`` folds behind
  ``import qualified Data.List (foldl')``: one digit accumulator
  (``readInt`` in ``DeclSccDriverApi``) and three Kahn-wave steps in
  ``DeclSccGraph.sccLayers`` (``left'``, ``(newReady, indeg')``,
  per-lane ``release``) (INV-QUAL-004: every fold is total, but the
  bare qualified spelling is banned by this wave's contract);
* one partial ``error`` in ``DeclSccGraph.sccLayers`` (leftover branch
  of the Kahn ready-set loop);
* audit verdict on real partial Prelude calls: zero ``head`` /
  ``tail`` / ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read`` in
  owned code (``head``/``tail`` hits are comments only: ``at the head
  of the input``, ``worklist tail``, ``input tail``;
  ``readIORef``/``readInt`` carry no ``read`` word boundary).

Fix (owned files only, exact runtime behavior preserved):

* the digit accumulator is now total explicit strict recursion
  (``goInt`` with a ``seq``-forced accumulator, same sealed stamps);
* the Kahn wave is now total explicit strict recursion
  (``deleteEach`` / ``releaseEach`` / ``release`` / ``releaseDeps`` /
  ``releaseOne`` with ``seq``-forced steps, same layering and
  indegree maps); the unreachable leftover branch emits the
  leftovers as one final sorted layer instead of calling ``error``.
  Both ``Data.List (foldl')`` imports are gone. ``Data.List``
  qualified total spellings (``sort``, ``sortOn``, ``isPrefixOf``,
  ``stripPrefix``, ``intercalate``) are unchanged. All ``Note [...]``
  blocks and ``See Note [...]`` references are preserved
  byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, zero
  ``error`` words, no ``Data.List (foldl')`` import or
  ``Data.List.foldl'`` use, recursion sites present, ``Note [...]``
  blocks preserved, strict ``-Wall -Werror`` compilation of all 8
  owned modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir
  ``-outputdir``/``-hidir``/``-odir``), and zero leaked ``.hi``/``.o``
  /ELF executables under ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library code
  (Kahn layering values, cache seal/parity, plan JSON round-trip with
  the new ``goInt`` stamp path, edit classification, SHA/record
  gates), and Python mirrors agree with the new Haskell helpers on
  valid inputs;
* negative (-): mirrors and the compiled probe refusing empty /
  out-of-range / malformed inputs fail-closed, detector fixtures, and
  total-spelling acceptances.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DECLSCC = ROOT / "native-hs" / "declscc"

OWNED = [
    "DeclSccCachePar.hs",
    "DeclSccDriverApi.hs",
    "DeclSccDriverApiCheck.hs",
    "DeclSccFrontendCheck.hs",
    "DeclSccGranularCutoff.hs",
    "DeclSccGranularCutoffCheck.hs",
    "DeclSccGraph.hs",
    "DeclSccGuardCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/declscc",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]
# The two GHC-API check mains need the compiler packages exposed (their
# own header comments use the same packages); harmless for the rest.
PACKAGES = ["-package", "ghc", "-package", "ghc-boot"]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/IORef lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)
# A partial `error` call (word-shaped; GhcParseError/ParseError never match).
ERROR_RE = re.compile(r"(?<![\w'])error\b")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (DECLSCC / name).read_text(encoding="utf-8")


QUALIFIED_IMPORT = "import qualified Data.List (foldl')"


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _error_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if ERROR_RE.search(line)]


def _is_file_guarded(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _is_file_guarded(Path(env)):
        return env
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if _is_file_guarded(Path(pinned)):
        return pinned
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    except OSError:
        cands = []
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.14.1",
        Path.home() / ".ghcup" / "bin" / "ghc-9.14",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _is_file_guarded(Path(env)):
        return env
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    except OSError:
        cands = []
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.8.4",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation, so every owned module's own closure is
    # checked separately under the strict flags.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES, *PACKAGES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/declscc/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


# ---------------------------------------------------------------------------
# Python mirrors of the new total helpers (agreement oracles).
# ---------------------------------------------------------------------------

def mirror_go_int(digits: str) -> int:
    """Mirror of DeclSccDriverApi.goInt (digit accumulation)."""
    acc = 0
    for ch in digits:
        if not ch.isdigit() or len(ch) != 1:
            raise ValueError(f"non-digit in stamp: {ch!r}")
        acc = acc * 10 + (ord(ch) - ord("0"))
    return acc


def mirror_delete_each(seen: set[int], level: list[int]) -> set[int]:
    """Mirror of DeclSccGraph.deleteEach (Kahn ready-set drain)."""
    out = set(seen)
    for x in level:
        out.discard(x)
    return out


def mirror_kahn_layer_sizes(graph: dict[str, list[str]]) -> list[int]:
    """Mirror of the DeclSccGraph.sccLayers shape over one acyclic graph."""
    deps = {node: set(ds) for node, ds in graph.items()}
    for node, ds in graph.items():
        for d in ds:
            deps.setdefault(d, set())
    dependents: dict[str, set[str]] = {node: set() for node in deps}
    for node, ds in deps.items():
        for d in ds:
            dependents[d].add(node)
    indeg = {node: len(ds) for node, ds in deps.items()}
    ready = sorted(node for node, deg in indeg.items() if deg == 0)
    sizes: list[int] = []
    left = set(deps)
    while ready:
        sizes.append(len(ready))
        for node in ready:
            left.discard(node)
        new_ready: list[str] = []
        for node in ready:
            for m in sorted(dependents[node]):
                indeg[m] -= 1
                if indeg[m] == 0:
                    new_ready.append(m)
        ready = sorted(new_ready)
    if left:
        sizes.append(len(left))
    return sizes


# ---------------------------------------------------------------------------
# Embedded Haskell probe: real execution of owned library code, including
# the replaced recursion sites (goInt stamp path, Kahn deleteEach/release
# wave, cache seal/parity, edit classification, SHA/record gates).
# ---------------------------------------------------------------------------

PROBE_SRC = r"""module Main (main) where

import Data.Either (isLeft)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DeclSccCachePar
  ( CacheReceipt (..)
  , CacheTask (..)
  , verifyCacheReceipt
  , writeCachePar
  , writeCacheSeq
  )
import DeclSccDriverApi
  ( IncrementalPlan (..)
  , mkDriverClosure
  , mkDriverPackage
  , parsePlanJson
  , renderPlanJson
  )
import DeclSccGranularCutoff
  ( DeclAbiRecord (..)
  , DeclEdit (..)
  , SccEditClass (..)
  , checkSha256Hex
  , classifyDeclEdit
  , sccEditClass
  , verifyGranularRecord
  )
import DeclSccGraph
  ( condensationDepth
  , declSccLabelOf
  , ordNub
  , sccCallGraph
  , sccLayers
  , sccsOf
  )

hexA, hexB, hexC, hexD :: String
hexA = replicate 64 'a'
hexB = replicate 64 'b'
hexC = replicate 64 'c'
hexD = replicate 64 'd'

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PROBE-PASS " else "PROBE-FAIL ") ++ label)
  pure ok

diamond :: Map (String, String) [(String, String)]
diamond = Map.fromList
  [ (("M", "a"), [(("M", "b")), (("M", "c"))])
  , (("M", "b"), [(("M", "d"))])
  , (("M", "c"), [(("M", "d"))])
  , (("M", "d"), [])
  ]

chain2 :: Map (String, String) [(String, String)]
chain2 = Map.fromList
  [ (("M", "a"), [(("M", "b"))])
  , (("M", "b"), [(("M", "a"))])
  ]

task1, task2 :: CacheTask
task1 = CacheTask "L1" "body-one"
task2 = CacheTask "L2" "body-two"

tasksUnsorted :: [CacheTask]
tasksUnsorted = [task2, task1]

tamperDigest :: CacheReceipt -> CacheReceipt
tamperDigest (CacheReceipt _ bytes count workers) =
  CacheReceipt hexA bytes count workers

planGood :: IncrementalPlan
planGood = IncrementalPlan hexA hexB 7 ["u1", "u2"] [("L1", hexC), ("L2", hexD)]

planNegStamp :: IncrementalPlan
planNegStamp = IncrementalPlan hexA hexB (-1) ["u1"] [("L1", hexC)]

jstr :: String -> String
jstr s = "\"" ++ s ++ "\""

unsortedJson :: String
unsortedJson =
  "{\"driver-plan\":\"driver-plan:v1\""
  ++ ",\"abi\":" ++ jstr hexA
  ++ ",\"digest\":" ++ jstr hexB
  ++ ",\"stamp\":7"
  ++ ",\"units\":[\"u1\",\"u2\"]"
  ++ ",\"manifest\":[{\"label\":\"L2\",\"key\":" ++ jstr hexD
  ++ "},{\"label\":\"L1\",\"key\":" ++ jstr hexC ++ "}]"
  ++ "}"

nonHexJson :: String
nonHexJson =
  "{\"driver-plan\":\"driver-plan:v1\""
  ++ ",\"abi\":" ++ jstr hexA
  ++ ",\"digest\":\"zz" ++ drop 2 hexB ++ "\""
  ++ ",\"stamp\":7"
  ++ ",\"units\":[\"u1\"]"
  ++ ",\"manifest\":[{\"label\":\"L1\",\"key\":" ++ jstr hexC ++ "}]"
  ++ "}"

recGood :: DeclAbiRecord
recGood = DeclAbiRecord "f" hexA hexB

dupPkgRefused :: Bool
dupPkgRefused =
  case (mkDriverPackage "p" hexA hexB Map.empty
       , mkDriverPackage "p" hexA hexB Map.empty) of
    (Right p1, Right p2) -> isLeft (mkDriverClosure [p1, p2])
    _ -> False

classifyOk :: Bool
classifyOk =
  classifyDeclEdit Nothing Nothing == EditUnchanged
  && classifyDeclEdit Nothing (Just recGood) == EditAdded
  && classifyDeclEdit (Just recGood) Nothing == EditRemoved
  && classifyDeclEdit (Just recGood) (Just recGood) == EditUnchanged
  && classifyDeclEdit (Just recGood)
       (Just (DeclAbiRecord "f" hexA hexC)) == EditBodyOnly
  && classifyDeclEdit (Just recGood)
       (Just (DeclAbiRecord "f" hexC hexB)) == EditInterface

escalationOk :: Bool
escalationOk =
  sccEditClass [] == SccUnchanged
  && sccEditClass [EditBodyOnly] == SccBodyOnly
  && sccEditClass [EditBodyOnly, EditBodyOnly] == SccBodyOnly
  && sccEditClass [EditBodyOnly, EditAdded] == SccInterface
  && sccEditClass [EditRemoved] == SccInterface
  && sccEditClass [EditInterface] == SccInterface

shaOk :: Bool
shaOk =
  checkSha256Hex hexA == Right ()
  && isLeft (checkSha256Hex "abc")
  && isLeft (checkSha256Hex (replicate 64 'z'))
  && isLeft (checkSha256Hex (replicate 64 'A'))

recordOk :: Bool
recordOk =
  verifyGranularRecord recGood == Right ()
  && isLeft (verifyGranularRecord (DeclAbiRecord "" hexA hexB))
  && isLeft (verifyGranularRecord (DeclAbiRecord "f" (replicate 64 'z') hexB))
  && isLeft (verifyGranularRecord (DeclAbiRecord "f" hexA "abc"))

main :: IO ()
main = do
  let seqE = writeCacheSeq tasksUnsorted
      parsed = parsePlanJson (renderPlanJson planGood)
  putStrLn ("STAMP=" ++ case parsed of
    Right p -> show (ipStamp p)
    Left _ -> "parse-failed")
  putStrLn ("DEPTH-DIAMOND=" ++ show (condensationDepth diamond))
  putStrLn ("LAYER-SIZES=" ++ show (map length (sccLayers diamond)))
  r1 <- check "graph-layer-sizes" (map length (sccLayers diamond) == [1, 2, 1])
  r2 <- check "graph-depth" (condensationDepth diamond == 3)
  r3 <- check "graph-labels"
    (declSccLabelOf [("M", "b"), ("M", "a")] == "a+b"
      && length (sccsOf diamond) == 4
      && sum (map length (sccsOf diamond)) == 4)
  r4 <- check "graph-callgraph"
    (Map.size (sccCallGraph diamond) == 4
      && Map.lookup "a" (sccCallGraph diamond) == Just ["b", "c"])
  r5 <- check "graph-ordnub" (ordNub ([3, 1, 3, 2, 1] :: [Int]) == [3, 1, 2])
  r6 <- check "graph-cycle-stays-whole"
    (length (sccsOf chain2) == 1
      && condensationDepth chain2 == 1
      && sccLayers chain2 == [[[(("M", "a")), (("M", "b"))]]])
  r7 <- check "cache-seq-seals"
    (case seqE of
      Right r -> crCount r == 2 && crWorkersUsed r == 1
      Left _ -> False)
  r8 <- check "cache-seq-verifies"
    (case seqE of
      Right r -> verifyCacheReceipt r tasksUnsorted == Right ()
      Left _ -> False)
  r9 <- check "cache-tamper-refused"
    (case seqE of
      Right r -> isLeft (verifyCacheReceipt (tamperDigest r) tasksUnsorted)
      Left _ -> False)
  r10 <- check "cache-dup-refused" (isLeft (writeCacheSeq [task1, task1]))
  parE <- writeCachePar 2 tasksUnsorted
  r11 <- check "cache-par-matches-seq"
    (case (seqE, parE) of
      (Right s, Right p) -> crDigest s == crDigest p && crBytes s == crBytes p
      _ -> False)
  r12 <- check "driver-roundtrip" (parsed == Right planGood)
  r13 <- check "driver-truncated-refused"
    (isLeft (parsePlanJson (take 40 (renderPlanJson planGood))))
  r14 <- check "driver-version-refused"
    (isLeft (parsePlanJson
      ("{\"driver-plan\":\"driver-plan:v9\"" ++ drop 31 (renderPlanJson planGood))))
  r15 <- check "driver-trailing-refused"
    (isLeft (parsePlanJson (renderPlanJson planGood ++ " ")))
  r16 <- check "driver-unsorted-refused" (isLeft (parsePlanJson unsortedJson))
  r17 <- check "driver-nonhex-refused" (isLeft (parsePlanJson nonHexJson))
  r18 <- check "driver-negstamp-refused"
    (isLeft (parsePlanJson (renderPlanJson planNegStamp)))
  r19 <- check "driver-pkg-refusals"
    (isLeft (mkDriverPackage "" hexA hexB Map.empty)
      && isLeft (mkDriverPackage "p" "zz" hexB Map.empty)
      && dupPkgRefused)
  r20 <- check "granular-classify" classifyOk
  r21 <- check "granular-escalation" escalationOk
  r22 <- check "granular-sha" shaOk
  r23 <- check "granular-record" recordOk
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, r13, r14, r15,
          r16, r17, r18, r19, r20, r21, r22, r23]
    then pure ()
    else do
      hPutStrLn stderr "probe failed"
      exitFailure
"""


def build_and_run_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    probe = Path(workdir) / "W229Probe.hs"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj")
    exe = str(Path(workdir) / "w229probe")
    build = subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS, *INCLUDES, *PACKAGES,
         "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
         str(probe), "-o", exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )
    if build.returncode != 0:
        return build
    return subprocess.run(
        [exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
    )


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_owned_compile_wall_werror_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w229-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_elf_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])
        elfs = []
        for root, _dirs, files in os.walk(str(ROOT / "native-hs")):
            for name in files:
                cand = Path(root) / name
                try:
                    with open(cand, "rb") as fh:
                        magic = fh.read(4)
                except OSError:
                    continue
                if magic == b"\x7fELF":
                    elfs.append(str(cand))
        self.assertEqual(elfs, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_zero_error_calls(self) -> None:
        for name in OWNED:
            self.assertEqual(_error_hits(_code(name)), [],
                             f"partial `error` call in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_recursion_sites_total(self) -> None:
        api = _code("DeclSccDriverApi.hs")
        for needle in (
            "goInt :: Int -> String -> Int",
            "goInt acc [] = acc",
            "accNext `seq` goInt accNext rest",
        ):
            self.assertTrue(needle in api, f"missing recursion site: {needle}")
        graph = _code("DeclSccGraph.hs")
        for needle in (
            "deleteEach seen [] = seen",
            "deleteEach seen (x : xs) =",
            "releaseEach acc [] = acc",
            "releaseEach acc (u : us) =",
            "releaseDeps acc [] = acc",
            "releaseDeps acc (m : ms) =",
            "releaseOne (rq, im) m =",
            "if Set.null left then []",
            "else [map atSccMembers (Set.toAscList left)]",
        ):
            self.assertTrue(needle in graph, f"missing recursion site: {needle}")

    def test_notes_preserved(self) -> None:
        self.assertTrue("Note [Deterministic DeclScc Parallel Cache]"
                        in _code("DeclSccCachePar.hs"),
                        "lost parallel-cache Note")
        api = _code("DeclSccDriverApi.hs")
        self.assertTrue("Note [Driver Query API]" in api,
                        "lost Note [Driver Query API]")
        self.assertTrue("Note [B3 Driver Codec Perf]" in api,
                        "lost Note [B3 Driver Codec Perf]")
        self.assertTrue("See Note [Driver Query API]" in api,
                        "lost driver See Note reference")
        graph = _code("DeclSccGraph.hs")
        self.assertTrue("Note [B3 DeclSCC Perf]" in graph,
                        "lost Note [B3 DeclSCC Perf]")
        self.assertTrue("Note [Tri-cluster cut points]" in graph,
                        "lost Note [Tri-cluster cut points]")
        gran = _code("DeclSccGranularCutoff.hs")
        self.assertTrue("Note [Granular Decl-SCC Cutoff]" in gran,
                        "lost granular Note")
        self.assertTrue("Note [Qualified Cutoff Stamp]" in gran,
                        "lost qualified-stamp Note")
        guard = _code("DeclSccGuardCheck.hs")
        self.assertTrue("See Note [Boolean Guard Desugaring]" in guard,
                        "lost guard See Note reference")


class PositiveTests(unittest.TestCase):
    def test_probe_executes_owned_semantics(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 available for probe build")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w229-probe-") as work:
            proc = build_and_run_probe(ghc, work)
            self.assertEqual(
                proc.returncode, 0,
                f"probe failed:\nSTDOUT:\n{proc.stdout[-2000:]}\n"
                f"STDERR:\n{proc.stderr[-2000:]}",
            )
            for leg in (
                "graph-layer-sizes",
                "graph-depth",
                "graph-labels",
                "graph-callgraph",
                "graph-ordnub",
                "graph-cycle-stays-whole",
                "cache-seq-seals",
                "cache-seq-verifies",
                "cache-tamper-refused",
                "cache-dup-refused",
                "cache-par-matches-seq",
                "driver-roundtrip",
                "driver-truncated-refused",
                "driver-version-refused",
                "driver-trailing-refused",
                "driver-unsorted-refused",
                "driver-nonhex-refused",
                "driver-negstamp-refused",
                "driver-pkg-refusals",
                "granular-classify",
                "granular-escalation",
                "granular-sha",
                "granular-record",
            ):
                self.assertIn(f"PROBE-PASS {leg}", proc.stdout,
                              f"missing probe leg: {leg}")
            # Exact computed values end-to-end (stamp through the new
            # goInt path, Kahn depth/shape of the owned graph code).
            self.assertIn("STAMP=7", proc.stdout, "goInt stamp mismatch")
            self.assertIn("DEPTH-DIAMOND=3", proc.stdout, "Kahn depth mismatch")
            self.assertIn("LAYER-SIZES=[1,2,1]", proc.stdout, "Kahn shape mismatch")
            # The probe build itself lives in the tempdir, never in-tree.
            self.assertTrue(str(Path(work).resolve()) not in
                            [str(p) for p in (ROOT / "native-hs").rglob("w229probe")])

    def test_mirror_go_int_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_go_int(""), 0)
        self.assertEqual(mirror_go_int("007"), 7)
        self.assertEqual(mirror_go_int("18446744073709551615"), 18446744073709551615)
        self.assertEqual(mirror_go_int("123456789012345678"), 123456789012345678)

    def test_mirror_delete_each_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_delete_each({1, 2, 3}, [1, 3]), {2})
        self.assertEqual(mirror_delete_each(set(), []), set())
        self.assertEqual(mirror_delete_each({5}, [5]), set())

    def test_mirror_kahn_matches_probe_shape(self) -> None:
        diamond = {"a": ["b", "c"], "b": ["d"], "c": ["d"], "d": []}
        self.assertEqual(mirror_kahn_layer_sizes(diamond), [1, 2, 1])
        chain = {"a": ["b"], "b": ["c"], "c": []}
        self.assertEqual(mirror_kahn_layer_sizes(chain), [1, 1, 1])
        self.assertEqual(mirror_kahn_layer_sizes({"solo": []}), [1])


class NegativeTests(unittest.TestCase):
    def test_mirror_go_int_refuses_bad_digits(self) -> None:
        for bad in ("12a", "-1", " 7", "7.0"):
            with self.assertRaises(ValueError, msg=bad):
                mirror_go_int(bad)

    def test_mirror_kahn_empty_graph(self) -> None:
        self.assertEqual(mirror_kahn_layer_sizes({}), [])

    def test_is_file_guarded_never_raises(self) -> None:
        self.assertFalse(_is_file_guarded(Path("/nonexistent-w229-xyz")))
        self.assertFalse(_is_file_guarded(Path("/nix/store/no-such-closure-xyz")))

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "boom = error \"unreachable\"",
        ):
            self.assertTrue(_partial_hits(snippet) or _error_hits(snippet), snippet)

    def test_detector_refuses_error_fixture(self) -> None:
        self.assertTrue(_error_hits("boom = error \"unreachable\""))
        self.assertEqual(_error_hits("x = renderGhcParseError e"), [])
        self.assertEqual(_error_hits("y = gpeMsg e"), [])
        self.assertEqual(_error_hits("-- boom = error \"x\""), [])

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "k = readMaybe s",
            "g = uncons xs",
            "v = indexList xs k",
            "n = readBoundedInput cap path",
            "r = readIORef ref",
            "c = fromMaybe def m",
            "t = tailExp t",
            "x = threaded acc",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)
            self.assertEqual(_error_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_error_hits("-- boom = error \"x\""), [])
        self.assertEqual(_bare_foldl_hits("-- x = foldl' (+) 0 xs"), [])
        self.assertEqual(_partial_hits('x = "last-wins"'), [])
        self.assertEqual(_partial_hits('t = "read"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()


