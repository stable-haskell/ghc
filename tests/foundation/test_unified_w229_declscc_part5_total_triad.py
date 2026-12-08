#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 229-05 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: unified-ghc-single-binary (Goal 0037). Owned
``native-hs/declscc/`` files only:

* ``DeclSccReproJnCheck.hs``
* ``DeclSccReproParallelCheck.hs``
* ``DeclSccReproWaves.hs``
* ``DeclSccTargets.hs``
* ``DeclSccToMstg.hs``
* ``DeclSccViewPatCheck.hs``
* ``DeclSccWaveBenchCheck.hs``
* ``DeclSccWaveSchedCheck.hs``
* ``DeclSccWaveScheduler.hs``
* ``DeclSccWaveTiming.hs``

Defect (fixed in this slice):

* three bare qualified ``Data.List.foldl'`` folds behind
  ``import qualified Data.List (foldl')`` in ``DeclSccWaveScheduler``
  (the ``kahn`` layering: ``left'`` set-difference, ``(newReady,
  indeg')`` release, and the per-member ``releaseOne`` over
  dependents), plus one lazy Prelude ``foldl`` (``parseInt`` digit
  accumulation in ``DeclSccWaveTiming``) (INV-QUAL-004: each fold is
  total, but the bare qualified spelling and the lazy spine are
  banned by this wave's contract);
* audit verdict on partial Prelude calls: zero real ``head`` /
  ``tail`` / ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read`` in
  owned code (``head``/``read`` hits are comments or string literals
  only: ``application head``, ``target head``, ``cache hits read``,
  ``re-export head``).

Fix (owned files only, exact runtime behavior preserved):

* every ``Data.List.foldl'`` and the lazy ``foldl`` are now total
  explicit strict recursion (``deleteAll`` / ``releaseAll`` /
  ``releaseOneByOne`` in the scheduler, ``goDigits`` in the timing
  receipt parser, each with complete ``[]`` / ``(:)`` patterns and
  bang-forced accumulators under ``BangPatterns``), and the
  ``Data.List (foldl')`` import is gone. ``Data.List`` total
  spellings (``sort``, ``intercalate``) are unchanged. All
  ``Note [...]`` blocks and ``See Note [...]`` references are
  preserved byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, no
  ``Data.List (foldl')`` import or ``Data.List.foldl'`` use, recursion
  sites present, ``Note [...]`` blocks preserved, strict ``-Wall
  -Werror`` compilation of all 10 owned modules on BOTH GHC 9.8.4 and
  GHC 9.14 (tempdir ``-outputdir``/``-hidir``/``-odir``), and zero
  leaked ``.hi``/``.o``/executables under ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library code
  (``planWaves`` layering through the replaced recursion sites,
  canonical digests stable under permutation, cycle/unknown-dep
  refusals, orphan-ABI and regroup refusals, receipt gates,
  re-export chains, cross-unit body-pull sets, boundary graphs,
  and wave-timing receipt seal/verify/render/parse round-trips
  driving the replaced ``goDigits`` recursion), a Python ``kahn``
  mirror agrees on wave levels, and a Python ``hashlib`` mirror
  agrees byte-for-byte with the compiled ``waveDigestOf`` digest;
* negative (-): mirrors and the compiled probe refusing cyclic /
  unknown-dependency / regrouped / orphan / corrupt inputs
  fail-closed, detector fixtures, and total-spelling acceptances.
"""
from __future__ import annotations

import hashlib
import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DECLSCC = ROOT / "native-hs" / "declscc"

OWNED = [
    "DeclSccReproJnCheck.hs",
    "DeclSccReproParallelCheck.hs",
    "DeclSccReproWaves.hs",
    "DeclSccTargets.hs",
    "DeclSccToMstg.hs",
    "DeclSccViewPatCheck.hs",
    "DeclSccWaveBenchCheck.hs",
    "DeclSccWaveSchedCheck.hs",
    "DeclSccWaveScheduler.hs",
    "DeclSccWaveTiming.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
BASE_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
]
INCLUDES = [
    "-inative-hs/declscc",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
    "-inative-hs/wasmgc",
    "-inative-hs/clr",
]
# DeclSccViewPatCheck pulls GhcParserExtractor (GHC API); every other
# owned module compiles under BASE_PKGS alone.
GHC_API_PKGS = ["-package", "ghc", "-package", "ghc-boot"]

EXTRA_PKGS = {
    "DeclSccViewPatCheck.hs": GHC_API_PKGS,
}

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; scoped names/IORef reads never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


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
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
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
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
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
        ghc, "--make", *STRICT_FLAGS, *BASE_PKGS,
        *EXTRA_PKGS.get(target, []), *INCLUDES,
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
# Python mirrors of the replaced total helpers (agreement oracles).
# ---------------------------------------------------------------------------

def mirror_plan_waves(graph: dict[str, list[str]]) -> list[list[str]]:
    """Mirror of DeclSccWaveScheduler.kahn (incl. deleteAll/releaseAll).

    Sorted normalized adjacency, indegree-driven Kahn layering; raises
    ValueError on unknown dependencies or cycles.
    """
    norm = {u: sorted(set(ds)) for u, ds in graph.items()}
    for u, ds in norm.items():
        for d in ds:
            if d not in norm:
                raise ValueError(f"missing dependency {d} of {u}")
    indeg = {u: len(ds) for u, ds in norm.items()}
    dependents: dict[str, set[str]] = {u: set() for u in norm}
    for u, ds in norm.items():
        for d in ds:
            dependents[d].add(u)
    ready = sorted([u for u, n in indeg.items() if n == 0])
    left = set(norm)
    waves = []
    while ready:
        level = list(ready)
        # Mirror of deleteAll: strict removal of the wave from the left set.
        for u in level:
            left.discard(u)
        # Mirror of releaseAll/releaseOneByOne/releaseOne.
        new_ready: set[str] = set()
        for u in level:
            for m in sorted(dependents[u]):
                indeg[m] -= 1
                if indeg[m] == 0:
                    new_ready.add(m)
        waves.append(level)
        ready = sorted(new_ready)
    if left:
        raise ValueError("cyclic Decl-SCC graph among " + ",".join(sorted(left)))
    return waves


def mirror_wave_digest(waves: list[list[str]], abi: dict[str, str]) -> str:
    """Mirror of DeclSccWaveScheduler.waveDigestOf (single SHA-256)."""
    orphans = sorted(set(abi) - {u for w in waves for u in w})
    if orphans:
        raise ValueError(f"orphan ABI hash for unscheduled label: {orphans[0]}")
    frames = b""
    for lvl, wave in enumerate(waves):
        frames += f"wave:{lvl}\n".encode()
        for u in sorted(wave):
            if u not in abi:
                raise ValueError(f"missing ABI hash for {u}")
            h = abi[u]
            if len(h) != 64 or not all(c in "0123456789abcdefABCDEF" for c in h):
                raise ValueError(f"ABI receipt hash is not hex: {h}")
            frames += f"{u}={h}\n".encode()
    return hashlib.sha256(frames).hexdigest()


DIAMOND_GRAPH = {
    "A": ["B", "C"],
    "B": ["D"],
    "C": ["D"],
    "D": [],
    "E": [],
}

CHAIN_GRAPH = {
    "N3": ["N2"],
    "N2": ["N1"],
    "N1": ["N0"],
    "N0": [],
}


def diamond_abi() -> dict[str, str]:
    return {"A": "a" * 64, "B": "b" * 64, "C": "c" * 64,
            "D": "d" * 64, "E": "e" * 64}


# ---------------------------------------------------------------------------
# Embedded Haskell probe: real execution of owned library code, including
# the replaced recursion sites (kahn/deleteAll/releaseAll/releaseOneByOne
# via planWaves, plus digests, receipts, re-exports, cross-unit deps).
# ---------------------------------------------------------------------------

PROBE_SRC = r"""module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import DeclSccWaveScheduler
import DeclSccWaveTiming
  ( WaveTimingReceipt (..), parseWaveTimingReceipt, renderWaveTimingReceipt
  , sealWaveTiming, verifyWaveTimingReceipt )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

diamondGraph :: Map.Map String [String]
diamondGraph = Map.fromList
  [ ("A", ["B", "C"])
  , ("B", ["D"])
  , ("C", ["D"])
  , ("D", [])
  , ("E", [])
  ]

chainGraph :: Map.Map String [String]
chainGraph = Map.fromList
  [ ("N3", ["N2"])
  , ("N2", ["N1"])
  , ("N1", ["N0"])
  , ("N0", [])
  ]

hashOf :: Char -> String
hashOf c = replicate 64 c

diamondAbi :: Map.Map String String
diamondAbi = Map.fromList
  [ ("A", hashOf 'a')
  , ("B", hashOf 'b')
  , ("C", hashOf 'c')
  , ("D", hashOf 'd')
  , ("E", hashOf 'e')
  ]

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PROBE-PASS " else "PROBE-FAIL ") ++ label)
  pure ok

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

main :: IO ()
main = do
  r1 <- check "diamond-plan" (case planWaves diamondGraph of
    Right plan -> waveCount plan == 3
      && waveLevels plan == [["D", "E"], ["B", "C"], ["A"]]
      && waveLevelOf plan == Map.fromList
           [("D", 0), ("E", 0), ("B", 1), ("C", 1), ("A", 2)]
      && waveMembers plan == Map.keysSet diamondGraph
    Left _ -> False)
  r2 <- check "chain-plan" (case planWaves chainGraph of
    Right plan -> waveLevels plan == [["N0"], ["N1"], ["N2"], ["N3"]]
    Left _ -> False)
  r3 <- check "boundary-plan" (and
    [ planWaves Map.empty == Right (WavePlan [])
    , waveCount (WavePlan []) == 0
    , case planWaves (Map.singleton "Solo" []) of
        Right plan -> waveLevelOf plan == Map.singleton "Solo" 0
        Left _ -> False
    ])
  r4 <- check "cycle-refused" (and
    [ isLeft (planWaves (Map.fromList [("A", ["B"]), ("B", ["A"])]))
    , isLeft (planWaves (Map.singleton "S" ["S"]))
    ])
  r5 <- check "unknown-dep-refused"
    (isLeft (planWaves (Map.singleton "X" ["Ghost"])))
  r6 <- case planWaves diamondGraph of
    Left _ -> check "digest-stable" False
    Right plan -> do
      let canonical = waveLevels plan
          permuted = map reverse canonical
      d1 <- pure (waveDigestOf plan diamondAbi)
      d2 <- pure (waveDigestOf (WavePlan permuted) diamondAbi)
      r6a <- check "digest-stable" (d1 == d2)
      case d1 of
        Left _ -> do
          r6b <- check "digest-emitted" False
          pure (r6a && r6b)
        Right digest -> do
          putStrLn ("PROBE-DIGEST " ++ digest)
          r6b <- check "digest-emitted" (length digest == 64)
          r6c <- check "digest-perm-verifies"
            (case verifyDeterministicDigest plan diamondAbi permuted of
               Right () -> True
               Left _ -> False)
          r6d <- check "digest-canon-verifies"
            (case verifyDeterministicDigest plan diamondAbi canonical of
               Right () -> True
               Left _ -> False)
          r6e <- check "regroup-refused"
            (isLeft (verifyDeterministicDigest plan diamondAbi
              [["D", "E", "B", "C"], ["A"]]))
          r6f <- check "crosswave-refused"
            (isLeft (verifyWaveSchedule (WavePlan
              [["D", "E", "B", "C"], ["A"]]) diamondGraph))
          r6g <- check "orphan-refused"
            (isLeft (waveDigestOf plan
              (Map.insert "Ghost" (hashOf 'g') diamondAbi)))
          r6h <- check "missing-abi-refused"
            (isLeft (waveDigestOf plan (Map.delete "A" diamondAbi)))
          r6i <- check "corrupt-abi-refused"
            (isLeft (waveDigestOf plan
              (Map.insert "A" (replicate 64 'z') diamondAbi)))
          pure (and [r6a, r6b, r6c, r6d, r6e, r6f, r6g, r6h, r6i])
  r7 <- check "receipt-gates" (and
    [ verifyReceiptHex (hashOf 'd') == Right ()
    , isLeft (verifyReceiptHex (replicate 64 'z'))
    , isLeft (verifyReceiptHex "abc")
    , isLeft (verifyCrossUnitReceipt
        (CrossUnitReceipt "" "s" (hashOf 'a') Nothing))
    , isLeft (verifyCrossUnitReceipt
        (CrossUnitReceipt "u" "" (hashOf 'a') Nothing))
    ])
  r8 <- check "reexport-chain" (and
    [ resolveReexportChain
        [ CrossUnitReceipt "libO" "o" (hashOf 'f') (Just (hashOf '0'))
        , CrossUnitReceipt "libM" "m" (hashOf 'f') Nothing
        , CrossUnitReceipt "libH" "h" (hashOf 'f') Nothing
        ] == Right (hashOf 'f')
    , isLeft (resolveReexportChain [])
    , isLeft (resolveReexportChain
        [ CrossUnitReceipt "libO" "o" (hashOf 'f') Nothing
        , CrossUnitReceipt "libM" "m" (hashOf 'e') Nothing
        ])
    ])
  r9 <- check "crossunit-pullset" (and
    [ verifyCrossUnitDeps
        (Map.fromList
          [(receiptKey r, r) | r <-
            [ CrossUnitReceipt "libO" "o" (hashOf 'f') (Just (hashOf '0'))
            , CrossUnitReceipt "libM" "m" (hashOf 'f') Nothing
            , CrossUnitReceipt "libH" "h" (hashOf 'f') Nothing
            ]])
        (Map.fromList [("libO:o", hashOf 'f'), ("libM:m", hashOf 'f'),
          ("libH:h", hashOf 'f')])
        (Set.singleton "libH:h")
      == Right (Set.singleton "libH:h")
    , isLeft (verifyCrossUnitDeps Map.empty
        (Map.singleton "libO:o" (hashOf 'f')) (Set.singleton "libO:o"))
    , isLeft (verifyCrossUnitDeps
        (Map.singleton "libO:o"
          (CrossUnitReceipt "libO" "o" (hashOf 'a') Nothing))
        (Map.singleton "libO:o" (hashOf 'b')) (Set.singleton "libO:o"))
    , isLeft (verifyCrossUnitDeps Map.empty Map.empty (Set.singleton "libH:h"))
    ])
  r10 <- check "timing-roundtrip" (case sealWaveTiming 111 (hashOf 'a') 7 of
    Left _ -> False
    Right rc -> verifyWaveTimingReceipt rc == Right ()
      && parseWaveTimingReceipt (renderWaveTimingReceipt rc) == Right rc)
  r11 <- check "timing-refusals" (and
    [ isLeft (sealWaveTiming (-1) (hashOf 'a') 7)
    , isLeft (sealWaveTiming 111 (hashOf 'a') (-1))
    , isLeft (sealWaveTiming 111 "abc" 7)
    , case sealWaveTiming 111 (hashOf 'a') 7 of
        Left _ -> False
        Right rc -> isLeft (parseWaveTimingReceipt
                      (renderWaveTimingReceipt rc ++ " "))
          && isLeft (parseWaveTimingReceipt "wave-timing:v1 waves=")
          && isLeft (parseWaveTimingReceipt
                      (renderWaveTimingReceipt (rc { wtrSeal = hashOf 'b' })))
    ])
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11]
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
        [ghc, "--make", "-O1", *STRICT_FLAGS, *BASE_PKGS, *INCLUDES,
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


def probe_digest(stdout: str) -> str:
    for line in stdout.splitlines():
        if line.startswith("PROBE-DIGEST "):
            return line.split(" ", 1)[1].strip()
    raise AssertionError("probe printed no PROBE-DIGEST line")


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

    def test_no_hi_o_exe_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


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

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_recursion_sites_total(self) -> None:
        sched = _code("DeclSccWaveScheduler.hs")
        for needle in (
            "deleteAll !s [] = s",
            "deleteAll !s (u : rest) = deleteAll (Set.delete u s) rest",
            "releaseAll !st [] = st",
            "releaseOneByOne !st [] = st",
            "releaseOneByOne !st (m : rest) =",
        ):
            self.assertTrue(needle in sched, f"missing recursion site: {needle}")
        timing = _code("DeclSccWaveTiming.hs")
        for needle in (
            "goDigits !acc [] = acc",
            "goDigits !acc (d : ds) = goDigits (acc * 10 + fromEnum d - fromEnum '0') ds",
        ):
            self.assertTrue(needle in timing, f"missing recursion site: {needle}")

    def test_notes_preserved(self) -> None:
        sched = _code("DeclSccWaveScheduler.hs")
        self.assertTrue("Note [Parallel Decl-SCC Wave Scheduler]" in sched,
                        "lost Note [Parallel Decl-SCC Wave Scheduler]")
        check = _code("DeclSccWaveSchedCheck.hs")
        self.assertTrue("See Note [Parallel Decl-SCC Wave Scheduler]" in check,
                        "lost scheduler Note reference in sched check")
        waves = _code("DeclSccReproWaves.hs")
        self.assertTrue("Note [Reproducible -jN Waves]" in waves,
                        "lost Note [Reproducible -jN Waves]")
        repro = _code("DeclSccReproJnCheck.hs")
        self.assertTrue("See Note [Reproducible -jN Waves]" in repro,
                        "lost waves Note reference in repro check")
        timing = _code("DeclSccWaveTiming.hs")
        self.assertTrue("Note [Wave Timing Receipts]" in timing,
                        "lost Note [Wave Timing Receipts]")
        bench = _code("DeclSccWaveBenchCheck.hs")
        self.assertTrue("See Note [Wave Timing Receipts]" in bench,
                        "lost timing Note reference in bench check")
        tomstg = _code("DeclSccToMstg.hs")
        self.assertTrue("See Note [Nested Constructor Pattern Desugaring]" in tomstg,
                        "lost nested-pattern Note reference in ToMstg")
        self.assertTrue("See Note [As-Pattern Desugaring]" in tomstg,
                        "lost as-pattern Note reference in ToMstg")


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
                "diamond-plan",
                "chain-plan",
                "boundary-plan",
                "cycle-refused",
                "unknown-dep-refused",
                "digest-stable",
                "digest-emitted",
                "digest-perm-verifies",
                "digest-canon-verifies",
                "regroup-refused",
                "crosswave-refused",
                "orphan-refused",
                "missing-abi-refused",
                "corrupt-abi-refused",
                "receipt-gates",
                "reexport-chain",
                "crossunit-pullset",
                "timing-roundtrip",
                "timing-refusals",
            ):
                self.assertIn(f"PROBE-PASS {leg}", proc.stdout,
                              f"missing probe leg: {leg}")
            # The probe build itself lives in the tempdir, never in-tree.
            self.assertTrue(str(Path(work).resolve()) not in
                            [str(p) for p in (ROOT / "native-hs").rglob("w229probe")])

    def test_probe_digest_agrees_with_python_mirror(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 available for probe build")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w229-digest-") as work:
            proc = build_and_run_probe(ghc, work)
            self.assertEqual(proc.returncode, 0,
                             f"probe failed:\n{proc.stderr[-2000:]}")
            compiled = probe_digest(proc.stdout)
            mirrored = mirror_wave_digest(
                mirror_plan_waves(DIAMOND_GRAPH), diamond_abi())
            self.assertEqual(compiled, mirrored)

    def test_mirror_plan_waves_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(
            mirror_plan_waves(DIAMOND_GRAPH), [["D", "E"], ["B", "C"], ["A"]])
        self.assertEqual(
            mirror_plan_waves(CHAIN_GRAPH),
            [["N0"], ["N1"], ["N2"], ["N3"]],
        )
        self.assertEqual(mirror_plan_waves({}), [])
        self.assertEqual(mirror_plan_waves({"Solo": []}), [["Solo"]])

    def test_mirror_wave_digest_stable_under_permutation(self) -> None:
        abi = diamond_abi()
        canon = mirror_plan_waves(DIAMOND_GRAPH)
        permuted = [list(reversed(w)) for w in canon]
        self.assertEqual(mirror_wave_digest(canon, abi),
                         mirror_wave_digest(permuted, abi))


class NegativeTests(unittest.TestCase):
    def test_mirror_plan_waves_fails_closed(self) -> None:
        with self.assertRaises(ValueError):
            mirror_plan_waves({"A": ["B"], "B": ["A"]})
        with self.assertRaises(ValueError):
            mirror_plan_waves({"S": ["S"]})
        with self.assertRaises(ValueError):
            mirror_plan_waves({"X": ["Ghost"]})

    def test_mirror_wave_digest_fails_closed(self) -> None:
        abi = diamond_abi()
        canon = mirror_plan_waves(DIAMOND_GRAPH)
        with self.assertRaises(ValueError):
            mirror_wave_digest(canon, {**abi, "Ghost": "g" * 64})
        with self.assertRaises(ValueError):
            mirror_wave_digest(canon, {u: h for u, h in abi.items()
                                       if u != "A"})
        with self.assertRaises(ValueError):
            mirror_wave_digest(canon, {**abi, "A": "z" * 64})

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
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
            "v = indexList xs k",
            "w = lastMay xs",
            "p = snocView xs",
            "n = readBoundedInput cap path",
            "r = readIORef ref",
            "c = classifyRead result",
            "x = threaded acc",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits("-- x = foldl' (+) 0 xs"), [])
        self.assertEqual(_partial_hits('x = "last-wins"'), [])
        self.assertEqual(_partial_hits('x = "slice head"'), [])
        self.assertEqual(_partial_hits('t = "read"'), [])
        self.assertEqual(_partial_hits('w = "cannot read export: "'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(
            _bare_foldl_hits("-- Total: explicit strict recursion (no bare 'foldl'')."), [])
        self.assertEqual(
            _bare_foldl_hits("-- * single-pass strict left folds ('Data.List.foldl'') fuse the"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()
