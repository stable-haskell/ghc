#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot 02 (Goal 0005 / INV-QUAL-004): GHC.Driver.Backend.* + Core/CAS SemHash + JvmRtsAbi strict totality triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality audit
of ten ``native-hs/mstg/`` modules:

* ``GHC.Driver.Backend`` + the five legs (``CLR``, ``JVM``, ``LLVM``,
  ``NCG``, ``WasmGC``),
* ``GHC.Core.Cas.SemHash``,
* ``CoreSemCache``,
* ``GhcJvmUmbrella``,
* ``JvmRtsAbi``.

* regression: the exact failing-first defects found by this audit --
  bare whole-pattern ``_ ->`` catch-alls (``CoreSemCache`` carried 15:
  the ``JVal`` fallthroughs in ``decodeEntryJSON``/``decodeSymbolsJSON``,
  the ``reqStr``/``reqInt``/``reqWord64``/``reqBool``/``reqInts``/
  ``reqMaybeInt`` ``Just _`` fallthroughs, the ``reads`` ``[(n, "")]``
  fallthroughs, the ``\\u`` truncated/escape fallthroughs, and the
  object/array separator fallthroughs) plus the ``JvmRtsAbi``
  ``stripBLabel`` fallthrough -- every one now enumerates its
  constructors per-head (``JStr``/``JNum``/``JBool``/``JNull``/``JArr``/
  ``JObj``, ``[]``/``[_]``/``[_,_]``/``[_,_,_]``/4+-element windows,
  ``[]``/singleton/``(_ : _ : _)`` ``reads`` shapes) with GHC
  ``-Wincomplete-uni-patterns`` verifying coverage; plus a static scan
  proving zero partial-Prelude calls (``head``, ``tail``, ``init``,
  ``last``, ``fromJust``, ``!!``, bare ``read``, ``maximum``,
  ``minimum``, ``undefined``), zero lazy ``foldl`` and zero bare
  (unqualified) ``foldl'`` -- the suite uses ``BS.foldl'`` and explicit
  strict tail recursion instead, since GHC 9.8.4 ``Prelude`` does not
  export ``foldl'`` -- zero ``catch``, and zero lone-``_``
  whole-pattern catch-alls in any owned file. The scanner meta-check
  proves the scan is not vacuous by flagging a synthetic bad snippet
  carrying every forbidden token. Named fallthroughs (``other``,
  ``_other``) survive only where the scrutinee domain is unbounded
  (``String`` mnemonics/targets, ``Char`` escapes, byte-list windows)
  or the whole value is forwarded to another total classifier; they
  never discard a finite sum-type decision. Deliberately retained and
  documented: ``Control.Exception`` ``try``/``SomeException`` appears
  only in the three best-effort disk functions of ``CoreSemCache``
  (``writeEntryDisk``, ``readEntryDisk``, ``renameFilePath``) and every
  ``Left`` maps to an explicit failure value (``()``/``Nothing``/``[]``),
  never to a silent success.
* positive (+): valid boundary and real-corpus inputs across the audited
  paths -- backend registry rendering/parsing/target resolution, flag
  refusals, semantic-hash determinism/sensitivity/batching/dedup,
  hash parse round-trips, cache insert/lookup/stats, JSON round-trips,
  umbrella probes/partition/audit, RTS ABI parsing/ownership/worker
  classification -- evaluated by a strict probe binary built with the
  same flags.
* negative (-): malformed inputs fail closed deterministically --
  unknown backends/targets/flags spellings, unknown RTS ABIs/roles,
  bridge-runtime leaks, bad worker names/descriptors, headerless and
  NUL-corrupt corpus sources, malformed hash hex, corrupt JSON disks --
  every one observed as a ``Left`` / ``Nothing`` / ``False`` refusal
  through the same probe binary (never a crash or silent
  miscompilation).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
GHCD = ROOT / "native-hs" / "ghcd"

# (Module name, source path relative to ROOT) for every owned file.
OWNED_MODULES = [
    ("GHC.Driver.Backend", "native-hs/mstg/GHC/Driver/Backend.hs"),
    ("GHC.Driver.Backend.CLR", "native-hs/mstg/GHC/Driver/Backend/CLR.hs"),
    ("GHC.Driver.Backend.JVM", "native-hs/mstg/GHC/Driver/Backend/JVM.hs"),
    ("GHC.Driver.Backend.LLVM", "native-hs/mstg/GHC/Driver/Backend/LLVM.hs"),
    ("GHC.Driver.Backend.NCG", "native-hs/mstg/GHC/Driver/Backend/NCG.hs"),
    ("GHC.Driver.Backend.WasmGC", "native-hs/mstg/GHC/Driver/Backend/WasmGC.hs"),
    ("GHC.Core.Cas.SemHash", "native-hs/mstg/GHC/Core/Cas/SemHash.hs"),
    ("CoreSemCache", "native-hs/mstg/CoreSemCache.hs"),
    ("GhcJvmUmbrella", "native-hs/mstg/GhcJvmUmbrella.hs"),
    ("JvmRtsAbi", "native-hs/mstg/JvmRtsAbi.hs"),
]

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

GHC_VERSIONS = ("9.8.4", "9.14.1")

INCLUDE_FLAGS = ["-inative-hs/mstg", "-inative-hs/ghcd"]
PACKAGE_FLAGS = [
    "-hide-all-packages",
    "-package",
    "base",
    "-package",
    "bytestring",
    "-package",
    "containers",
    "-package",
    "directory",
    "-package",
    "filepath",
]

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "1873cb2ac644d0975e462384406f8422903624cf"

FORBIDDEN_TOKENS = [
    "head",
    "tail",
    "init",
    "last",
    "fromJust",
    "maximum",
    "minimum",
    "undefined",
    "read",
    "foldl",
    "catch",
]

_TOKEN_RES = {
    tok: re.compile(r"(?<![A-Za-z0-9_.'])" + re.escape(tok) + r"(?![A-Za-z0-9_'])")
    for tok in FORBIDDEN_TOKENS
}
# Bare (unqualified) foldl': qualified BS.foldl' is the tolerated strict
# form, and GHC 9.8.4 Prelude has no foldl' at all, so an unqualified use
# breaks the 9.8.4 leg outright.
_FOLDLP_RE = re.compile(r"(?<![A-Za-z0-9_.'])foldl'(?![A-Za-z0-9_])")
_BANG_RE = re.compile(r"!!")
# A lone wildcard as the whole pattern of a case alternative is an unsafe
# catch-all on the matched sum type (constructor-field wildcards such as
# ``SLabel _ ->`` and ``Left _ ->`` name their constructor and are fine).
_WILD_RE = re.compile(r"(^\s*_\s*->|[;{]\s*_\s*->|\bof\s+_\s*->)")
_STRING_RE = re.compile(r'"(?:[^"\\]|\\.)*"')
# SomeException is confined to the three best-effort disk functions of
# CoreSemCache (fail-closed try); it must not appear anywhere else.
_SOMEEXC_RE = re.compile(r"(?<![A-Za-z0-9_.'])SomeException(?![A-Za-z0-9_])")

PROBE_HS = """\
module Main (main) where

import qualified CoreSemCache as C
import qualified Data.ByteString as B
import Data.Either (isLeft)
import Data.List (isInfixOf, isSuffixOf)
import qualified GHC.Core.Cas.SemHash as S
import qualified GHC.Driver.Backend as Backend
import GHC.Driver.Backend
  ( UnifiedBackend (..)
  )
import qualified GhcJvmUmbrella as U
import qualified JvmRtsAbi as R
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

srcA :: String
srcA = "module A where\\nfoo = 1\\n"

srcB :: String
srcB = "module B where\\nimport A\\nbar = 2\\n"

semA :: Either S.CorpusError S.HashHex
semA = S.hSemOfSource "A.hs" srcA

mkEntry :: C.SemSummaryEntry
mkEntry =
  C.SemSummaryEntry
    C.zeroHash256
    0
    (C.SemOptFacts 1 True [] [] Nothing 8)
    (B.pack [1, 2, 3])
    Nothing
    [C.PropertyReceipt "prop" 42 100 True]

mkEntryLinked :: C.SemSummaryEntry
mkEntryLinked =
  C.SemSummaryEntry
    C.zeroHash256
    1
    (C.SemOptFacts 2 False [0] [1] (Just 7) 16)
    (B.pack [9, 9])
    (Just C.zeroHash256)
    []

mkSym :: C.SymbolEntry
mkSym = C.SymbolEntry 7 "u" "M" "occ" "ns" "F.hs" 1 2 3 4 C.zeroHash256 0

bePos :: [(String, Bool)]
bePos =
  [ ("be-five", length Backend.allBackends == 5)
  , ("be-render", Backend.renderRegistry == "clr,jvm,llvm,ncg,wasmgc")
  , ( "be-parse"
    , Backend.parseBackend "clr" == Right BackendCLR
        && Backend.parseBackend "jvm" == Right BackendJVM
        && Backend.parseBackend "llvm" == Right BackendLLVM
        && Backend.parseBackend "ncg" == Right BackendNCG
        && Backend.parseBackend "wasmgc" == Right BackendWasmGC
    )
  , ( "be-target"
    , Backend.resolveBackendForTarget "jvm25" == Right BackendJVM
        && Backend.resolveBackendForTarget "clr10" == Right BackendCLR
        && Backend.resolveBackendForTarget "wasmgc" == Right BackendWasmGC
        && Backend.resolveBackendForTarget "llvm-phaseB" == Right BackendLLVM
        && Backend.resolveBackendForTarget "aarch64-apple-darwin"
          == Right BackendNCG
    )
  , ("be-select", Backend.selectBackend "llvm" == Right BackendLLVM)
  , ( "be-triple"
    , Backend.backendTriple BackendJVM == "jvm-unknown-java25"
        && Backend.backendTriple BackendCLR == "clr-unknown-net10"
        && Backend.backendTriple BackendLLVM == "llvm-bitcode"
        && Backend.backendTriple BackendNCG == "aarch64-apple-darwin"
        && Backend.backendTriple BackendWasmGC == "wasm32-wasi-wasmgc"
    )
  , ( "be-managed"
    , Backend.backendManaged BackendCLR
        && Backend.backendManaged BackendJVM
        && Backend.backendManaged BackendWasmGC
        && not (Backend.backendManaged BackendLLVM)
        && not (Backend.backendManaged BackendNCG)
    )
  , ("be-nosub", all (not . Backend.backendEmitsSubprocess) Backend.allBackends)
  , ( "be-prof"
    , case Backend.backendRefusesFlag BackendNCG "-prof" of
        Just _ -> True
        Nothing -> False
    )
  , ( "be-stop"
    , case Backend.backendRefusesFlag BackendJVM "-C" of
        Just _ ->
          Backend.backendRefusesFlag BackendNCG "-C" == Nothing
            && Backend.backendRefusesFlag BackendLLVM "-S" == Nothing
        Nothing -> False
    )
  , ("be-benign", Backend.backendRefusesFlag BackendJVM "-O2" == Nothing)
  , ("be-desc", all (not . null . Backend.backendDescription) Backend.allBackends)
  , ( "be-name-roundtrip"
    , all (\\b -> Backend.parseBackend (Backend.backendName b) == Right b)
        Backend.allBackends
    )
  ]

semPos :: [(String, Bool)]
semPos =
  [ ("sem-basic", case semA of Right _ -> True; Left _ -> False)
  , ("sem-deterministic", semA == S.hSemOfSource "A.hs" srcA)
  , ( "sem-sensitive"
    , case (semA, S.hSemOfSource "A.hs" "module A where\\nfoo = 2\\n") of
        (Right h1, Right h2) -> h1 /= h2
        _ -> False
    )
  , ( "sem-batch"
    , S.hSemOfSources [("A.hs", srcA), ("B.hs", srcB)]
        == Right [("A.hs", hA), ("B.hs", hB)]
    )
  , ("sem-nub", case semA of Right h -> S.nubHashHex [h, h] == [h]; Left _ -> False)
  , ( "sem-render"
    , case semA of
        Right h -> S.renderHashHexLines [h] == S.hashHexText h ++ "\\n"
        Left _ -> False
    )
  , ( "sem-parse-roundtrip"
    , case semA of
        Right h -> S.parseHashHex (S.hashHexText h) == Just h
        Left _ -> False
    )
  , ("sem-abitag", S.abiTag == "mstg-3.0/cas-boot207/v1")
  , ("sem-fnv", S.fnv1a64Hex "x" == S.fnv1a64Hex "x")
  , ( "sem-mstg"
    , case semA of
        Right h ->
          S.hMstgOf [("A", h)] h == S.hMstgOf [("A", h)] h
            && length (S.hashHexText (S.hMstgOf [("A", h)] h)) == 16
        Left _ -> False
    )
  ]
  where
    hA = case S.hSemOfSource "A.hs" srcA of Right h -> h; Left _ -> S.fnv1a64Hex ""
    hB = case S.hSemOfSource "B.hs" srcB of Right h -> h; Left _ -> S.fnv1a64Hex ""

cachePos :: [(String, Bool)]
cachePos =
  [ ("cache-zerohex", C.hash256Hex C.zeroHash256 == replicate 64 '0')
  , ( "cache-hex-roundtrip"
    , C.hash256FromHex (C.hash256Hex C.zeroHash256) == Right C.zeroHash256
    )
  , ( "cache-bytes-roundtrip"
    , C.hash256FromBytes (C.hash256Bytes C.zeroHash256) == Right C.zeroHash256
    )
  , ("cache-costcenter", C.costCenterIdFor C.zeroHash256 0 /= 0)
  , ( "cache-paths"
    , "sem" `isInfixOf` C.semEntryPath "/c" C.zeroHash256 0
        && ".json" `isSuffixOf` C.semEntryPath "/c" C.zeroHash256 0
        && ".sym.json" `isSuffixOf` C.semSymPath "/c" C.zeroHash256 0
    )
  , ( "cache-entry-roundtrip"
    , C.decodeEntryJSON (C.encodeEntryJSON mkEntryLinked) == Right mkEntryLinked
    )
  , ( "cache-symbols-roundtrip"
    , C.decodeSymbolsJSON (C.encodeSymbolsJSON [mkSym]) == Right [mkSym]
    )
  ]

cacheIOPos :: IO [(String, Bool)]
cacheIOPos = do
  c <- C.newCoreSemCache Nothing 16 1024
  C.insertSemCache c mkEntry [mkSym]
  got <- C.lookupSemCache c C.zeroHash256 0
  syms <- C.lookupSemSymbols c C.zeroHash256 0
  missing <- C.lookupSemCache c C.zeroHash256 1
  (nE, _, hits, misses) <- C.cacheStats c
  return
    [ ("cache-insert-lookup", got == Just mkEntry)
    , ("cache-symbols-lookup", syms == Just [mkSym])
    , ("cache-miss", missing == Nothing)
    , ("cache-stats", nE == 1 && hits == 1 && misses == 1)
    ]

umbPos :: [(String, Bool)]
umbPos =
  [ ("umb-pure-name", U.umbrellaPureNameBase == "splice")
  , ("umb-magic-len", U.umbrellaPkgMagicLength == 8)
  , ("umb-version", U.umbrellaPkgVersion == 1)
  , ("umb-header", U.umbrellaHeaderSize == 128)
  , ("umb-doc-name", U.umbrellaDocName "module A where\\n" == "A")
  , ("umb-chunks", U.umbrellaChunkCount "module A where\\nfoo = 1\\n" > 0)
  ]
    ++ graphPos

graphPos :: [(String, Bool)]
graphPos =
  case (S.parseCorpusModule "A.hs" srcA, S.parseCorpusModule "B.hs" srcB) of
    (Right a, Right b) ->
      let g = U.umbrellaBuildGraph [("A.hs", a), ("B.hs", b)]
          sccs = U.umbrellaSccs g
          layers = U.umbrellaLayers g
          (_, s2, l2) = U.umbrellaPartition [("A.hs", a), ("B.hs", b)]
          audit = U.umbrellaAudit g sccs layers []
       in [ ("umb-sccs", length sccs == 2)
          , ("umb-layers", not (null layers))
          , ("umb-layers-valid", U.umbrellaLayersValid g layers)
          , ("umb-partition", s2 == sccs && l2 == layers)
          , ( "umb-audit"
            , U.baLayersValid audit
                && U.baSccCount audit == 2
                && U.baAllPartitioned audit
            )
          ]
    _ -> [("umb-parse-corpus", False)]

rtsPos :: [(String, Bool)]
rtsPos =
  [ ("rts-parse-bridge", R.parseRtsAbi "bridge" == Right R.RtsAbiBridge)
  , ("rts-parse-production", R.parseRtsAbi "production" == Right R.RtsAbiProduction)
  , ( "rts-render-roundtrip"
    , R.renderRtsAbi R.RtsAbiBridge == "bridge"
        && R.renderRtsAbi R.RtsAbiProduction == "production"
        && R.parseRtsAbi (R.renderRtsAbi R.RtsAbiProduction)
          == Right R.RtsAbiProduction
    )
  , ("rts-default", R.defaultRtsAbi == R.RtsAbiBridge)
  , ("rts-known", R.knownRtsAbis == ["bridge", "production"])
  , ( "rts-desc"
    , not (null (R.rtsAbiDescription R.RtsAbiBridge))
        && not (null (R.rtsAbiDescription R.RtsAbiProduction))
    )
  , ("rts-owners-count", length R.productionRtsOwnerNames == 12)
  , ( "rts-owner-for"
    , R.productionOwnerFor "closure" == Right "ghcjvm/rts/Closure"
        && R.productionOwnerFor "code" == Right "ghcjvm/rts/Code"
    )
  , ( "rts-embedded"
    , not (null (R.rtsAbiEmbeddedClasses R.RtsAbiBridge))
        && R.rtsAbiEmbeddedClasses R.RtsAbiProduction == []
    )
  , ( "rts-isbridge"
    , R.isBridgeRtClass "bridge/rt/Thunk"
        && not (R.isBridgeRtClass "ghcjvm/rts/Thunk")
    )
  , ("rts-assert-ok", R.assertNoBridgeRt [] == Right ())
  , ( "rts-production-jar"
    , R.rtsAbiNeedsProductionJar R.RtsAbiProduction
        && not (R.rtsAbiNeedsProductionJar R.RtsAbiBridge)
    )
  , ( "rts-worker-names"
    , R.isDirectWorkerName "b0$direct"
        && R.isDirectWorkerName "b12$pureRec"
        && R.isDirectWorkerName "b3$jvmDirect"
    )
  , ( "rts-fiber-desc"
    , R.isFiberLedDescriptor "(Lghcjvm/rts/Fiber;[I)V"
        && not (R.isFiberLedDescriptor "(I)V")
    )
  , ( "rts-worker-ref"
    , R.isDirectWorkerRef "hs/A" "b0$direct" "(Lghcjvm/rts/Fiber;[I)V"
    )
  ]

neg :: [(String, Bool)]
neg =
  [ ("neg-be-empty", isLeft (Backend.parseBackend ""))
  , ("neg-be-case", isLeft (Backend.parseBackend "JVM"))
  , ("neg-be-flag", isLeft (Backend.parseBackend "jvm -prof"))
  , ("neg-be-target", isLeft (Backend.resolveBackendForTarget "x86_64-linux"))
  , ("neg-be-target-empty", isLeft (Backend.resolveBackendForTarget ""))
  , ("neg-be-select", isLeft (Backend.selectBackend "CLR"))
  , ("neg-rts-empty", isLeft (R.parseRtsAbi ""))
  , ("neg-rts-case", isLeft (R.parseRtsAbi "Bridge"))
  , ("neg-rts-unknown", isLeft (R.parseRtsAbi "native"))
  , ("neg-rts-role", isLeft (R.productionOwnerFor "Thunk"))
  , ("neg-rts-role-empty", isLeft (R.productionOwnerFor ""))
  , ( "neg-rts-leak"
    , isLeft (R.assertNoBridgeRt [("bridge/rt/Thunk", B.empty)])
    )
  , ("neg-rts-isbridge-prod", not (R.isBridgeRtClass "ghcjvm/rts/Closure"))
  , ("neg-worker-label", not (R.isDirectWorkerName "b$direct"))
  , ("neg-worker-noname", not (R.isDirectWorkerName "x"))
  , ("neg-worker-nosuffix", not (R.isDirectWorkerName "b0"))
  , ("neg-worker-empty", not (R.isDirectWorkerName ""))
  , ("neg-worker-badsuffix", not (R.isDirectWorkerName "b0$evil"))
  , ( "neg-worker-owner"
    , not (R.isDirectWorkerRef "java/lang/Object" "b0$direct" "(Lghcjvm/rts/Fiber;[I)V")
    )
  , ( "neg-worker-desc"
    , not (R.isDirectWorkerRef "hs/A" "b0$direct" "(I)V")
    )
  , ("neg-fiber-desc", not (R.isFiberLedDescriptor "(Lghcjvm/rts/Thunk;"))
  , ("neg-sem-noheader", isLeft (S.hSemOfSource "A.hs" "foo = 1\\n"))
  , ("neg-sem-empty", isLeft (S.hSemOfSource "A.hs" ""))
  , ("neg-sem-nul", isLeft (S.hSemOfSource "A.hs" "module A where\\nfoo = \\NUL\\n"))
  , ( "neg-sem-batch"
    , isLeft (S.hSemOfSources [("A.hs", srcA), ("B.hs", "oops\\n")])
    )
  , ("neg-hashhex-upper", S.parseHashHex "ABCDEF0123456789" == Nothing)
  , ("neg-hashhex-short", S.parseHashHex "abc" == Nothing)
  , ("neg-hash256-odd", isLeft (C.hash256FromHex (replicate 63 '0')))
  , ("neg-hash256-bad", isLeft (C.hash256FromHex (replicate 64 'z')))
  , ("neg-hash256-bytes", isLeft (C.hash256FromBytes (B.pack [1, 2, 3])))
  , ("neg-entry-garbage", isLeft (C.decodeEntryJSON B.empty))
  , ("neg-entry-array", isLeft (C.decodeEntryJSON (B.pack [91, 49, 93])))
  , ( "neg-entry-trailing"
    , isLeft (C.decodeEntryJSON (C.encodeEntryJSON mkEntry `B.append` B.pack [125]))
    )
  , ("neg-entry-missing", isLeft (C.decodeEntryJSON (B.pack [123, 125])))
  , ("neg-symbols-object", isLeft (C.decodeSymbolsJSON (B.pack [123, 125])))
  , ( "neg-umb-layers"
    , case (S.parseCorpusModule "A.hs" srcA, S.parseCorpusModule "B.hs" srcB) of
        (Right a, Right b) ->
          not
            ( U.umbrellaLayersValid
                (U.umbrellaBuildGraph [("A.hs", a), ("B.hs", b)])
                []
            )
        _ -> False
    )
  ]

main :: IO ()
main = do
  ioChecks <- cacheIOPos
  let allChecks = bePos ++ semPos ++ cachePos ++ ioChecks ++ umbPos ++ rtsPos ++ neg
      bad = [n | (n, ok) <- allChecks, not ok]
  mapM_(\\(n, ok) -> putStrLn ((if ok then "OK " else "FAIL ") ++ n)) allChecks
  if null bad
    then putStrLn "PROBE-OK"
    else do
      hPutStrLn stderr ("failing checks: " ++ show (length bad))
      exitFailure
"""


def _safe_isfile(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    try:
        return path.is_dir()
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_isfile(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def scan_source(text: str) -> list[str]:
    """Return ``line:token`` hits for forbidden partiality tokens."""
    hits: list[str] = []
    for number, line in enumerate(text.splitlines(), 1):
        code = line.split("--")[0]
        code = _STRING_RE.sub('""', code)
        for tok, rx in _TOKEN_RES.items():
            if rx.search(code):
                hits.append("%d:%s" % (number, tok))
        if _FOLDLP_RE.search(code):
            hits.append("%d:foldl'" % number)
        if _BANG_RE.search(code):
            hits.append("%d:!!" % number)
        if _WILD_RE.search(code):
            hits.append("%d:wildcard" % number)
    return hits


def scan_someexception(text: str) -> list[str]:
    """Return ``line`` hits for ``SomeException`` outside strings/comments."""
    hits: list[str] = []
    for number, line in enumerate(text.splitlines(), 1):
        code = line.split("--")[0]
        code = _STRING_RE.sub('""', code)
        if _SOMEEXC_RE.search(code):
            hits.append(str(number))
    return hits


def _artifact_paths() -> set[str]:
    """Repo-tree build products that must never leak from this triad."""
    found: set[str] = set()
    for base in (ROOT / "native-hs", ROOT / "tests"):
        if not _safe_isdir(base):
            continue
        try:
            entries = sorted(base.rglob("*"))
        except OSError:
            continue
        for path in entries:
            try:
                is_file = path.is_file()
            except OSError:
                continue
            if not is_file:
                continue
            if path.suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
                found.add(str(path.relative_to(ROOT)))
    return found


class UnifiedW244GhcBackendCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w244-ghc-backend-cas-")
        cls.tmp = Path(cls._tmp.name)
        cls.ghcs: dict[str, str] = {}
        for version in GHC_VERSIONS:
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        cls.before_artifacts = _artifact_paths()
        cls.objdirs: dict[str, Path] = {}
        cls.build_errors: list[str] = []
        for version, ghc in cls.ghcs.items():
            # One shared tempfile -outputdir per compiler (fast): every
            # owned module reuses it instead of paying a fresh dir each.
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            for module, rel in OWNED_MODULES:
                src = ROOT / rel
                if not _safe_isfile(src):
                    raise AssertionError("owned module missing: %s" % src)
                proc = subprocess.run(
                    [
                        ghc,
                        "--make",
                        "-c",
                        *STRICT_FLAGS,
                        *PACKAGE_FLAGS,
                        *INCLUDE_FLAGS,
                        str(src),
                        "-outputdir",
                        str(objdir),
                    ],
                    cwd=ROOT,
                    capture_output=True,
                    text=True,
                    timeout=300,
                )
                if proc.returncode != 0:
                    cls.build_errors.append(
                        "strict build failed for %s on GHC %s:\n%s\n%s"
                        % (module, version, proc.stdout, proc.stderr)
                    )
        probe_src = cls.tmp / "W244Probe.hs"
        probe_src.write_text(PROBE_HS)
        probe_ghc = cls.ghcs[GHC_VERSIONS[-1]]
        probe_obj = cls.objdirs[GHC_VERSIONS[-1]]
        cls.probe = cls.tmp / "w244-probe"
        build = subprocess.run(
            [
                probe_ghc,
                "--make",
                *STRICT_FLAGS,
                *PACKAGE_FLAGS,
                *INCLUDE_FLAGS,
                str(probe_src),
                "-outputdir",
                str(probe_obj),
                "-o",
                str(cls.probe),
            ],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=300,
        )
        if build.returncode != 0:
            cls.build_errors.append(
                "probe build failed:\n%s\n%s" % (build.stdout, build.stderr)
            )
            cls.probe_returncode = 1
            cls.probe_stdout = ""
            cls.probe_stderr = build.stderr
        else:
            run = subprocess.run(
                [str(cls.probe)], capture_output=True, text=True, timeout=120
            )
            cls.probe_returncode = run.returncode
            cls.probe_stdout = run.stdout
            cls.probe_stderr = run.stderr
        cls.after_artifacts = _artifact_paths()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_isdir(objdir))
        failures = [e for e in self.build_errors if "on GHC 9.8.4" in e]
        self.assertEqual(failures, [])

    def test_regression_strict_build_914(self) -> None:
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_isdir(objdir))
        failures = [e for e in self.build_errors if "on GHC 9.14.1" in e]
        self.assertEqual(failures, [])

    def test_regression_no_partial_prelude(self) -> None:
        bad: list[str] = []
        for module, rel in OWNED_MODULES:
            src = ROOT / rel
            self.assertTrue(_safe_isfile(src), src)
            hits = scan_source(src.read_text())
            bad.extend("%s:%s" % (module, hit) for hit in hits)
        self.assertEqual(bad, [])

    def test_regression_someexception_confined(self) -> None:
        for module, rel in OWNED_MODULES:
            src = ROOT / rel
            hits = scan_someexception(src.read_text())
            if module == "CoreSemCache":
                self.assertTrue(hits, "expected fail-closed try sites")
            else:
                self.assertEqual(hits, [], "%s leaks SomeException" % module)

    def test_regression_no_catch_word(self) -> None:
        bad: list[str] = []
        for module, rel in OWNED_MODULES:
            text = (ROOT / rel).read_text()
            for number, line in enumerate(text.splitlines(), 1):
                code = _STRING_RE.sub('""', line.split("--")[0])
                if _TOKEN_RES["catch"].search(code):
                    bad.append("%s:%d" % (module, number))
        self.assertEqual(bad, [])

    def test_regression_scanner_is_not_vacuous(self) -> None:
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
            "m x = catch x (\\(_ :: IOError) -> return 0)\n"
            "n x = case x of _ -> 0\n"
        )
        hits = scan_source(evil)
        for tok in [
            "head",
            "tail",
            "init",
            "last",
            "fromJust",
            "read",
            "maximum",
            "minimum",
            "undefined",
            "foldl",
            "foldl'",
            "catch",
            "wildcard",
        ]:
            self.assertTrue(
                any(hit.endswith(":" + tok) for hit in hits),
                "scanner missed %s in: %s" % (tok, hits),
            )
        self.assertTrue(any(hit.endswith(":!!") for hit in hits), hits)

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_boundary_probe(self) -> None:
        self.assertEqual(self.build_errors, [], self.build_errors)
        self.assertEqual(self.probe_returncode, 0, self.probe_stderr)
        self.assertIn("PROBE-OK", self.probe_stdout)
        lines = [
            line
            for line in self.probe_stdout.splitlines()
            if line.startswith("OK ") and not line.startswith("OK neg-")
        ]
        self.assertEqual(len(lines), len(PROBE_POS_NAMES), self.probe_stdout)
        for name in PROBE_POS_NAMES:
            self.assertIn("OK " + name, self.probe_stdout)

    # -- negative (-): malformed inputs fail closed -----------------------

    def test_negative_refusal_probe(self) -> None:
        self.assertEqual(self.build_errors, [], self.build_errors)
        self.assertEqual(self.probe_returncode, 0, self.probe_stderr)
        self.assertIn("PROBE-OK", self.probe_stdout)
        fails = [
            line
            for line in self.probe_stdout.splitlines()
            if line.startswith("FAIL ")
        ]
        self.assertEqual(fails, [])
        for name in PROBE_NEG_NAMES:
            self.assertIn("OK " + name, self.probe_stdout)

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_isdir(home))
        for version in GHC_VERSIONS:
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_isfile(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        try:
            rev = subprocess.run(
                ["git", "rev-parse", "--verify", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)

    # -- hygiene: no build products leak into the tree --------------------

    def test_no_build_artifacts_leak(self) -> None:
        leaked = sorted(self.after_artifacts - self.before_artifacts)
        self.assertEqual(leaked, [])


PROBE_POS_NAMES = [
    "be-five",
    "be-render",
    "be-parse",
    "be-target",
    "be-select",
    "be-triple",
    "be-managed",
    "be-nosub",
    "be-prof",
    "be-stop",
    "be-benign",
    "be-desc",
    "be-name-roundtrip",
    "sem-basic",
    "sem-deterministic",
    "sem-sensitive",
    "sem-batch",
    "sem-nub",
    "sem-render",
    "sem-parse-roundtrip",
    "sem-abitag",
    "sem-fnv",
    "sem-mstg",
    "cache-zerohex",
    "cache-hex-roundtrip",
    "cache-bytes-roundtrip",
    "cache-costcenter",
    "cache-paths",
    "cache-entry-roundtrip",
    "cache-symbols-roundtrip",
    "cache-insert-lookup",
    "cache-symbols-lookup",
    "cache-miss",
    "cache-stats",
    "umb-pure-name",
    "umb-magic-len",
    "umb-version",
    "umb-header",
    "umb-doc-name",
    "umb-chunks",
    "umb-sccs",
    "umb-layers",
    "umb-layers-valid",
    "umb-partition",
    "umb-audit",
    "rts-parse-bridge",
    "rts-parse-production",
    "rts-render-roundtrip",
    "rts-default",
    "rts-known",
    "rts-desc",
    "rts-owners-count",
    "rts-owner-for",
    "rts-embedded",
    "rts-isbridge",
    "rts-assert-ok",
    "rts-production-jar",
    "rts-worker-names",
    "rts-fiber-desc",
    "rts-worker-ref",
]

PROBE_NEG_NAMES = [
    "neg-be-empty",
    "neg-be-case",
    "neg-be-flag",
    "neg-be-target",
    "neg-be-target-empty",
    "neg-be-select",
    "neg-rts-empty",
    "neg-rts-case",
    "neg-rts-unknown",
    "neg-rts-role",
    "neg-rts-role-empty",
    "neg-rts-leak",
    "neg-rts-isbridge-prod",
    "neg-worker-label",
    "neg-worker-noname",
    "neg-worker-nosuffix",
    "neg-worker-empty",
    "neg-worker-badsuffix",
    "neg-worker-owner",
    "neg-worker-desc",
    "neg-fiber-desc",
    "neg-sem-noheader",
    "neg-sem-empty",
    "neg-sem-nul",
    "neg-sem-batch",
    "neg-hashhex-upper",
    "neg-hashhex-short",
    "neg-hash256-odd",
    "neg-hash256-bad",
    "neg-hash256-bytes",
    "neg-entry-garbage",
    "neg-entry-array",
    "neg-entry-trailing",
    "neg-entry-missing",
    "neg-symbols-object",
    "neg-umb-layers",
]


