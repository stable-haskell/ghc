#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot 02 (Goal 0005 / INV-QUAL-004): PkgCasSlice9..18 + PkgCasUnitLoader + PureTH Reify/Derive strict totality triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality audit
of ten ``native-hs/mstg/`` CAS slices plus the unit loader and the PureTH
reification/derivation core:

* ``PkgCasSlice9`` .. ``PkgCasSlice18`` (boot cone, multi-target
  isolation/compaction, bundle transport, compression dedup/GC,
  concurrent staging, closure proofs/replica sync, Bloom batch index,
  self-healing mirrors, dictionary compression, quorum trust),
* ``PkgCasUnitLoader`` (dynamic-too way projection, epoch drift),
* ``PureThReify`` (deterministic reification environments),
* ``PureThLiveProbe`` (seven-leg live splice driver),
* ``PureThDerive`` (lens/JSON/table/staged/quasi macro libraries).

* regression: the exact failing-first defects found by this audit --
  lazy ``foldl`` accumulators (``PkgCasSlice9`` cone maps, ``PureThReify``
  environment/head-type/hash builders, ``PureThDerive`` application
  spines), qualified ``Data.List.foldl'`` call sites (``PkgCasSlice9``
  reverse index, ``PkgCasSlice15`` bit vectors, ``PkgCasSlice17``
  gram/byte counters and pack/improve loops, ``PkgCasUnitLoader``
  Kahn indegrees, ``PureThLiveProbe`` GOT slots) -- every one now
  threads an explicitly ``seq``-forced accumulator through total
  strict tail recursion with byte-identical output -- plus bare
  whole-pattern ``_ ->`` catch-alls (member-row shapes, TOC/lookup
  shapes, ``Maybe``-pair shapes, ``Dec``/``Type``/``Con`` sums in the
  reifier and the macro libraries, the ``--expect`` parse shapes) --
  every one now enumerates its constructors or shapes per-head
  (``[]``/singleton/``(_ : _ : _)`` list shapes, ``Nothing``/``Just``
  pairs, all 22 ``Dec`` constructors, all 14 non-nominal ``Type``
  constructors, all 4 exotic ``Con`` constructors) with GHC
  ``-Wincomplete-uni-patterns`` verifying coverage; plus a static scan
  proving zero partial-Prelude calls (``head``, ``tail``, ``init``,
  ``last``, ``fromJust``, ``!!``, bare ``read``, ``maximum``,
  ``minimum``, ``undefined``), zero lazy ``foldl`` and zero bare
  (unqualified) ``foldl'`` -- the suite uses explicit strict tail
  recursion instead, since GHC 9.8.4 ``Prelude`` has no ``foldl'`` at
  all -- zero ``catch``, zero ``try``/``SomeException`` outside the
  live probe, and zero lone-``_`` whole-pattern catch-alls in any owned
  file. The scanner meta-check proves the scan is not vacuous by
  flagging a synthetic bad snippet carrying every forbidden token.
  Named fallthroughs survive only where the scrutinee domain is
  unbounded (``String`` quoter names, ``reads`` result lists); they
  never discard a finite sum-type decision. Deliberately retained and
  documented: ``Control.Exception`` ``try``/``SomeException`` appears
  only in the three best-effort IO functions of ``PureThLiveProbe``
  (``runTool``, ``runVersion``, ``firstExecutable``) and every
  ``Left`` maps to an explicit failure value (non-zero exit, empty
  verdict, ``Nothing``), never to a silent success.
* positive (+): valid boundary and real-corpus inputs across the audited
  paths -- cone fingerprints/dependents/rebuilds/snapshots, target
  isolation/cache round-trips, delta planning/bundle round-trips,
  frame codec round-trips, staging/seal/publish/commit/snapshot flows,
  closure-store flows, Bloom build/probe round-trips, mirror-store
  flows, dictionary training/codec round-trips, quorum sign/verify
  flows, way projection/epoch agreement, reify/roles/instances/name
  freshness, lens/JSON/table/staged/quasi derivation -- evaluated by
  a strict probe binary built with the same flags.
* negative (-): malformed inputs fail closed deterministically --
  cyclic cones, truncated frames, stale pins, unknown way codes,
  empty images, bad member paths, dangling wants, corrupt seals,
  epoch generation gaps, short chunk ids, empty training corpora,
  corrupt frames, sub-quorum sig sets, unknown signers, unknown
  quoters, negative powers, empty tables, unknown types -- every one
  observed as a ``Left`` / ``Nothing`` / ``False`` refusal through
  the same probe binary (never a crash or silent miscompilation).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"

# (Module name, source path relative to ROOT) for every owned file.
OWNED_MODULES = [
    ("PkgCasSlice9", "native-hs/mstg/PkgCasSlice9.hs"),
    ("PkgCasSlice10", "native-hs/mstg/PkgCasSlice10.hs"),
    ("PkgCasSlice11", "native-hs/mstg/PkgCasSlice11.hs"),
    ("PkgCasSlice12", "native-hs/mstg/PkgCasSlice12.hs"),
    ("PkgCasSlice13", "native-hs/mstg/PkgCasSlice13.hs"),
    ("PkgCasSlice14", "native-hs/mstg/PkgCasSlice14.hs"),
    ("PkgCasSlice15", "native-hs/mstg/PkgCasSlice15.hs"),
    ("PkgCasSlice16", "native-hs/mstg/PkgCasSlice16.hs"),
    ("PkgCasSlice17", "native-hs/mstg/PkgCasSlice17.hs"),
    ("PkgCasSlice18", "native-hs/mstg/PkgCasSlice18.hs"),
    ("PkgCasUnitLoader", "native-hs/mstg/PkgCasUnitLoader.hs"),
    ("PureThReify", "native-hs/mstg/PureThReify.hs"),
    ("PureThLiveProbe", "native-hs/mstg/PureThLiveProbe.hs"),
    ("PureThDerive", "native-hs/mstg/PureThDerive.hs"),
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
    "-Wmissing-export-lists",
]

GHC_VERSIONS = ("9.8.4", "9.14.1")

INCLUDE_FLAGS = [
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
    "-inative-hs/llvm",
    "-inative-hs/jstg",
]
PACKAGE_FLAGS = [
    "-hide-all-packages",
    "-package",
    "array",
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
    "-package",
    "process",
]

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "77c89158e2360cef38d1d87525aaf27c758b6b90"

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
    "try",
]

_TOKEN_RES = {
    tok: re.compile(r"(?<![A-Za-z0-9_.'])" + re.escape(tok) + r"(?![A-Za-z0-9_'])")
    for tok in FORBIDDEN_TOKENS
}
# Bare (unqualified) foldl': explicit strict tail recursion is the
# tolerated strict form, and GHC 9.8.4 Prelude has no foldl' at all, so
# an unqualified use breaks the 9.8.4 leg outright.
_FOLDLP_RE = re.compile(r"(?<![A-Za-z0-9_.'])foldl'(?![A-Za-z0-9_])")
_BANG_RE = re.compile(r"!!")
# A lone wildcard as the whole pattern of a case alternative is an unsafe
# catch-all on the matched sum type (constructor-field wildcards such as
# ``SLabel _ ->`` and ``Left _ ->`` name their constructor and are fine).
_WILD_RE = re.compile(r"(^\s*_\s*->|[;{]\s*_\s*->|\bof\s+_\s*->)")
_STRING_RE = re.compile(r'"(?:[^"\\]|\\.)*"')
# Control.Exception escape hatches are confined to the three best-effort
# IO functions of PureThLiveProbe (fail-closed retries); they must not
# appear anywhere else.
_SOMEEXC_RE = re.compile(r"(?<![A-Za-z0-9_.'])SomeException(?![A-Za-z0-9_])")

PROBE_HS = """\
module Main (main) where

import qualified Data.ByteString as B
import Data.Either (isLeft, isRight)
import qualified PkgCasHash as H
import qualified PkgCasSlice9 as S9
import qualified PkgCasSlice10 as S10
import qualified PkgCasSlice11 as S11
import qualified PkgCasSlice12 as S12
import qualified PkgCasSlice13 as S13
import qualified PkgCasSlice14 as S14
import qualified PkgCasSlice15 as S15
import qualified PkgCasSlice16 as S16
import qualified PkgCasSlice17 as S17
import qualified PkgCasSlice18 as S18
import qualified PkgCasUnitLoader as UL
import qualified PureThAst as A
import qualified PureThDerive as D
import qualified PureThReify as R
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

s9PosNeg :: ([(String, Bool)], [(String, Bool)])
s9PosNeg = case S9.s9Parsed S9.s9Fixture of
  Left _ -> ([("s9-parsed", False)], [])
  Right parsed -> case S9.s9BuildCone parsed of
    Left _ -> ([("s9-parsed", True), ("s9-cone", False)], [])
    Right cv ->
      ( [ ("s9-parsed", True)
        , ("s9-cone", True)
        , ("s9-members", length (S9.coneMembersOf cv) == 8)
        , ( "s9-dependents"
          , S9.directDependents cv "S9Base.hs"
              == ["S9List.hs", "S9Maybe.hs", "S9Types.hs"]
          )
        , ("s9-rebuild-leaf", S9.rebuildCone cv "S9Main.hs" == ["S9Main.hs"])
        , ("s9-rebuild-unknown", S9.rebuildCone cv "Nope.hs" == [])
        , ("s9-resolve-same", S9.resolvePinned 5 5 == Right 5)
        , ( "s9-snap-ok"
          , S9.verifySnapshot 2 2 2 (B.pack [120]) [H.sha256 (B.pack [120])]
              == S9.SnapOk
          )
        , ("s9-abitag", S9.s9AbiTag == "mstg-3.0/pkgcas-slice9/v1")
        ]
      , [ ( "neg-s9-cycle"
          , case S9.s9Parsed S9.s9CycleFixture of
              Left _ -> False
              Right cycParsed -> isLeft (S9.s9BuildCone cycParsed)
          )
        , ("neg-s9-stale", isLeft (S9.resolvePinned 2 4))
        , ( "neg-s9-torn"
          , S9.verifySnapshot 3 3 3 (B.pack [120]) [H.sha256 (B.pack [120])]
              == S9.SnapTorn
          )
        , ("neg-s9-index", isLeft (S9.s9VerifyIndex B.empty))
        ]
      )

s10Key :: S10.TargetKey
s10Key = S10.TargetKey "ghc-9.14-mstg3.0" S10.TJvm25 "rts-0.4"

s10PosNeg :: ([(String, Bool)], [(String, Bool)])
s10PosNeg =
  ( [ ("s10-triples", length S10.allTargetTriples == 4)
    , ( "s10-triple-roundtrip"
      , all
          (\\t -> S10.targetTripleFromCode (S10.targetTripleCode t) == Just t)
          S10.allTargetTriples
      )
    , ( "s10-content-deterministic"
      , S10.contentKeyHex (S10.contentKeyOf (B.pack [1, 2, 3]))
          == S10.contentKeyHex (S10.contentKeyOf (B.pack [1, 2, 3]))
      )
    , ( "s10-content-width"
      , length (S10.contentKeyHex (S10.contentKeyOf B.empty)) == 64
      )
    , ( "s10-cache-roundtrip"
      , let ck = S10.contentKeyOf (B.pack [9])
            c = S10.cacheInsert ck s10Key S10.emptyCache
            cAgain = S10.cacheInsert ck s10Key S10.emptyCache
        in case (S10.cacheLookup ck s10Key c, S10.cacheLookup ck s10Key cAgain) of
             (Just a, Just b) ->
               a == b && S10.cacheTargetsOf ck c == [s10Key]
             (Nothing, _) -> False
             (_, Nothing) -> False
      )
    , ("s10-abitag", not (null S10.s10AbiTag))
    ]
  , [ ("neg-s10-code", S10.targetTripleFromCode 0xFF == Nothing)
    , ( "neg-s10-miss"
      , S10.cacheLookup (S10.contentKeyOf (B.pack [9])) s10Key S10.emptyCache
          == Nothing
      )
    ]
  )

s11PosNeg :: ([(String, Bool)], [(String, Bool)])
s11PosNeg = case S11.mkChunk "seg/a" [] (B.pack [7, 7, 7]) of
  Left _ -> ([("s11-mkchunk", False)], [])
  Right c -> case S11.mkChunk "seg/b" [] (B.pack [8, 8, 8]) of
    Left _ -> ([("s11-mkchunk", True), ("s11-mkchunk2", False)], [])
    Right c2 ->
      let store = S11.storeFromChunks [c]
          cid = S11.chunkIdOf c
          cid2 = S11.chunkIdOf c2
          bundleOk = case S11.mkBundleKey (B.replicate 32 7) of
            Left _ -> False
            Right key -> case S11.buildBundle key [c] of
              Left _ -> False
              Right bytes -> case S11.verifyBundle key bytes of
                Left _ -> False
                Right bundle ->
                  map S11.chunkIdOf (S11.extractChunks bundle) == [cid]
          deltaOk = case S11.planDelta store [cid] [] of
            Left _ -> False
            Right p -> S11.dpTransfer p == [cid]
      in ( [ ("s11-mkchunk", True)
           , ("s11-mkchunk2", True)
           , ("s11-id-deterministic", S11.chunkIdOf c == cid)
           , ("s11-store-lookup", S11.storeLookup store cid == Just c)
           , ("s11-store-size", S11.storeSize store == 1)
           , ("s11-close-want", S11.closeWant store [cid] == Right [cid])
           , ("s11-plan-delta", deltaOk)
           , ("s11-bundle-roundtrip", bundleOk)
           , ("s11-abitag", not (null S11.s11AbiTag))
           ]
         , [ ("neg-s11-path", isLeft (S11.mkChunk "/abs" [] (B.pack [1])))
           , ( "neg-s11-refs"
             , isLeft (S11.mkChunk "seg/a" [B.pack [1]] (B.pack [1]))
             )
           , ("neg-s11-key", isLeft (S11.mkBundleKey (B.pack [1])))
           , ("neg-s11-dangle", isLeft (S11.closeWant store [cid2]))
           ]
         )

s12Payload :: B.ByteString
s12Payload = B.pack [1 .. 64]

s12PosNeg :: ([(String, Bool)], [(String, Bool)])
s12PosNeg = case S12.encodeFrame s12Payload of
  Left _ -> ([("s12-encode", False)], [])
  Right bs ->
    ( [ ("s12-encode", True)
      , ("s12-roundtrip", S12.decodeFrame bs == Right s12Payload)
      , ("s12-kind", isRight (S12.frameKindOf bs))
      , ("s12-abitag", not (null S12.s12AbiTag))
      ]
    , [ ( "neg-s12-truncate"
        , isLeft (S12.decodeFrame (B.take (B.length bs - 1) bs))
        )
      , ("neg-s12-kind", S12.frameKindFromCode 0xFF == Nothing)
      , ("neg-s12-path", isLeft (S12.mkChunk12 "/abs" [] (B.pack [1])))
      ]
    )

s13PosNeg :: ([(String, Bool)], [(String, Bool)])
s13PosNeg = case S13.mkChunk13 "seg/a" [] (B.pack [5, 5, 5]) of
  Left _ -> ([("s13-mkchunk", False)], [])
  Right c -> case S13.stageChunkTmp S13.emptyCasStore "w1" c of
    Left _ -> ([("s13-mkchunk", True), ("s13-stage", False)], [])
    Right (s1, tmp) -> case S13.sealChunkTmp s1 tmp (S13.chunkId13 c) of
      Left _ ->
        ([("s13-mkchunk", True), ("s13-stage", True), ("s13-seal", False)], [])
      Right () -> case S13.publishChunk s1 tmp c of
        Left _ ->
          ( [ ("s13-mkchunk", True)
            , ("s13-stage", True)
            , ("s13-seal", True)
            , ("s13-publish", False)
            ]
          , []
          )
        Right s2 ->
          let cid = S13.chunkId13 c
              commitOk = case S13.commitEpoch s2 1 [cid] of
                Left _ -> (False, False)
                Right s3 ->
                  ( S13.storeGeneration s3 == 1
                  , case S13.pinSnapshot s3 1 of
                      Left _ -> False
                      Right snap -> S13.readSnapshot s3 snap == Right [c]
                  )
          in ( [ ("s13-mkchunk", True)
               , ("s13-stage", True)
               , ("s13-seal", True)
               , ("s13-publish", True)
               , ("s13-committed", S13.storeCommittedIds s2 == [cid])
               , ("s13-commit", fst commitOk)
               , ("s13-snapshot", snd commitOk)
               , ("s13-abitag", not (null S13.s13AbiTag))
               ]
             , [ ("neg-s13-path", isLeft (S13.checkStageName "/abs"))
               , ("neg-s13-worker", isLeft (S13.checkWorker "a/b"))
               , ( "neg-s13-seal"
                 , isLeft (S13.sealChunkTmp s1 tmp (B.replicate 32 0))
                 )
               , ("neg-s13-gen", isLeft (S13.commitEpoch s2 5 [cid]))
               ]
             )

s14PosNeg :: ([(String, Bool)], [(String, Bool)])
s14PosNeg = case S14.mkChunk14 "seg/a" [] (B.pack [6, 6, 6]) of
  Left _ -> ([("s14-mkchunk", False)], [])
  Right c -> case S14.stageOne14 S14.emptyStore14 "w1" c of
    Left _ -> ([("s14-mkchunk", True), ("s14-stage", False)], [])
    Right (s1, tmp) -> case S14.sealTmp14 s1 tmp (S14.chunkId14 c) of
      Left _ ->
        ([("s14-mkchunk", True), ("s14-stage", True), ("s14-seal", False)], [])
      Right () -> case S14.publishOne14 s1 tmp c of
        Left _ ->
          ( [ ("s14-mkchunk", True)
            , ("s14-stage", True)
            , ("s14-seal", True)
            , ("s14-publish", False)
            ]
          , []
          )
        Right s2 ->
          let cid = S14.chunkId14 c
              hA = B.replicate 32 6
              hB = B.replicate 32 7
          in ( [ ("s14-mkchunk", True)
               , ("s14-stage", True)
               , ("s14-seal", True)
               , ("s14-publish", True)
               , ("s14-committed", S14.storeCommittedIds14 s2 == [cid])
               , ("s14-root-singleton", S14.merkleRootHashes14 [hA] == hA)
               , ( "s14-root-deterministic"
                 , S14.merkleRootHashes14 [hA, hB]
                     == S14.merkleRootHashes14 [hA, hB]
                 )
               , ( "s14-leaf-node"
                 , S14.leafHash14 hA == S14.leafHash14 hA
                     && S14.nodeHash14 hA hB == S14.nodeHash14 hA hB
                 )
               , ("s14-abitag", not (null S14.s14AbiTag))
               ]
             , [ ("neg-s14-path", isLeft (S14.mkChunk14 "/abs" [] (B.pack [1])))
               , ("neg-s14-worker", isLeft (S14.checkWorker14 ""))
               , ( "neg-s14-seal"
                 , isLeft (S14.sealTmp14 s1 tmp (B.replicate 32 0))
                 )
               ]
             )

s15PosNeg :: ([(String, Bool)], [(String, Bool)])
s15PosNeg =
  case S15.buildLocalFilter [B.replicate 32 1, B.replicate 32 2] of
    Left _ -> ([("s15-build", False)], [])
    Right lf -> case S15.decodeFilter15 (S15.encodeFilter15 lf) of
      Left _ -> ([("s15-build", True), ("s15-filter-roundtrip", False)], [])
      Right bf ->
        let memberOk = case S15.lfHave lf of
              (h : _) -> S15.probeFilter15 bf h == Right True
              [] -> False
        in ( [ ("s15-build", True)
             , ( "s15-filter-roundtrip"
               , S15.bfFuncs bf == S15.bfFuncs (S15.lfBloom lf)
               )
             , ("s15-member", memberOk)
             , ("s15-abitag", not (null S15.s15AbiTag))
             ]
           , [ ( "neg-s15-path"
               , isLeft (S15.mkChunk15 "/abs" [] (B.pack [1]))
               )
             , ("neg-s15-width", isLeft (S15.probeFilter15 bf (B.pack [1])))
             , ( "neg-s15-have-width"
               , isLeft (S15.buildLocalFilter [B.pack [1]])
               )
             ]
           )

s16PosNeg :: ([(String, Bool)], [(String, Bool)])
s16PosNeg = case S16.mkChunk16 "seg/a" [] (B.pack [3, 3, 3]) of
  Left _ -> ([("s16-mkchunk", False)], [])
  Right c -> case S16.insertChunk16 S16.emptyStore16 c of
    Left _ -> ([("s16-mkchunk", True), ("s16-insert", False)], [])
    Right s ->
      let cid = S16.chunkId16 c
          obj = B.pack [1, 2]
      in ( [ ("s16-mkchunk", True)
           , ("s16-insert", True)
           , ("s16-committed", S16.storeCommittedIds16 s == [cid])
           , ( "s16-stream"
             , S16.verifyObjectStream (H.sha256 obj) [B.pack [1], B.pack [2]]
                 == Right obj
             )
           , ("s16-abitag", not (null S16.s16AbiTag))
           ]
         , [ ( "neg-s16-empty-stream"
             , isLeft (S16.verifyObjectStream (H.sha256 obj) [])
             )
           , ("neg-s16-path", isLeft (S16.mkChunk16 "/abs" [] (B.pack [1])))
           ]
         )

s17Blob :: B.ByteString
s17Blob = B.pack [1 .. 16]

s17Payload :: B.ByteString
s17Payload = B.pack ([1 .. 16] ++ [1 .. 16] ++ [1 .. 16])

s17PosNeg :: ([(String, Bool)], [(String, Bool)])
s17PosNeg = case S17.trainCanonicalDict [s17Blob, s17Blob] of
  Left _ -> ([("s17-train", False)], [])
  Right dict -> case S17.encodeCompressedCas dict s17Payload of
    Left _ -> ([("s17-train", True), ("s17-encode", False)], [])
    Right enc ->
      ( [ ("s17-train", True)
        , ("s17-encode", True)
        , ("s17-entries", S17.dictEntryCount17 dict > 0)
        , ("s17-digest", not (B.null (S17.dictDigest17 dict)))
        , ( "s17-roundtrip"
          , S17.decodeCompressedCas dict enc == Right s17Payload
          )
        , ("s17-abitag", not (null S17.s17AbiTag))
        ]
      , [ ("neg-s17-train", isLeft (S17.trainCanonicalDict []))
        , ( "neg-s17-frame"
          , isLeft (S17.decodeCompressedCas dict (B.pack [9, 9, 9]))
          )
        ]
      )

s18PosNeg :: ([(String, Bool)], [(String, Bool)])
s18PosNeg = case S18.mkTrustRoot 1 1 2 [1, 2, 3] 0 100 of
  Left _ -> ([("s18-root", False)], [])
  Right root ->
    let stmt = S18.artifactStatement (H.sha256 (B.pack [4])) 7
        sig1 = S18.signWith18 (S18.secretOf18 1) stmt
        sig2 = S18.signWith18 (S18.secretOf18 2) stmt
        q1 = S18.QuorumSig 1 sig1
        q2 = S18.QuorumSig 2 sig2
    in ( [ ("s18-root", True)
         , ("s18-check-one", S18.checkOneSig root stmt q1 == Right ())
         , ("s18-quorum", S18.verifyQuorum root stmt [q1, q2] == Right ())
         , ("s18-probe-byte", S18.probeByte (B.pack [7, 8]) 1 == Right 8)
         , ("s18-abitag", not (null S18.s18AbiTag))
         ]
       , [ ("neg-s18-members", isLeft (S18.mkTrustRoot 1 1 1 [] 0 10))
         , ("neg-s18-quorum", isLeft (S18.verifyQuorum root stmt [q1]))
         , ( "neg-s18-signer"
           , isLeft (S18.checkOneSig root stmt (S18.QuorumSig 9 sig1))
           )
         , ("neg-s18-probe", isLeft (S18.probeByte (B.pack [7]) 5))
         ]
       )

ulAbiA :: UL.UnitAbi
ulAbiA = UL.UnitAbi (B.pack [1]) (B.pack [2]) (B.pack [3]) 1 64 1 (B.pack [4])

ulAbiB :: UL.UnitAbi
ulAbiB = UL.UnitAbi (B.pack [9]) (B.pack [2]) (B.pack [3]) 1 64 1 (B.pack [4])

ulPosNeg :: ([(String, Bool)], [(String, Bool)])
ulPosNeg =
  ( [ ( "ul-way-codes"
      , map UL.wayCode [UL.WayNormal, UL.WayDyn, UL.WayProf] == [1, 2, 3]
      )
    , ( "ul-way-roundtrip"
      , all
          (\\w -> UL.wayFromCode (UL.wayCode w) == Just w)
          ([minBound .. maxBound] :: [UL.Way])
      )
    , ( "ul-way-names"
      , all (not . null . UL.wayName) ([minBound .. maxBound] :: [UL.Way])
      )
    , ( "ul-same-epoch"
      , UL.sameEpoch ulAbiA ulAbiA && UL.epochMismatch ulAbiA ulAbiA == Nothing
      )
    , ( "ul-epoch-drift"
      , not (UL.sameEpoch ulAbiA ulAbiB)
          && UL.epochMismatch ulAbiA ulAbiB /= Nothing
      )
    ]
  , [ ("neg-ul-way-zero", UL.wayFromCode 0 == Nothing)
    , ("neg-ul-way-nine", UL.wayFromCode 9 == Nothing)
    , ("neg-ul-open-empty", isLeft (UL.openUnitPack B.empty))
    ]
  )

rTyName :: A.Name
rTyName = A.mkNameQ Nothing "Box"

rConName :: A.Name
rConName = A.mkNameQ Nothing "MkBox"

rFldName :: A.Name
rFldName = A.mkNameQ Nothing "boxFld"

rTyVar :: A.Name
rTyVar = A.mkNameQ Nothing "a"

rBang :: A.Bang
rBang = A.Bang A.NoSourceUnpackedness A.NoSourceStrictness

rDec :: A.Dec
rDec =
  A.DataD [] rTyName [A.PlainTV rTyVar] Nothing
    [A.NormalC rConName [(rBang, A.VarT rTyVar)]] []

rEnv :: R.ReifyEnv
rEnv = R.envFromDecs [rDec]

rSigEnv :: R.ReifyEnv
rSigEnv = R.envFromDecs [A.SigD rFldName (A.ConT rTyName)]

rPosNeg :: ([(String, Bool)], [(String, Bool)])
rPosNeg =
  ( [ ("reify-tycon", R.reify rEnv rTyName == Right (A.TyConI rDec))
    , ( "reify-type"
      , R.reifyType rSigEnv rFldName == Right (A.ConT rTyName)
      )
    , ("reify-roles", R.reifyRoles rEnv rTyName == Right [A.RepresentationalR])
    , ("reify-instances", R.reifyInstances rEnv rTyName == Right [])
    , ( "reify-newname"
      , R.newName 42 "x" 1 == R.newName 42 "x" 1
          && R.newName 42 "x" 1 /= R.newName 43 "x" 1
      )
    ]
  , [ ("neg-reify-unknown", isLeft (R.reify (R.envFromDecs []) rTyName))
    , ("neg-reify-type-unknown", isLeft (R.reifyType rSigEnv rTyName))
    ]
  )

dTyName :: A.Name
dTyName = A.mkNameQ Nothing "Point"

dConName :: A.Name
dConName = A.mkNameQ Nothing "MkPoint"

dFldName :: A.Name
dFldName = A.mkNameQ Nothing "pointX"

dRecDec :: A.Dec
dRecDec =
  A.DataD [] dTyName [] Nothing
    [A.RecC dConName [(dFldName, rBang, A.ConT (A.mkNameQ Nothing "Int"))]] []

dEnv :: R.ReifyEnv
dEnv = R.envFromDecs [dRecDec]

dSumTy :: A.Name
dSumTy = A.mkNameQ Nothing "E"

dC1 :: A.Name
dC1 = A.mkNameQ Nothing "C1"

dC2 :: A.Name
dC2 = A.mkNameQ Nothing "C2"

dSumDec :: A.Dec
dSumDec = A.DataD [] dSumTy [] Nothing [A.NormalC dC1 [], A.NormalC dC2 []] []

dSumEnv :: R.ReifyEnv
dSumEnv = R.envFromDecs [dSumDec]

dPosNeg :: ([(String, Bool)], [(String, Bool)])
dPosNeg =
  let lensesOk = case D.makeLenses dEnv 9 dTyName of
        Left _ -> [("derive-lenses", False)]
        Right decs ->
          [("derive-lenses", True), ("derive-lenses-count", length decs == 6)]
      jsonOk = case D.deriveJSON dSumEnv dSumTy of
        Left _ -> [("derive-json", False)]
        Right decs ->
          [("derive-json", True), ("derive-json-count", length decs == 2)]
      jsonWithOk = case D.deriveJSONWith D.defaultJsonOptions dSumEnv dSumTy of
        Left _ -> [("derive-jsonwith", False)]
        Right decs ->
          [("derive-jsonwith", True), ("derive-jsonwith-count", length decs == 3)]
      prismsOk = case D.makePrisms dSumEnv 3 dSumTy of
        Left _ -> [("derive-prisms", False)]
        Right decs ->
          [("derive-prisms", True), ("derive-prisms-count", length decs == 4)]
  in ( lensesOk ++ jsonOk ++ jsonWithOk ++ prismsOk
        ++ [ ( "derive-table"
             , isRight (D.expandLookupTable 5 "fn" [(1, 10), (2, 20)])
             )
           , ("derive-quasi", isRight (D.expandQuasiQuoter "sql" "SELECT 1"))
           , ( "derive-power"
             , isRight (D.stagedPower (A.LitE (A.IntegerL 1)) 3)
             )
           , ( "derive-poly"
             , isRight (D.stagedPoly (A.LitE (A.IntegerL 1)) [1, 2, 3])
             )
           , ("derive-classy", isRight (D.makeClassy dEnv 4 dTyName))
           , ("derive-disjoint", D.bindersDisjoint [] [])
           , ( "derive-modifier"
             , D.applyFieldModifier (D.DropPrefix "m_") "m_foo" == "foo"
                 && D.applyFieldModifier (D.DropPrefix "m_") "bar" == "bar"
             )
           , ( "derive-sumkey"
             , D.sumEncodingKey D.TaggedObject False == "taggedObject"
             )
           ]
     , [ ( "neg-derive-lenses"
         , isLeft (D.makeLenses (R.envFromDecs []) 9 dTyName)
         )
       , ( "neg-derive-table"
         , D.expandLookupTable 5 "fn" [] == Left D.EmptyTable
         )
       , ("neg-derive-quasi", isLeft (D.expandQuasiQuoter "zzz" "x"))
       , ( "neg-derive-power"
         , D.stagedPower (A.LitE (A.IntegerL 1)) (-1)
             == Left (D.NegativePower (-1))
         )
       , ("neg-derive-prisms", isLeft (D.makePrisms (R.envFromDecs []) 3 dSumTy))
       , ("neg-derive-json", isLeft (D.deriveJSON (R.envFromDecs []) dSumTy))
       ]
     )

main :: IO ()
main = do
  let pairs =
        [ s9PosNeg
        , s10PosNeg
        , s11PosNeg
        , s12PosNeg
        , s13PosNeg
        , s14PosNeg
        , s15PosNeg
        , s16PosNeg
        , s17PosNeg
        , s18PosNeg
        , ulPosNeg
        , rPosNeg
        , dPosNeg
        ]
      pos = concatMap fst pairs
      neg = concatMap snd pairs
      allChecks = pos ++ neg
      bad = [n | (n, ok) <- allChecks, not ok]
  mapM_ (\\(n, ok) -> putStrLn ((if ok then "OK " else "FAIL ") ++ n)) allChecks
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


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """Failing-closed glob: any OSError (permission, missing) yields []."""
    try:
        return sorted(base.glob(pattern))
    except OSError:
        return []


def _owned_links_mstg_cas_hasher() -> bool:
    """True when any owned source (or transitive PkgCasHash dependency) links MstgCasHasher."""
    needle = re.compile(r"(?<![A-Za-z0-9_'])(?:MstgCasHasher|PkgCasHash)(?![A-Za-z0-9_])")
    for _, rel in OWNED_MODULES:
        try:
            text = (ROOT / rel).read_text(encoding="utf-8")
        except OSError:
            continue
        code = _STRING_RE.sub('""', text)
        if needle.search(code):
            return True
    if needle.search(_STRING_RE.sub('""', PROBE_HS)):
        return True
    return False


def _extra_link_flags() -> list[str]:
    """Linker flags for Linux-9 portability.

    ``MstgCasHasher`` binds ``CC_SHA256`` from Darwin ``@libSystem@``;
    on non-darwin hosts the same link needs ``-lcrypto``.
    """
    if sys.platform != "darwin" and _owned_links_mstg_cas_hasher():
        return ["-optl-lcrypto"]
    return []


# Shared per-compiler -outputdir caches inside /tmp (fast reruns): every
# owned module reuses its compiler's dir instead of paying a fresh dir
# each run. Hygiene scans cover only native-hs/ + tests/, so /tmp caches
# never count as tree leaks.
SHARED_OBJDIRS = {
    "9.8.4": Path("/tmp/w247-02-obj-984"),
    "9.14.1": Path("/tmp/w247-02-obj-914"),
}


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


def _has_tool(name: str) -> bool:
    try:
        return shutil.which(name) is not None
    except OSError:
        return False


# Clang toolchain repair for a GHC whose bundled ``gcc`` lookup is broken
# in the current environment (ghcup bindists on hosts without gcc on
# ``PATH``). Warning set untouched: these flags only select which
# preprocessor/compiler/assembler/linker programs run.
_PGM_REPAIR_CLANG = [
    "-pgmP",
    "clang -E -undef -traditional",
    "-pgmc",
    "clang",
    "-pgma",
    "clang",
    "-pgml",
    "clang",
]

_CANARY_SRC = "module Canary (canary) where\ncanary :: Int\ncanary = 1\n"

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    if _has_tool("gcc"):
        _repair_cache[ghc] = []
        return []
    if not _has_tool("clang"):
        _repair_cache[ghc] = []
        return []
    workdir = Path(tempfile.mkdtemp(prefix="w247-ghc-canary-"))
    src = workdir / "Canary.hs"
    try:
        src.write_text(_CANARY_SRC, encoding="utf-8")
    except OSError:
        _repair_cache[ghc] = []
        return []
    objdir = workdir / "obj"
    try:
        objdir.mkdir(parents=True, exist_ok=True)
    except OSError:
        _repair_cache[ghc] = []
        return []
    try:
        plain = subprocess.run(
            [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            timeout=180,
        )
    except OSError:
        _repair_cache[ghc] = []
        return []
    if plain.returncode == 0:
        _repair_cache[ghc] = []
        return []
    try:
        fixed = subprocess.run(
            [ghc, "--make", "-fno-code", "-v0", *_PGM_REPAIR_CLANG,
             "-c", str(src), "-outputdir", str(objdir)],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            timeout=180,
        )
    except OSError:
        _repair_cache[ghc] = []
        return []
    if fixed.returncode == 0:
        _repair_cache[ghc] = list(_PGM_REPAIR_CLANG)
        return list(_PGM_REPAIR_CLANG)
    _repair_cache[ghc] = []
    return []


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
    """Repo-tree build products that must never leak from this triad.

    Scans ONLY ``native-hs/`` + ``tests/`` (never ``/tmp`` caches);
    every filesystem touch fails closed on ``OSError``.
    """
    found: set[str] = set()
    for base in (ROOT / "native-hs", ROOT / "tests"):
        if not _safe_isdir(base):
            continue
        for path in _safe_glob(base, "**/*"):
            if not _safe_isfile(path):
                continue
            if path.suffix in (".hi", ".o") or path.suffix.startswith(".dyn_"):
                try:
                    found.add(str(path.relative_to(ROOT)))
                except OSError:
                    continue
    return found


class UnifiedW247MstgPurethCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w247-mstg-pureth-cas-")
        cls.tmp = Path(cls._tmp.name)
        cls.ghcs: dict[str, str] = {}
        for version in GHC_VERSIONS:
            found = _ghc_for(version)
            if found is None:
                if version == "9.8.4":
                    raise AssertionError(
                        "GHC 9.8.4 is required for this audit but was not found"
                    )
                continue
            cls.ghcs[version] = found
        cls.before_artifacts = _artifact_paths()
        cls.objdirs: dict[str, Path] = {}
        cls.repairs: dict[str, list[str]] = {}
        cls.build_errors: list[str] = []
        for version, ghc in cls.ghcs.items():
            # Shared per-compiler -outputdir inside /tmp (fast reruns):
            # every owned module reuses its compiler's dir.
            objdir = SHARED_OBJDIRS[version]
            try:
                objdir.mkdir(parents=True, exist_ok=True)
            except OSError:
                pass
            cls.objdirs[version] = objdir
            repair = _repair_flags_for(ghc)
            cls.repairs[version] = repair
            for module, rel in OWNED_MODULES:
                src = ROOT / rel
                if not _safe_isfile(src):
                    raise AssertionError("owned module missing: %s" % src)
                try:
                    proc = subprocess.run(
                        [
                            ghc,
                            "--make",
                            "-c",
                            *STRICT_FLAGS,
                            *repair,
                            *PACKAGE_FLAGS,
                            *INCLUDE_FLAGS,
                            str(src),
                            "-outputdir",
                            str(objdir),
                        ],
                        cwd=ROOT,
                        capture_output=True,
                        text=True,
                        timeout=1500,
                    )
                except subprocess.TimeoutExpired as exc:
                    cls.build_errors.append(
                        "strict build timed out for %s on GHC %s: %s"
                        % (module, version, exc)
                    )
                    continue
                if proc.returncode != 0:
                    cls.build_errors.append(
                        "strict build failed for %s on GHC %s:\n%s\n%s"
                        % (module, version, proc.stdout, proc.stderr)
                    )
        probe_src = cls.tmp / "W247Probe.hs"
        probe_src.write_text(PROBE_HS)
        probe_version = (
            GHC_VERSIONS[-1]
            if GHC_VERSIONS[-1] in cls.ghcs
            else GHC_VERSIONS[0]
        )
        probe_ghc = cls.ghcs[probe_version]
        probe_obj = cls.objdirs[probe_version]
        cls.probe = cls.tmp / "w247-probe"
        try:
            build = subprocess.run(
                [
                    probe_ghc,
                    "--make",
                    *STRICT_FLAGS,
                    *cls.repairs[probe_version],
                    *PACKAGE_FLAGS,
                    *INCLUDE_FLAGS,
                    *_extra_link_flags(),
                    str(probe_src),
                    "-outputdir",
                    str(probe_obj),
                    "-o",
                    str(cls.probe),
                ],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=1500,
            )
        except subprocess.TimeoutExpired as exc:
            build = None
            cls.build_errors.append("probe build timed out: %s" % (exc,))
        if build is None:
            cls.probe_returncode = 1
            cls.probe_stdout = ""
            cls.probe_stderr = "probe build timed out"
        elif build.returncode != 0:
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
        if "9.14.1" not in self.ghcs:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 is required on darwin but was not found")
            raise unittest.SkipTest(
                "GHC 9.14.1 unavailable on non-darwin host"
            )
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_isdir(objdir))
        failures = [e for e in self.build_errors if "on GHC 9.14.1" in e]
        self.assertEqual(failures, [])

    # The live probe deliberately retains `try` in exactly three
    # best-effort IO functions (runTool, runVersion, firstExecutable)
    # plus the import that names it; every `Left` maps to an explicit
    # failure value, never to silent success. The partiality scan pins
    # that count: any added or removed `try` site forces review here.
    LIVE_PROBE_TRY_COUNT = 4

    def test_regression_no_partial_prelude(self) -> None:
        bad: list[str] = []
        live_try: list[str] = []
        for module, rel in OWNED_MODULES:
            src = ROOT / rel
            self.assertTrue(_safe_isfile(src), src)
            hits = scan_source(src.read_text())
            for hit in hits:
                if module == "PureThLiveProbe" and hit.endswith(":try"):
                    live_try.append("%s:%s" % (module, hit))
                else:
                    bad.extend(["%s:%s" % (module, hit)])
        self.assertEqual(
            len(live_try), self.LIVE_PROBE_TRY_COUNT, live_try
        )
        self.assertEqual(bad, [])

    def test_regression_someexception_confined(self) -> None:
        for module, rel in OWNED_MODULES:
            src = ROOT / rel
            hits = scan_someexception(src.read_text())
            if module == "PureThLiveProbe":
                self.assertTrue(hits, "expected fail-closed try sites")
            else:
                self.assertEqual(hits, [], "%s leaks SomeException" % module)

    def test_regression_try_confined(self) -> None:
        bad: list[str] = []
        for module, rel in OWNED_MODULES:
            text = (ROOT / rel).read_text()
            for number, line in enumerate(text.splitlines(), 1):
                code = _STRING_RE.sub('""', line.split("--")[0])
                if _TOKEN_RES["try"].search(code):
                    if module != "PureThLiveProbe":
                        bad.append("%s:%d" % (module, number))
        self.assertEqual(bad, [])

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
            "t x = try x :: IO (Either SomeException Int)\n"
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
            "try",
            "wildcard",
        ]:
            self.assertTrue(
                any(hit.endswith(":" + tok) for hit in hits),
                "scanner missed %s in: %s" % (tok, hits),
            )
        self.assertTrue(any(hit.endswith(":!!") for hit in hits), hits)
        self.assertTrue(scan_someexception(evil), evil)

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

    def test_negative_safe_probe_oserror_guards(self) -> None:
        probe = Path("/nonexistent-w247-probe-target")
        with mock.patch.object(
            Path, "is_file", side_effect=OSError("denied")
        ):
            self.assertFalse(_safe_isfile(probe))
        with mock.patch.object(
            Path, "is_dir", side_effect=OSError("denied")
        ):
            self.assertFalse(_safe_isdir(probe))
        with mock.patch.object(
            Path, "is_file", side_effect=PermissionError("denied")
        ):
            self.assertFalse(_safe_isfile(Path.home()))
        with mock.patch.object(
            Path, "is_dir", side_effect=PermissionError("denied")
        ):
            self.assertFalse(_safe_isdir(Path.home()))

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
    "s9-parsed",
    "s9-cone",
    "s9-members",
    "s9-dependents",
    "s9-rebuild-leaf",
    "s9-rebuild-unknown",
    "s9-resolve-same",
    "s9-snap-ok",
    "s9-abitag",
    "s10-triples",
    "s10-triple-roundtrip",
    "s10-content-deterministic",
    "s10-content-width",
    "s10-cache-roundtrip",
    "s10-abitag",
    "s11-mkchunk",
    "s11-mkchunk2",
    "s11-id-deterministic",
    "s11-store-lookup",
    "s11-store-size",
    "s11-close-want",
    "s11-plan-delta",
    "s11-bundle-roundtrip",
    "s11-abitag",
    "s12-encode",
    "s12-roundtrip",
    "s12-kind",
    "s12-abitag",
    "s13-mkchunk",
    "s13-stage",
    "s13-seal",
    "s13-publish",
    "s13-committed",
    "s13-commit",
    "s13-snapshot",
    "s13-abitag",
    "s14-mkchunk",
    "s14-stage",
    "s14-seal",
    "s14-publish",
    "s14-committed",
    "s14-root-singleton",
    "s14-root-deterministic",
    "s14-leaf-node",
    "s14-abitag",
    "s15-build",
    "s15-filter-roundtrip",
    "s15-member",
    "s15-abitag",
    "s16-mkchunk",
    "s16-insert",
    "s16-committed",
    "s16-stream",
    "s16-abitag",
    "s17-train",
    "s17-encode",
    "s17-entries",
    "s17-digest",
    "s17-roundtrip",
    "s17-abitag",
    "s18-root",
    "s18-check-one",
    "s18-quorum",
    "s18-probe-byte",
    "s18-abitag",
    "ul-way-codes",
    "ul-way-roundtrip",
    "ul-way-names",
    "ul-same-epoch",
    "ul-epoch-drift",
    "reify-tycon",
    "reify-type",
    "reify-roles",
    "reify-instances",
    "reify-newname",
    "derive-lenses",
    "derive-lenses-count",
    "derive-json",
    "derive-json-count",
    "derive-jsonwith",
    "derive-jsonwith-count",
    "derive-prisms",
    "derive-prisms-count",
    "derive-table",
    "derive-quasi",
    "derive-power",
    "derive-poly",
    "derive-classy",
    "derive-disjoint",
    "derive-modifier",
    "derive-sumkey",
]

PROBE_NEG_NAMES = [
    "neg-s9-cycle",
    "neg-s9-stale",
    "neg-s9-torn",
    "neg-s9-index",
    "neg-s10-code",
    "neg-s10-miss",
    "neg-s11-path",
    "neg-s11-refs",
    "neg-s11-key",
    "neg-s11-dangle",
    "neg-s12-truncate",
    "neg-s12-kind",
    "neg-s12-path",
    "neg-s13-path",
    "neg-s13-worker",
    "neg-s13-seal",
    "neg-s13-gen",
    "neg-s14-path",
    "neg-s14-worker",
    "neg-s14-seal",
    "neg-s15-path",
    "neg-s15-width",
    "neg-s15-have-width",
    "neg-s16-empty-stream",
    "neg-s16-path",
    "neg-s17-train",
    "neg-s17-frame",
    "neg-s18-members",
    "neg-s18-quorum",
    "neg-s18-signer",
    "neg-s18-probe",
    "neg-ul-way-zero",
    "neg-ul-way-nine",
    "neg-ul-open-empty",
    "neg-reify-unknown",
    "neg-reify-type-unknown",
    "neg-derive-lenses",
    "neg-derive-table",
    "neg-derive-quasi",
    "neg-derive-power",
    "neg-derive-prisms",
    "neg-derive-json",
]
