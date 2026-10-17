-- SPDX-License-Identifier: Apache-2.0
-- | Embedded vectors for 'PruneCore' (base only).
--
-- Covers: reachable/unreachable shadowing (last-match-wins on
-- duplicate keys plus an unreachable same-prefix binding that must
-- still drop), cycle termination, bad-CRC refusal for STORED and
-- DEFLATED entries, alias refusal, empty-roots refusal, and the
-- metadata-only rule: unreachable 'Payload' entries always keep
-- with @payload-byte-identical@ (even when a reachable binding
-- shares the name), while keep/drop by reachability applies only
-- to 'MetadataBinding'/'MetadataStaticDef' records.
-- Exit non-zero on any unexpected verdict.
--
-- Pinned toolchain identity: GHC 9.14
-- (binary sha256 4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483)
-- with provisioned boot package base-4.22.0.0 only. No cabal, no
-- extra packages, no handwritten FFI.
module Main (main) where

import Data.Word (Word32)
import PruneCore
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  hPutStrLn stderr ("FAIL " ++ name)
  exitFailure

mkEntry :: EntryKind -> String -> Bool -> Entry
mkEntry kind name compressed =
  Entry { entryName = name, entryKind = kind, entrySize = 10
        , entryCrc32 = 0x12345678 :: Word32
        , entryCompressed = compressed
        }

-- | Roots reach A -> B -> C; D is unreachable despite sharing the
-- "mod." prefix (shadowing); the duplicate B row resolves
-- last-match-wins so C (not the shadowed Z) is reached.
shadowRefs :: RefMap
shadowRefs =
  [ ("A", ["B"])
  , ("B", ["Z"])
  , ("B", ["C"])
  , ("C", [])
  , ("D", [])
  ]

-- | Static-arg edges resolve last-match-wins: S last points at Y,
-- so reaching S pulls Y, never the shadowed X.
shadowStatics :: StaticDefs
shadowStatics = [("S", ["X"]), ("S", ["Y"])]

staticRefs :: RefMap
staticRefs =
  [ ("A", ["S"])
  , ("S", [])
  , ("X", [])
  , ("Y", [])
  ]

main :: IO ()
main = do
  -- Reachable set with shadowing: last-match B wins, Z dropped.
  check "shadow-reach"
    (reachableSet (Roots ["A"]) shadowRefs [] == Right ["A", "B", "C"])
  -- Static last-match shadowing: S pulls Y, not X.
  check "static-shadow-reach"
    (reachableSet (Roots ["A"]) staticRefs shadowStatics
      == Right ["A", "S", "Y"])
  -- Cycle terminates with both members reached.
  check "cycle-terminates"
    (reachableSet (Roots ["A"]) [("A", ["B"]), ("B", ["A"])] []
      == Right ["A", "B"])
  -- Self-loop terminates.
  check "self-loop-terminates"
    (reachableSet (Roots ["A"]) [("A", ["A"])] [] == Right ["A"])
  -- Missing transitive ref refuses instead of silently dropping.
  check "missing-ref-refuses"
    (reachableSet (Roots ["A"]) [("A", ["Ghost"])] []
      == Left (RefusalMissingRef "Ghost"))
  -- Empty roots refuses.
  check "empty-roots-refuses"
    (reachableSet (Roots []) shadowRefs [] == Left RefusalEmptyRoots)
  -- Bad CRC refuses for STORED and DEFLATED alike, naming both.
  -- Payload-kind entries refuse too: corrupt bytes are never
  -- silently repacked, even when the payload would keep verbatim.
  let badEntries =
        [ (mkEntry Payload "a.class" False, CrcMismatch)
        , (mkEntry Payload "b.class" True, CrcMismatch)
        , (mkEntry Payload "c.class" True, CrcOk)
        ]
  check "bad-crc-refuses-both-methods"
    (checkCrcs badEntries == Left (RefusalBadCrc ["a.class", "b.class"]))
  check "bad-crc-prune-refuses"
    (pruneDecision "s.jar" "d.jar" [] (Roots ["A"]) shadowRefs [] badEntries
      == Left (RefusalBadCrc ["a.class", "b.class"]))
  -- Alias refusal: dest aliases source.
  check "alias-refuses"
    (checkIdentity "a.jar" "b.jar" [("b.jar", "a.jar")]
      == Left (RefusalAliasIdentity "a.jar"))
  check "alias-chain-refuses"
    (checkIdentity "a.jar" "c.jar" [("a.jar", "b.jar"), ("b.jar", "c.jar")]
      == Left (RefusalAliasIdentity "a.jar"))
  check "distinct-paths-pass"
    (checkIdentity "a.jar" "d.jar" [("b.jar", "a.jar")] == Right ())
  -- Full decision over metadata records: A root-kept, B/C
  -- transitively kept, D dropped.
  let entries =
        [ (mkEntry MetadataBinding "A" True, CrcOk)
        , (mkEntry MetadataBinding "B" True, CrcOk)
        , (mkEntry MetadataBinding "C" False, CrcOk)
        , (mkEntry MetadataBinding "D" True, CrcOk)
        ]
      want =
        [ Decision "A" True "root-member"
        , Decision "B" True "transitively-reachable"
        , Decision "C" True "transitively-reachable"
        , Decision "D" False "unreachable-from-roots"
        ]
  check "prune-decision"
    (pruneDecision "s.jar" "d.jar" [] (Roots ["A"]) shadowRefs [] entries
      == Right want)
  -- Metadata-only rule: unreachable Payload entries keep
  -- byte-identical. "B" names a reachable binding yet still keeps
  -- as a payload: kind, not name, decides.
  let payloadEntries =
        [ (mkEntry MetadataBinding "A" True, CrcOk)
        , (mkEntry Payload "lib/native.so" True, CrcOk)
        , (mkEntry Payload "B" False, CrcOk)
        ]
      payloadWant =
        [ Decision "A" True "root-member"
        , Decision "lib/native.so" True "payload-byte-identical"
        , Decision "B" True "payload-byte-identical"
        ]
  check "payload-unreachable-kept"
    (pruneDecision "s.jar" "d.jar" [] (Roots ["A"]) shadowRefs []
      payloadEntries == Right payloadWant)
  -- Keep/drop by reachability applies only to metadata records:
  -- unreachable binding and static-def entries still drop.
  let metaEntries =
        [ (mkEntry MetadataBinding "A" True, CrcOk)
        , (mkEntry MetadataBinding "D" True, CrcOk)
        , (mkEntry MetadataStaticDef "S" True, CrcOk)
        ]
      metaWant =
        [ Decision "A" True "root-member"
        , Decision "D" False "unreachable-from-roots"
        , Decision "S" False "unreachable-from-roots"
        ]
  check "metadata-unreachable-dropped"
    (pruneDecision "s.jar" "d.jar" [] (Roots ["A"]) shadowRefs []
      metaEntries == Right metaWant)
  -- Decision with empty roots refuses.
  check "prune-empty-roots-refuses"
    (pruneDecision "s.jar" "d.jar" [] (Roots []) shadowRefs [] entries
      == Left RefusalEmptyRoots)
  -- Decision with aliased source/destination refuses.
  check "prune-alias-refuses"
    (pruneDecision "s.jar" "s.jar" [] (Roots ["A"]) shadowRefs [] entries
      == Left (RefusalAliasIdentity "s.jar"))
  putStrLn "ALL PRUNE-CORE CHECKS PASSED"
