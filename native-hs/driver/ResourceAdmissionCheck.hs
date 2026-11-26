-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for 'ResourceAdmission' (base only, pure).
--
-- Every vector is a synthetic discovery/snapshot pair: no
-- filesystem, no provider, no execution. Exit non-zero on any
-- unexpected verdict.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall -Werror@, base only.
module Main where

import InstalledResources
  ( DigestRequest (..)
  , DigestSnapshot (..)
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  , ResourceRefusal (..)
  , RefusalCode (..)
  )
import ResourceAdmission
  ( AdmittedDigest (..)
  , AdmittedResources (..)
  , admitResources
  )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

sampleLayout :: InstalledLayout
sampleLayout =
  InstalledLayout
    "/home" "/home/fe" "/home/c.jar" "/home/r.jar" "/home/b.jar"
    "/home/v.jar"
    "/home/rts" "/home/native" "/home/lic" "/home/schema"
    "/home/boot.index" "/home/jdk.txt" "/home/tools.txt"
    "/home/roots.txt" "/home/seeds.txt"
    "/home/producer-seeds.txt"

sampleDiscovery :: DiscoveredResources
sampleDiscovery =
  DiscoveredResources
    sampleLayout
    SearchPathJava
    []
    []
    [ DigestRequest "frontend" "/home/fe" (Just "abc")
    , DigestRequest "compiler.jar snapshot" "/home/c.jar" Nothing
    ]
    ["carrier obligation: production validation elsewhere"]
    []
    []
    []

matchingSnapshots :: [DigestSnapshot]
matchingSnapshots =
  [ DigestSnapshot (DigestRequest "frontend" "/home/fe" (Just "abc")) "abc"
  , DigestSnapshot (DigestRequest "compiler.jar snapshot" "/home/c.jar" Nothing) "def"
  ]

check :: String -> IO Bool -> IO Bool
check name action = do
  ok <- action
  if ok then return True else hPutStrLn stderr ("FAIL: " ++ name) >> return False

-- | Full matching set admits: expected digest verified, snapshot-only
-- observed, obligations carried verbatim.
fullMatchAdmits :: Bool
fullMatchAdmits = case (admitResources sampleDiscovery matchingSnapshots, matchingSnapshots) of
  (Right admitted, [firstSnap, secondSnap]) ->
    admittedDigests admitted == [VerifiedDigest firstSnap, ObservedDigest secondSnap]
      && carriedObligations admitted
        == ["carrier obligation: production validation elsewhere"]
      && installHome (admittedLayout admitted) == "/home"
  _ -> False

-- | A dropped snapshot refuses instead of admitting partial coverage.
droppedSnapshotRefuses :: Bool
droppedSnapshotRefuses =
  case admitResources sampleDiscovery (take 1 matchingSnapshots) of
    Left (ResourceRefusal DigestMismatch "/home/c.jar" _) -> True
    _ -> False

-- | A duplicated snapshot refuses instead of admitting ambiguity.
duplicatedSnapshotRefuses :: Bool
duplicatedSnapshotRefuses =
  case admitResources sampleDiscovery (matchingSnapshots ++ take 1 matchingSnapshots) of
    Left (ResourceRefusal DigestMismatch "/home/fe" _) -> True
    _ -> False

-- | A changed expected digest refuses at admission even though the
-- snapshot set is complete (defense at use time, not checker trust).
changedDigestRefuses :: Bool
changedDigestRefuses =
  let tampered = DigestSnapshot (DigestRequest "frontend" "/home/fe" (Just "abc")) "zzz"
   in case admitResources sampleDiscovery (tampered : drop 1 matchingSnapshots) of
        Left (ResourceRefusal DigestMismatch "/home/fe" _) -> True
        _ -> False

-- | Right path under the wrong role label never satisfies a request.
wrongRoleRefuses :: Bool
wrongRoleRefuses =
  let relabelled =
        DigestSnapshot (DigestRequest "WRONG ROLE" "/home/fe" (Just "abc")) "abc"
   in case admitResources sampleDiscovery (relabelled : drop 1 matchingSnapshots) of
        Left (ResourceRefusal DigestMismatch "/home/fe" _) -> True
        _ -> False

main :: IO ()
main = do
  results <-
    sequence
      [ check "full matching set admits with carried obligations" (return fullMatchAdmits)
      , check "dropped snapshot refuses" (return droppedSnapshotRefuses)
      , check "duplicated snapshot refuses" (return duplicatedSnapshotRefuses)
      , check "changed expected digest refuses" (return changedDigestRefuses)
      , check "right path under wrong role refuses" (return wrongRoleRefuses)
      ]

  if and results then return () else exitFailure
