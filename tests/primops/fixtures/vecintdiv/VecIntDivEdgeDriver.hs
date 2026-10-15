-- SPDX-License-Identifier: Apache-2.0
-- | Edge-case TSV oracle driver (base only, no vector primops).
--
-- Runnable on any native target: prints one TSV row per edge lane per
-- salt (the @(q, r)@ columns are the differential oracle for the JVM
-- vector edge probes in 'VecIntDivEdgeVector'), plus one row per
-- zero-divisor refusal probe (the @(q, r)@ columns carry the frozen
-- refusal shape @REFUSE \/ ArithmeticException@). Every row-set is
-- self-checked (modular identity, exact identity except @MIN/-1@,
-- truncation properties) and the run aborts on the first failure, so
-- a complete TSV implies a self-consistent oracle.
--
-- The vector probes and the febuild entry that consume this oracle
-- are blocked-on-producer-adoption; this driver is not.
--
-- stderr self-tests (no TSV change): 'selftestNormalize' pins the
-- JVM-lane width-normalization boundary ('normalizeJvmLane'),
-- 'selftestDiff' proves the wired q/r+lane discriminator ('diffEdge')
-- agrees with this oracle on every row-set, accepts raw signed JVM
-- lanes (including @-1@ for unsigned MAX), and reports single-lane
-- and count corruptions exactly.
module Main (main) where

import Data.List (intercalate)
import System.IO (hPutStrLn, stderr)
import VecIntDivEdgeModel
import VecIntDivScalarModel

main :: IO ()
main = do
  putStrLn "set\tkind\twidth\tsigned\tlanes\tsalt\tlane\tx\ty\tq\tr\tnote"
  mapM_ emitSalt edgeSalts
  mapM_ emitRefusals kinds
  hPutStrLn stderr ("edge-oracle-ok lanes=" ++ show laneCount
    ++ " refusals=" ++ show refusalCount)
  mapM_ selftestEntry [0, 1, 23, 24, 95, 96, 500, 12345]
  selftestNormalize
  mapM_ (\(k, set, salt) -> selftestDiff k set salt) diffCases
  hPutStrLn stderr ("diff-ok rowsets=" ++ show (length diffCases))
  where
    laneCount = sum [ kLanes k | _ <- edgeSalts, _ <- edgeSets, k <- kinds ]
    refusalCount = sum [ length (refusalProbes k) | k <- kinds ]
    diffCases = [ (k, set, salt)
                | salt <- edgeSalts, set <- edgeSets, k <- kinds ]

emitSalt :: Integer -> IO ()
emitSalt salt = mapM_ (emitSet salt) edgeSets

emitSet :: Integer -> EdgeSet -> IO ()
emitSet salt set = mapM_ (emitKind salt set) kinds

emitKind :: Integer -> EdgeSet -> Kind -> IO ()
emitKind salt set k =
  let (xs, ys) = edgeRows k set salt
      (qs, rs) = expectQuotRem k xs ys
      ctx = edgeSetName set ++ "/" ++ kName k ++ "/salt " ++ show salt
  in if checkIdentity k xs ys qs rs
        && checkExactIdentity k xs ys qs rs
        && checkTruncProps k xs ys qs rs
       then mapM_ (emitLane salt set k xs ys qs rs) [0 .. kLanes k - 1]
       else error ("edge self-check failed: " ++ ctx)

emitLane :: Integer -> EdgeSet -> Kind
  -> [Integer] -> [Integer] -> [Integer] -> [Integer] -> Int -> IO ()
emitLane salt set k xs ys qs rs i =
  putStrLn (intercalate "\t" [ edgeSetName set
                    , kName k
                    , show (kWidth k)
                    , show (kSigned k)
                    , show (kLanes k)
                    , show salt
                    , show i
                    , show (xs !! i)
                    , show (ys !! i)
                    , show (qs !! i)
                    , show (rs !! i)
                    , note
                    ])
  where
    note = case set of
      MinNeg1 | kSigned k -> "MIN/-1"
      MinNeg1 -> "MAX/1"
      Singleton | i == singletonLane k salt -> "probe-lane"
      Singleton -> ""
      _ -> ""

-- | One row per refusal probe. @(x, y)@ is the probed dividend lane
-- and the zero divisor (lane 0's dividend when every lane is zero);
-- @(q, r)@ is the frozen refusal shape: the JVM helper throws
-- @ArithmeticException@ synchronously after scanning every divisor
-- lane, and exact-kind rejection precedes the scan.
emitRefusals :: Kind -> IO ()
emitRefusals k = mapM_ emitProbe (refusalProbes k)
  where
    emitProbe (name, j) =
      let lane = if j < 0 then -1 else j
          x = refusalDividend k (if j < 0 then 0 else j)
      in putStrLn (intercalate "\t" [ "refusal"
                            , kName k
                            , show (kWidth k)
                            , show (kSigned k)
                            , show (kLanes k)
                            , "0"
                            , show lane
                            , show x
                            , "0"
                            , "REFUSE"
                            , "ArithmeticException"
                            , name ++ ";scan-all-lanes-first;kind-reject-precedes"
                            ])

-- | Entry-mapping self-test (stderr): split @n@, rebuild the rows,
-- and report the checksum the febuild entry must return for @n@.
selftestEntry :: Integer -> IO ()
selftestEntry n =
  let (ki, set, salt) = entrySplit n
      k = kinds !! ki
      (xs, ys) = edgeRows k set salt
      (qs, rs) = expectQuotRem k xs ys
  in hPutStrLn stderr ("entry n=" ++ show n
       ++ " kind=" ++ kName k
       ++ " set=" ++ edgeSetName set
       ++ " salt=" ++ show salt
       ++ " csum=" ++ show (entryChecksum k qs rs))

-- | Kind lookup by 'kName' for the normalization pins (aborts on an
-- unknown name so a renamed kind fails LOUD, never silently).
kindByName :: String -> Kind
kindByName n = case [ k | k <- kinds, kName k == n ] of
  [k] -> k
  _ -> error ("unknown kind: " ++ n)

-- | Width-normalization boundary self-test (stderr): pin the raw
-- JVM @long@ to canonical 'Integer' mapping, including the all-bits
-- boundary (@-1@ -> unsigned MAX, signed @-1@) and the
-- zero-vs-sign-extension agreement on narrow lanes. Aborts on the
-- first deviation.
selftestNormalize :: IO ()
selftestNormalize =
  let cases =
        [ ("Word64X8", -1, 18446744073709551615)
        , ("Int64X8", -1, -1)
        , ("Word32X4", -1, 4294967295)
        , ("Int32X4", -1, -1)
        , ("Word16X8", -1, 65535)
        , ("Int16X8", -1, -1)
        , ("Word8X16", -1, 255)
        , ("Int8X16", -1, -1)
        , ("Int8X16", 255, -1)
        , ("Word8X16", 255, 255)
        , ("Word64X8", 0, 0)
        , ("Int64X8", 0, 0)
        ]
      bad = [ (name, v, got, want)
            | (name, v, want) <- cases
            , let got = normalizeJvmLane (kindByName name) v
            , got /= want
            ]
  in if null bad
       then hPutStrLn stderr ("normalize-ok cases=" ++ show (length cases))
       else error ("normalize self-test failed: " ++ show bad)

-- | Discriminator self-test (stderr) for one @(kind, set, salt)@: the
-- oracle agrees with itself through 'diffEdge', agrees again when the
-- observed lanes arrive as raw signed JVM @long@s ('toSigned64',
-- which renders unsigned-64 MAX as @-1@), a single corrupted @q@
-- lane and a single corrupted @r@ lane each surface exactly once with
-- the right position and op, and a short lane list surfaces as a
-- count mismatch. Aborts on the first deviation. Corruption adds one
-- mod @2^w@, which always differs from the oracle lane.
selftestDiff :: Kind -> EdgeSet -> Integer -> IO ()
selftestDiff k set salt =
  let (xs, ys) = edgeRows k set salt
      (qs, rs) = expectQuotRem k xs ys
      n = kLanes k
      ctx = edgeSetName set ++ "/" ++ kName k ++ "/salt " ++ show salt
      -- Total spine projections: edge rows always carry kLanes >= 1
      -- lanes, so the empty cases are impossible; they abort loudly
      -- instead of defaulting (no partial head/tail/last/init).
      emptyLanes which = error ("diff self-test: empty " ++ which ++ " lanes (" ++ ctx ++ ")")
      qHead = case qs of (h : _) -> h; [] -> emptyLanes "q"
      qTail = case qs of (_ : t) -> t; [] -> emptyLanes "q"
      qInit = case reverse qs of (_ : t) -> reverse t; [] -> emptyLanes "q"
      rLast = case reverse rs of (l : _) -> l; [] -> emptyLanes "r"
      rInit = case reverse rs of (_ : t) -> reverse t; [] -> emptyLanes "r"
      q0bad = canonical k (qHead + 1)
      rNbad = canonical k (rLast + 1)
      checks =
        [ ("self", diffEdge k set salt qs rs, [])
        , ("self-raw", diffEdge k set salt
             (map toSigned64 qs) (map toSigned64 rs), [])
        , ("q-lane0", diffEdge k set salt (q0bad : qTail) rs,
            [LaneMismatch 0 True qHead q0bad])
        , ("r-laneN", diffEdge k set salt qs (rInit ++ [rNbad]),
            [LaneMismatch (n - 1) False rLast rNbad])
        , ("q-count", diffEdge k set salt qInit rs,
            [LaneCountMismatch True n (n - 1)])
        ]
      bad = [ (which, got, want)
            | (which, got, want) <- checks, got /= want ]
  in if null bad
       then return ()
       else error ("diff self-test failed (" ++ ctx ++ "): " ++ show bad)
