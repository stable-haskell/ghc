{-# LANGUAGE RecordWildCards #-}
-- SPDX-License-Identifier: Apache-2.0
-- Read-only write-site probe (9.14): restore check $out into UsageFile paths
-- on a decoded ModIface and recompute iface_hash.
module Main where

import GHC
import GHC.Driver.Session
import GHC.Driver.Env
import GHC.Driver.Monad
import GHC.Iface.Binary
import GHC.Unit.Module.ModIface
import GHC.Unit.Module.Deps
import GHC.Utils.Fingerprint
import GHC.Iface.Recomp.Binary (computeFingerprint, putNameLiterally)
import GHC.Iface.Recomp.Types (IfaceSelfRecomp(..))
import GHC.Data.FastString (mkFastString, unpackFS)
import System.Environment (getArgs)
import Numeric (showHex)
import Data.List (isPrefixOf)

fingerprintHex :: Fingerprint -> String
fingerprintHex (Fingerprint w1 w2) =
  let pad w = let s = showHex w "" in replicate (16 - length s) '0' ++ s
  in pad w1 ++ pad w2

-- Replace every occurrence of old store-hash token in a path string.
substHashToken :: String -> String -> String -> String
substHashToken old new = go
  where
    n = length old
    go xs
      | null xs = []
      | old `isPrefixOf` xs = new ++ go (drop n xs)
      | (c:cs) <- xs = c : go cs
      | otherwise = []

substUsageFileHash :: String -> String -> Usage -> Usage
substUsageFileHash old new (UsageFile p h l) =
  UsageFile (mkFastString (substHashToken old new (unpackFS p))) h l
substUsageFileHash _ _ u = u

mapSelfRecompUsages :: (Usage -> Usage) -> Maybe IfaceSelfRecomp -> Maybe IfaceSelfRecomp
mapSelfRecompUsages _ Nothing = Nothing
mapSelfRecompUsages f (Just sr@IfaceSelfRecomp{mi_sr_usages=us}) =
  Just sr{mi_sr_usages = map f us}

usageFiles :: Maybe IfaceSelfRecomp -> [(String, String, Maybe String)]
usageFiles Nothing = []
usageFiles (Just IfaceSelfRecomp{mi_sr_usages=us}) =
  [ (unpackFS p, fingerprintHex h, l) | UsageFile p h l <- us ]

countHashInUsages :: String -> Maybe IfaceSelfRecomp -> Int
countHashInUsages tok sr =
  length [ () | (p, _, _) <- usageFiles sr, tok `isInfixOf` p ]
  where
    isInfixOf needle hay = any (isPrefixOf needle) (tails hay)
    tails [] = [[]]
    tails xs@(_:ys) = xs : tails ys

main :: IO ()
main = do
  -- argv: baseline.hi check.hi baseline_out_hash check_out_hash [neg_hash]
  args <- getArgs
  let (p1, p2, baseHash, checkHash, negHash) = case args of
        [a,b,c,d] -> (a,b,c,d,"deadbeefdeadbeefdeadbeefdeadbeef")
        [a,b,c,d,e] -> (a,b,c,d,e)
        _ -> error "usage: ProbeWriteSiteUsageOutRestore baseline.hi check.hi baseHash checkHash [negHash]"
  runGhc (Just libdir) $ do
    dflags0 <- getSessionDynFlags
    _ <- setSessionDynFlags dflags0
    env <- getSession
    let nc = hsc_NC env
        profile = targetProfile dflags0
    liftIO $ do
      i1 <- readBinIface profile nc IgnoreHiWay QuietBinIFace p1
      i2 <- readBinIface profile nc IgnoreHiWay QuietBinIFace p2
      let h1 = mi_iface_hash i1
          h2 = mi_iface_hash i2
          mh1 = mi_mod_hash i1
          mh2 = mi_mod_hash i2
          sr1 = mi_self_recomp_info i1
          sr2 = mi_self_recomp_info i2
          d1 = mi_deps i1
          d2 = mi_deps i2
          -- Restore check $out into check iface UsageFiles (baseline→check)
          sr2_restore = mapSelfRecompUsages (substUsageFileHash baseHash checkHash) sr2
          -- Controls
          sr2_neg = mapSelfRecompUsages (substUsageFileHash baseHash negHash) sr2
          sr1_to_check = mapSelfRecompUsages (substUsageFileHash baseHash checkHash) sr1
          sr2_identity = mapSelfRecompUsages (substUsageFileHash baseHash baseHash) sr2
          r1 = computeFingerprint putNameLiterally (mh1, sr1, d1)
          r2 = computeFingerprint putNameLiterally (mh2, sr2, d2)
          r2_restore = computeFingerprint putNameLiterally (mh2, sr2_restore, d2)
          r2_neg = computeFingerprint putNameLiterally (mh2, sr2_neg, d2)
          r1_to_check = computeFingerprint putNameLiterally (mh1, sr1_to_check, d1)
          r2_identity = computeFingerprint putNameLiterally (mh2, sr2_identity, d2)
      putStrLn $ "stored_baseline=" ++ fingerprintHex h1
      putStrLn $ "stored_check=" ++ fingerprintHex h2
      putStrLn $ "recompute_baseline_as_is=" ++ fingerprintHex r1
      putStrLn $ "recompute_check_as_is=" ++ fingerprintHex r2
      putStrLn $ "recompute_check_restore_check_out=" ++ fingerprintHex r2_restore
      putStrLn $ "recompute_check_neg_hash_subst=" ++ fingerprintHex r2_neg
      putStrLn $ "recompute_baseline_with_check_out_subst=" ++ fingerprintHex r1_to_check
      putStrLn $ "recompute_check_identity_subst=" ++ fingerprintHex r2_identity
      putStrLn $ "baseline_consistent=" ++ show (r1 == h1)
      putStrLn $ "check_as_is_matches_stored_check=" ++ show (r2 == h2)
      putStrLn $ "check_as_is_matches_stored_baseline=" ++ show (r2 == h1)
      putStrLn $ "restore_matches_stored_check=" ++ show (r2_restore == h2)
      putStrLn $ "restore_matches_stored_baseline=" ++ show (r2_restore == h1)
      putStrLn $ "neg_subst_matches_stored_check=" ++ show (r2_neg == h2)
      putStrLn $ "baseline_to_check_subst_matches_stored_check=" ++ show (r1_to_check == h2)
      putStrLn $ "identity_subst_equals_as_is=" ++ show (r2_identity == r2)
      putStrLn $ "check_usage_baseline_hash_n=" ++ show (countHashInUsages baseHash sr2)
      putStrLn $ "check_usage_check_hash_n=" ++ show (countHashInUsages checkHash sr2)
      putStrLn $ "restore_usage_baseline_hash_n=" ++ show (countHashInUsages baseHash sr2_restore)
      putStrLn $ "restore_usage_check_hash_n=" ++ show (countHashInUsages checkHash sr2_restore)
      putStrLn $ "usage_files_check=" ++ show (usageFiles sr2)
      putStrLn $ "usage_files_restore=" ++ show (usageFiles sr2_restore)
  where
    libdir = "/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14/lib"
