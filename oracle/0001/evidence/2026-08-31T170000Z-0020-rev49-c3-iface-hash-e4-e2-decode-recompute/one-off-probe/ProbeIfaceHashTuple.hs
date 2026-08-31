{-# LANGUAGE RecordWildCards #-}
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
import GHC.Data.FastString (unpackFS)
import System.Environment (getArgs)
import Numeric (showHex)

fingerprintHex :: Fingerprint -> String
fingerprintHex (Fingerprint w1 w2) =
  let pad w = let s = showHex w "" in replicate (16 - length s) '0' ++ s
  in pad w1 ++ pad w2

main :: IO ()
main = do
  [p1, p2] <- getArgs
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
          r1 = computeFingerprint putNameLiterally (mh1, sr1, d1)
          r2 = computeFingerprint putNameLiterally (mh2, sr2, d2)
          r_sr1_d2 = computeFingerprint putNameLiterally (mh1, sr1, d2)
          r_sr2_d1 = computeFingerprint putNameLiterally (mh1, sr2, d1)
          r_mh2 = computeFingerprint putNameLiterally (mh2, sr1, d1)
          fp_sr1 = computeFingerprint putNameLiterally sr1
          fp_sr2 = computeFingerprint putNameLiterally sr2
          fp_d1 = computeFingerprint putNameLiterally d1
          fp_d2 = computeFingerprint putNameLiterally d2
          labs i = case mi_self_recomp_info i of
            Nothing -> []
            Just IfaceSelfRecomp{mi_sr_usages=us} ->
              [ (unpackFS p, fingerprintHex h, l)
              | UsageFile p h l <- us ]
          n_usages i = case mi_self_recomp_info i of
            Nothing -> 0
            Just IfaceSelfRecomp{mi_sr_usages=us} -> length us
      putStrLn $ "stored_baseline=" ++ fingerprintHex h1
      putStrLn $ "stored_check=" ++ fingerprintHex h2
      putStrLn $ "recompute_baseline=" ++ fingerprintHex r1
      putStrLn $ "recompute_check=" ++ fingerprintHex r2
      putStrLn $ "baseline_consistent=" ++ show (r1 == h1)
      putStrLn $ "check_consistent=" ++ show (r2 == h2)
      putStrLn $ "mi_mod_hash_equal=" ++ show (mh1 == mh2)
      putStrLn $ "mi_self_recomp_info_fp_equal=" ++ show (fp_sr1 == fp_sr2)
      putStrLn $ "mi_deps_fp_equal=" ++ show (fp_d1 == fp_d2)
      putStrLn $ "mi_deps_equal=" ++ show (d1 == d2)
      putStrLn $ "n_usages_baseline=" ++ show (n_usages i1)
      putStrLn $ "n_usages_check=" ++ show (n_usages i2)
      putStrLn $ "dep_sig_mods_baseline=" ++ show (dep_sig_mods d1)
      putStrLn $ "dep_sig_mods_check=" ++ show (dep_sig_mods d2)
      putStrLn $ "dep_sig_mods_equal=" ++ show (dep_sig_mods d1 == dep_sig_mods d2)
      putStrLn $ "usage_files_baseline=" ++ show (labs i1)
      putStrLn $ "usage_files_check=" ++ show (labs i2)
      putStrLn $ "usage_files_equal=" ++ show (labs i1 == labs i2)
      putStrLn $ "swap_deps_only_matches_check=" ++ show (r_sr1_d2 == h2)
      putStrLn $ "swap_self_recomp_only_matches_check=" ++ show (r_sr2_d1 == h2)
      putStrLn $ "swap_mod_hash_only_matches_check=" ++ show (r_mh2 == h2)
      putStrLn $ "differing_arms=" ++ show
        [ name
        | (name,eq) <-
            [ ("mi_mod_hash", mh1 == mh2)
            , ("mi_self_recomp_info", fp_sr1 == fp_sr2)
            , ("mi_deps", fp_d1 == fp_d2)
            ]
        , not eq
        ]
  where
    libdir = "/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14/lib"
