{-# LANGUAGE RecordWildCards #-}
-- SPDX-License-Identifier: Apache-2.0
-- Inventory $out hash tokens in UsageFile vs elsewhere; recompute iface_hash with
-- UsageFile-only subst; report mi_mod_hash (ABI) vs mi_iface_hash.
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
import Data.List (isPrefixOf, isInfixOf, tails)
import Data.Maybe (mapMaybe)

fingerprintHex :: Fingerprint -> String
fingerprintHex (Fingerprint w1 w2) =
  let pad w = let s = showHex w "" in replicate (16 - length s) '0' ++ s
  in pad w1 ++ pad w2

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

usageFiles :: Maybe IfaceSelfRecomp -> [(String, String)]
usageFiles Nothing = []
usageFiles (Just IfaceSelfRecomp{mi_sr_usages=us}) =
  [ (unpackFS p, fingerprintHex h) | UsageFile p h _ <- us ]

countTok :: String -> [String] -> Int
countTok tok = length . filter (tok `isInfixOf`)

main :: IO ()
main = do
  args <- getArgs
  let (pHi, baseHash, checkHash) = case args of
        [a,b,c] -> (a,b,c)
        _ -> error "usage: ProbePathSitesAndHashes hi baseHash checkHash"
  runGhc (Just libdir) $ do
    dflags0 <- getSessionDynFlags
    _ <- setSessionDynFlags dflags0
    env <- getSession
    let nc = hsc_NC env
        profile = targetProfile dflags0
    liftIO $ do
      iface <- readBinIface profile nc IgnoreHiWay QuietBinIFace pHi
      let abi = mi_mod_hash iface
          ifaceH = mi_iface_hash iface
          sr = mi_self_recomp_info iface
          d = mi_deps iface
          ufs = map fst (usageFiles sr)
          sr_restore = mapSelfRecompUsages (substUsageFileHash baseHash checkHash) sr
          sr_neg = mapSelfRecompUsages (substUsageFileHash baseHash "deadbeefdeadbeefdeadbeefdeadbeef") sr
          r_as_is = computeFingerprint putNameLiterally (abi, sr, d)
          r_restore = computeFingerprint putNameLiterally (abi, sr_restore, d)
          r_neg = computeFingerprint putNameLiterally (abi, sr_neg, d)
          -- deps dependent files
          depFiles = mapMaybe (\u -> case u of
            UsageFile p _ _ -> Just (unpackFS p)
            _ -> Nothing) (maybe [] mi_sr_usages sr)
      putStrLn $ "stored_abi_mod_hash=" ++ fingerprintHex abi
      putStrLn $ "stored_iface_hash=" ++ fingerprintHex ifaceH
      putStrLn $ "recompute_iface_as_is=" ++ fingerprintHex r_as_is
      putStrLn $ "recompute_iface_usagefile_restore_check_out=" ++ fingerprintHex r_restore
      putStrLn $ "recompute_iface_usagefile_neg=" ++ fingerprintHex r_neg
      putStrLn $ "iface_as_is_matches_stored=" ++ show (r_as_is == ifaceH)
      putStrLn $ "usagefile_restore_matches_stored_iface=" ++ show (r_restore == ifaceH)
      putStrLn $ "usagefile_neg_matches_stored_iface=" ++ show (r_neg == ifaceH)
      putStrLn $ "usagefile_paths=" ++ show ufs
      putStrLn $ "usagefile_baseline_tok_n=" ++ show (countTok baseHash ufs)
      putStrLn $ "usagefile_check_tok_n=" ++ show (countTok checkHash ufs)
      putStrLn $ "n_usagefiles=" ++ show (length ufs)
  where
    libdir = "/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14/lib"
