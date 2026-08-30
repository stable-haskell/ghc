-- SPDX-License-Identifier: Apache-2.0
-- One-off reader (not a framework): recompute GHC 9.8.4 iface_hash and prove
-- UsageFile $out-hash substitution explains check mi_iface_hash.
-- Compile: ghc -package ghc -O0 ProbeIfaceHashUsageOut.hs
-- Against bootstrap libdir matching hiVersion 9084.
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
import GHC.Types.Annotations (AnnTarget(..))
import GHC.Types.Name (occNameString)
import GHC.Iface.Syntax (IfaceAnnotation(..))
import GHC.Data.FastString (mkFastString, unpackFS)
import System.Environment
import Numeric (showHex)

libdir :: FilePath
libdir = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/lib/ghc-9.8.4/lib"

fingerprintHex :: Fingerprint -> String
fingerprintHex (Fingerprint w1 w2) = pad w1 ++ pad w2
  where
    pad w = let s = showHex w "" in replicate (16 - length s) '0' ++ s

substOut :: String -> String -> Usage -> Usage
substOut old new (UsageFile p h l) =
  let s = unpackFS p
      s' = go s
      go xs
        | take (length old) xs == old = new ++ go (drop (length old) xs)
        | (c:cs) <- xs = c : go cs
        | otherwise = []
  in UsageFile (mkFastString s') h l
substOut _ _ u = u

moduleAnns i =
  [ value
  | IfaceAnnotation target value <- mi_anns i
  , case target of
      ModuleTarget _ -> True
      NamedTarget occ -> occNameString occ == "module"
  ]

main :: IO ()
main = do
  [p1, p2, old, new] <- getArgs
  runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    _ <- setSessionDynFlags dflags
    env <- getSession
    let nc = hsc_NC env
        profile = targetProfile dflags
    liftIO $ do
      i1 <- readBinIface profile nc IgnoreHiWay QuietBinIFace p1
      i2 <- readBinIface profile nc IgnoreHiWay QuietBinIFace p2
      let h1 = mi_iface_hash (mi_final_exts i1)
          h2 = mi_iface_hash (mi_final_exts i2)
          usages1 = mi_usages i1
          usages2 = mi_usages i2
          usages1' = map (substOut old new) usages1
          recomputed usages i = do
            let mh = mi_mod_hash (mi_final_exts i)
            computeFingerprint putNameLiterally
              (mh, mi_src_hash i, moduleAnns i, usages, mi_deps i, mi_hpc i)
      r_as_is <- recomputed usages2 i2
      r_subst <- recomputed usages1' i1
      r_base <- recomputed usages1 i1
      putStrLn $ "stored_baseline=" ++ fingerprintHex h1
      putStrLn $ "stored_check=" ++ fingerprintHex h2
      putStrLn $ "recompute_baseline=" ++ fingerprintHex r_base
      putStrLn $ "recompute_check_as_is=" ++ fingerprintHex r_as_is
      putStrLn $ "recompute_baseline_usages_with_check_out_subst=" ++ fingerprintHex r_subst
      putStrLn $ "baseline_consistent=" ++ show (r_base == h1)
      putStrLn $ "check_inconsistent=" ++ show (r_as_is /= h2)
      putStrLn $ "subst_matches_check_stored=" ++ show (r_subst == h2)
      putStrLn $ "usages_byte_equal=" ++ show (usages1 == usages2)
      let files us = [ unpackFS p | UsageFile p _ _ <- us ]
      putStrLn $ "files_baseline=" ++ show (files usages1)
      putStrLn $ "files_check=" ++ show (files usages2)
      putStrLn $ "files_subst=" ++ show (files usages1')
