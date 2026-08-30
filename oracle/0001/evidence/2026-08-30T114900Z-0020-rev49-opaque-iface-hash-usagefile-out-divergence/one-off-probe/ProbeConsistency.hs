module Main where

import GHC
import GHC.Driver.Session
import GHC.Driver.Env
import GHC.Driver.Monad
import GHC.Iface.Binary
import GHC.Unit.Module.ModIface
import GHC.Utils.Fingerprint
import GHC.Iface.Recomp.Binary (computeFingerprint, putNameLiterally)
import GHC.Types.Annotations (AnnTarget(..))
import GHC.Types.Name (occNameString)
import GHC.Iface.Syntax (IfaceAnnotation(..))
import System.Environment
import Numeric (showHex)

libdir :: FilePath
libdir = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/lib/ghc-9.8.4/lib"

fingerprintHex :: Fingerprint -> String
fingerprintHex (Fingerprint w1 w2) = pad w1 ++ pad w2
  where
    pad w =
      let s = showHex w ""
      in replicate (16 - length s) '0' ++ s

main :: IO ()
main = do
  args <- getArgs
  case args of
    [p1, p2] -> runGhc (Just libdir) $ do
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
            m1 = mi_mod_hash (mi_final_exts i1)
            m2 = mi_mod_hash (mi_final_exts i2)
        putStrLn $ "iface_hash equal: " ++ show (h1 == h2)
        putStrLn $ "iface_hash1: " ++ fingerprintHex h1
        putStrLn $ "iface_hash2: " ++ fingerprintHex h2
        putStrLn $ "mod_hash equal: " ++ show (m1 == m2)
        putStrLn $ "src_hash equal: " ++ show (mi_src_hash i1 == mi_src_hash i2)
        putStrLn $ "usages equal: " ++ show (mi_usages i1 == mi_usages i2)
        putStrLn $ "deps equal: " ++ show (mi_deps i1 == mi_deps i2)
        putStrLn $ "hpc equal: " ++ show (mi_hpc i1 == mi_hpc i2)
        putStrLn $ "usages lens: " ++ show (length (mi_usages i1), length (mi_usages i2))
        putStrLn $ "anns lens: " ++ show (length (mi_anns i1), length (mi_anns i2))
        let moduleAnns i =
              [ value
              | IfaceAnnotation target value <- mi_anns i
              , case target of
                  ModuleTarget _ -> True
                  NamedTarget occ -> occNameString occ == "module"
              ]
            recomputed i = do
              let mh = mi_mod_hash (mi_final_exts i)
              computeFingerprint putNameLiterally
                   ( mh
                   , mi_src_hash i
                   , moduleAnns i
                   , mi_usages i
                   , mi_deps i
                   , mi_hpc i
                   )
        r1 <- recomputed i1
        r2 <- recomputed i2
        putStrLn $ "moduleAnns lens: " ++ show (length (moduleAnns i1), length (moduleAnns i2))
        putStrLn $ "recomputed1: " ++ fingerprintHex r1
        putStrLn $ "recomputed2: " ++ fingerprintHex r2
        putStrLn $ "recomputed equal: " ++ show (r1 == r2)
        putStrLn $ "recomputed1 matches stored1: " ++ show (r1 == h1)
        putStrLn $ "recomputed2 matches stored2: " ++ show (r2 == h2)
        fu1 <- computeFingerprint putNameLiterally (mi_usages i1)
        fu2 <- computeFingerprint putNameLiterally (mi_usages i2)
        fd1 <- computeFingerprint putNameLiterally (mi_deps i1)
        fd2 <- computeFingerprint putNameLiterally (mi_deps i2)
        fa1 <- computeFingerprint putNameLiterally (moduleAnns i1)
        fa2 <- computeFingerprint putNameLiterally (moduleAnns i2)
        putStrLn $ "usages fp equal: " ++ show (fu1 == fu2)
        putStrLn $ "deps fp equal: " ++ show (fd1 == fd2)
        putStrLn $ "moduleAnns fp equal: " ++ show (fa1 == fa2)
        putStrLn $ "usages fp1: " ++ fingerprintHex fu1
        putStrLn $ "usages fp2: " ++ fingerprintHex fu2
        putStrLn $ "deps fp1: " ++ fingerprintHex fd1
        putStrLn $ "deps fp2: " ++ fingerprintHex fd2
    _ -> putStrLn "usage: Probe hi1 hi2"
