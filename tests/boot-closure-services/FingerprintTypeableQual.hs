-- SPDX-License-Identifier: Apache-2.0
-- Boot-closure qualification: GHC.Fingerprint and Data.Typeable end to end.
-- Standalone Main --io program (module Main); compile this file alone.
module Main (main) where

import Data.Typeable (eqT, splitTyConApp, tyConModule, tyConName, tyConPackage, typeOf, typeRepFingerprint, (:~:)(..))
import GHC.Fingerprint (fingerprint0, fingerprintFingerprints, fingerprintString)

main :: IO ()
main = do
  putStrLn ("FP-FINGERPRINT fingerprint0=" ++ show fingerprint0)
  putStrLn ("FP-FINGERPRINT empty=" ++ show (fingerprintString ""))
  putStrLn ("FP-FINGERPRINT abc=" ++ show (fingerprintString "abc"))
  putStrLn ("FP-FINGERPRINT nul=" ++ show (fingerprintString "a\0b"))
  putStrLn ("FP-FINGERPRINT lambda=" ++ show (fingerprintString "\955"))
  putStrLn ("FP-FINGERPRINT gclef=" ++ show (fingerprintString "\120120"))
  putStrLn ("FP-FINGERPRINT long=" ++ show (fingerprintString (replicate 200 'x')))
  putStrLn ("FP-FINGERPRINT combined=" ++ show (fingerprintFingerprints [fingerprintString "abc", fingerprintString ""]))
  putStrLn ("FP-TYPEABLE int=" ++ show (typeOf (1 :: Int)))
  putStrLn ("FP-TYPEABLE intfp=" ++ show (typeRepFingerprint (typeOf (1 :: Int))))
  putStrLn ("FP-TYPEABLE bool=" ++ show (typeOf True))
  putStrLn ("FP-TYPEABLE listint=" ++ show (typeOf ([1] :: [Int])))
  putStrLn ("FP-TYPEABLE maybestr=" ++ show (typeOf (Just "x" :: Maybe String)))
  putStrLn ("FP-TYPEABLE either=" ++ show (typeOf (Left 1 :: Either Int Bool)))
  let (tc, _) = splitTyConApp (typeOf ([1] :: [Int]))
  putStrLn ("FP-TYPEABLE tc-pkg=" ++ tyConPackage tc)
  putStrLn ("FP-TYPEABLE tc-mod=" ++ tyConModule tc)
  putStrLn ("FP-TYPEABLE tc-name=" ++ tyConName tc)
  putStrLn ("FP-TYPEABLE eqt-int-int=" ++ show (isEq (eqT :: Maybe (Int :~: Int))))
  putStrLn ("FP-TYPEABLE eqt-int-bool=" ++ show (isEq (eqT :: Maybe (Int :~: Bool))))

isEq :: Maybe (a :~: b) -> Bool
isEq (Just Refl) = True
isEq Nothing = False
