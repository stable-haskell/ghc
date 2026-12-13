-- SPDX-License-Identifier: Apache-2.0
-- | Triad for unlifted poly cases in 'JvmProductionLower' (through
-- the public 'lowerProductionArchive'): (R) the failing-first shape
-- @case bigNatFromWord# w of bn [unlifted] -> ...@ (application
-- scrutinee, default only) no longer routes through the @caseR@
-- double-continuation WHNF force that entered the ready
-- @ByteArray@ carrier; (+) nullary-application, bare-variable, and
-- nested-case unlifted scrutinees bind the ready carrier through
-- the single ready-reference continuation, and a lifted control
-- keeps its WHNF entry; (-) data, literal, and binder-carrying
-- default arms under an @[unlifted]@ poly binder refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionUnlift89Check.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import Data.Word (Word8)
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName :: String
unitName = "tu"

top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just unitName) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = MstgBinder (top m ns n) (map MstgRep reps) Nothing

mkMod :: String -> [MstgItem] -> MstgModule
mkMod modName items = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25", mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top modName "d" "MkT") (top modName "t" "T")
                      1 1 (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = items
  }

fun :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun modName name args body resReps = MstgBind (binder modName "v" name [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep resReps)) Nothing)

intArg :: String -> String -> MstgBinder
intArg modName name = binder modName "v" name ["int"]
liftArg :: String -> String -> MstgBinder
liftArg modName name = binder modName "v" name ["lifted"]
unliftArg :: String -> String -> MstgBinder
unliftArg modName name = binder modName "v" name ["unlifted"]

unliftCase :: String -> MstgExpr -> MstgExpr
unliftCase m scrut = MCase scrut (binder m "v" "bn" ["unlifted"]) MPolyAlt
  [MstgAlt MDefaultAlt [] (MVar (top m "v" "x"))]

negMod :: String -> [MstgBinder] -> MstgExpr -> MstgModule
negMod modName args body = mkMod modName
  [ MBindGroup False [fun modName "main" args body ["int"]] ]

-- R: application scrutinee (the bigNatFromWord# shape), word lane out.
regApp :: MstgModule
regApp = negMod "Unlift89A" [intArg "Unlift89A" "x", liftArg "Unlift89A" "a"]
  (unliftCase "Unlift89A"
    (MApp (top "Unlift89A" "v" "a") [MVarArg (top "Unlift89A" "v" "x")]))

-- +: nullary-application scrutinee.
posApp0 :: MstgModule
posApp0 = negMod "Unlift89B" [intArg "Unlift89B" "x", liftArg "Unlift89B" "a"]
  (unliftCase "Unlift89B" (MApp (top "Unlift89B" "v" "a") []))

-- +: bare local unlifted variable scrutinee (no entry of the slot value).
posVar :: MstgModule
posVar = negMod "Unlift89C" [intArg "Unlift89C" "x", unliftArg "Unlift89C" "ba"]
  (unliftCase "Unlift89C" (MVar (top "Unlift89C" "v" "ba")))

-- +: nested unlifted case scrutinee.
posNested :: MstgModule
posNested = negMod "Unlift89D" [intArg "Unlift89D" "x", liftArg "Unlift89D" "a"]
  (unliftCase "Unlift89D" inner)
  where
    inner = MCase (MApp (top "Unlift89D" "v" "a") [MVarArg (top "Unlift89D" "v" "x")])
      (binder "Unlift89D" "v" "bn0" ["unlifted"]) MPolyAlt
      [MstgAlt MDefaultAlt [] (MVar (top "Unlift89D" "v" "bn0"))]

-- +/control: lifted default-only case keeps WHNF entry.
ctlLifted :: MstgModule
ctlLifted = negMod "Unlift89E" [intArg "Unlift89E" "x", liftArg "Unlift89E" "a"]
  (MCase (MVar (top "Unlift89E" "v" "a")) (binder "Unlift89E" "v" "scr" ["lifted"])
     MPolyAlt [MstgAlt MDefaultAlt [] (MVar (top "Unlift89E" "v" "x"))])

-- -: data arm under an unlifted binder.
negData :: MstgModule
negData = negMod "Unlift89F" [intArg "Unlift89F" "x", liftArg "Unlift89F" "a"]
  (MCase (MVar (top "Unlift89F" "v" "a")) (binder "Unlift89F" "v" "bn" ["unlifted"])
     MPolyAlt [MstgAlt (MDataAlt (top "Unlift89F" "d" "MkT"))
                   [binder "Unlift89F" "v" "f" ["word"]]
                   (MVar (top "Unlift89F" "v" "x"))])

-- -: literal arm under an unlifted binder.
negLit :: MstgModule
negLit = negMod "Unlift89G" [intArg "Unlift89G" "x", liftArg "Unlift89G" "a"]
  (MCase (MVar (top "Unlift89G" "v" "a")) (binder "Unlift89G" "v" "bn" ["unlifted"])
     MPolyAlt [MstgAlt (MLitAlt (NumberLit "int" "1")) []
                   (MVar (top "Unlift89G" "v" "x"))])

-- -: default arm carrying binders under an unlifted binder.
negDefBinders :: MstgModule
negDefBinders = negMod "Unlift89H" [intArg "Unlift89H" "x", liftArg "Unlift89H" "a"]
  (MCase (MVar (top "Unlift89H" "v" "a")) (binder "Unlift89H" "v" "bn" ["unlifted"])
     MPolyAlt [MstgAlt MDefaultAlt [binder "Unlift89H" "v" "f" ["unlifted"]]
                   (MVar (top "Unlift89H" "v" "x"))])

lowers :: MstgModule -> Bool
lowers m = case lowerProductionArchive [m] of Right _ -> True; Left _ -> False
jarHas :: String -> MstgModule -> Bool
jarHas needle m = case lowerProductionArchive [m] of
  Right (_, jar) -> needleBytes needle `isInfixOf` BS.unpack jar; Left _ -> False
  where
    needleBytes :: String -> [Word8]
    needleBytes = map (fromIntegral . fromEnum)
checks :: [(String, Bool)]
checks =
  [ ("R-app-scrutinee-ready-bind", lowers regApp && jarHas "unliftedCase" regApp)
  , ("R-app-scrutinee-no-caseR-force", not (jarHas "caseR" regApp))
  , ("R-app-scrutinee-no-enter", not (jarHas "enterForCaseReturn" regApp))
  , ("+nullary-app-ready-bind", lowers posApp0 && jarHas "unliftedCase" posApp0)
  , ("+bare-var-ready-bind-no-enter",
      lowers posVar && jarHas "unliftedCase" posVar
        && not (jarHas "enterForCaseReturn" posVar))
  , ("+nested-unlifted-ready-bind", lowers posNested && jarHas "unliftedCase" posNested)
  , ("+lifted-control-keeps-whnf-enter",
      lowers ctlLifted && jarHas "enterForCaseReturn" ctlLifted)
  , ("-data-arm-unlifted", not (lowers negData))
  , ("-literal-arm-unlifted", not (lowers negLit))
  , ("-default-binders-unlifted", not (lowers negDefBinders))
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionUnlift89Check ok=" ++ show (length checks))
