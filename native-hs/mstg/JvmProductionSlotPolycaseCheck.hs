-- SPDX-License-Identifier: Apache-2.0
-- | Triad for default-only and nested reference cases in
-- 'JvmProductionLower' (through the public 'lowerProductionArchive'):
-- (R) a default-only poly\/alg case forced to WHNF no longer faults
-- on a non-Con WHNF (Pap) -- the emitted jar carries no
-- "case on non-constructor" fault; (+) legal unboxed (word) return
-- lanes ride a boxed scrutinee, the case binder binds the forced
-- value as-is, and a nested ref scrutinee lowers through a return
-- continuation; (-) a literal arm in a reference case, a data arm in
-- a primitive case, and a word-valued nested scrutinee all refuse
-- fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionSlotPolycaseCheck.hs (not run this wave).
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
scrB :: String -> MstgBinder
scrB m = binder m "v" "scr" ["lifted"]

defOnly :: String -> MstgAltType -> MstgExpr -> MstgExpr -> MstgExpr
defOnly m ty scrut body = MCase scrut (scrB m) ty [MstgAlt MDefaultAlt [] body]

-- R/+: seq-style default-only case, word lane out of a boxed scrutinee.
seqW :: MstgModule
seqW = mkMod "PolyCaseA"
  [ MBindGroup False [fun "PolyCaseA" "main" [intArg "PolyCaseA" "x", liftArg "PolyCaseA" "a"]
      (defOnly "PolyCaseA" MPolyAlt (MVar (top "PolyCaseA" "v" "a")) (MVar (top "PolyCaseA" "v" "x")))
      ["int"]] ]

-- +: binder binds the forced WHNF as-is (poly and alg default-only).
seqBinder :: MstgModule
seqBinder = mkMod "PolyCaseB"
  [ MBindGroup False
      [ fun "PolyCaseB" "main" [liftArg "PolyCaseB" "a"]
          (defOnly "PolyCaseB" MPolyAlt (MVar (top "PolyCaseB" "v" "a")) (MVar (top "PolyCaseB" "v" "scr")))
          ["lifted"]
      , fun "PolyCaseB" "algDef" [liftArg "PolyCaseB" "a", intArg "PolyCaseB" "x"]
          (defOnly "PolyCaseB" (MAlgAlt (top "PolyCaseB" "t" "T"))
             (MVar (top "PolyCaseB" "v" "a")) (MVar (top "PolyCaseB" "v" "x")))
          ["int"]
      ] ]

-- +/control: nested ref scrutinee (inner default-only case) under a
-- data dispatch; the data lane legitimately keeps the Con fault.
nestedData :: MstgModule
nestedData = mkMod "PolyCaseC"
  [ MBindGroup False [fun "PolyCaseC" "main" [intArg "PolyCaseC" "x", liftArg "PolyCaseC" "a"]
      (MCase inner (scrB "PolyCaseC") MPolyAlt
         [MstgAlt (MDataAlt (top "PolyCaseC" "d" "MkT")) [binder "PolyCaseC" "v" "f" ["word"]]
            (MVar (top "PolyCaseC" "v" "f"))])
      ["int"]] ]
  where
    inner = defOnly "PolyCaseC" MPolyAlt (MVar (top "PolyCaseC" "v" "a"))
              (MVar (top "PolyCaseC" "v" "scr"))

-- +: application scrutinee under a default-only case.
nestedApp :: MstgModule
nestedApp = mkMod "PolyCaseD"
  [ MBindGroup False [fun "PolyCaseD" "main" [intArg "PolyCaseD" "x", liftArg "PolyCaseD" "a"]
      (defOnly "PolyCaseD" MPolyAlt (MApp (top "PolyCaseD" "v" "a") []) (MVar (top "PolyCaseD" "v" "x")))
      ["int"]] ]

negMod :: String -> [MstgBinder] -> MstgExpr -> MstgModule
negMod modName args body = mkMod modName
  [ MBindGroup False [fun modName "main" args body ["int"]] ]

-- -: literal arm in a reference case (cross-kind, was silently dropped).
negLitRef :: MstgModule
negLitRef = negMod "PolyCaseE" [intArg "PolyCaseE" "x", liftArg "PolyCaseE" "a"]
  (MCase (MVar (top "PolyCaseE" "v" "a")) (scrB "PolyCaseE") MPolyAlt
     [MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar (top "PolyCaseE" "v" "x"))])

-- -: data arm in a primitive case (cross-kind, was silently dropped).
negDataPrim :: MstgModule
negDataPrim = negMod "PolyCaseF" [intArg "PolyCaseF" "x"]
  (MCase (MVar (top "PolyCaseF" "v" "x")) (scrB "PolyCaseF") (MPrimAlt (MstgRep "int"))
     [MstgAlt (MDataAlt (top "PolyCaseF" "d" "MkT")) [binder "PolyCaseF" "v" "f" ["word"]]
        (MVar (top "PolyCaseF" "v" "x"))])

-- -: word-valued nested scrutinee under a reference case.
negNestedWord :: MstgModule
negNestedWord = negMod "PolyCaseG" [intArg "PolyCaseG" "x", liftArg "PolyCaseG" "a"]
  (defOnly "PolyCaseG" MPolyAlt inner (MVar (top "PolyCaseG" "v" "x")))
  where
    inner = MCase (MVar (top "PolyCaseG" "v" "x")) (binder "PolyCaseG" "v" "w" ["int"])
              (MPrimAlt (MstgRep "int"))
              [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1"))
              , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "2")) ]

faultNeedle :: [Word8]
faultNeedle = map (fromIntegral . fromEnum) "case on non-constructor"
jarHasFault :: MstgModule -> Bool
jarHasFault m = case lowerProductionArchive [m] of
  Right (_, jar) -> faultNeedle `isInfixOf` map fromIntegral (BS.unpack jar); Left _ -> False
lowers :: MstgModule -> Bool
lowers m = case lowerProductionArchive [m] of Right _ -> True; Left _ -> False
checks :: [(String, Bool)]
checks =
  [ ("R-default-only-lowers", lowers seqW)
  , ("R-default-only-no-con-fault", not (jarHasFault seqW))
  , ("+binder-binds-forced-whnf", lowers seqBinder && not (jarHasFault seqBinder))
  , ("+nested-ref-scrutinee-lowers", lowers nestedData)
  , ("+data-lane-keeps-con-fault-control", jarHasFault nestedData)
  , ("+app-scrutinee-default-only", lowers nestedApp && not (jarHasFault nestedApp))
  , ("-literal-arm-in-ref-case", not (lowers negLitRef))
  , ("-data-arm-in-prim-case", not (lowers negDataPrim))
  , ("-word-nested-scrutinee", not (lowers negNestedWord))
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionSlotPolycaseCheck ok=" ++ show (length checks))
