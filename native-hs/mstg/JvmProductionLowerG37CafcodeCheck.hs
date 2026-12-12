-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for top-level lifted CAFs (slot g37-cafcode):
-- (R) closed lifted CAF was refused\/KindFunction; now KindCaf+THUNK.
-- (+) updatable\/single-entry and MSTG thunk-form CAFs archive.
-- (-) unlifted\/open CAFs, zero-arg reentrant\/unknown-update binds,
-- and direct calls to a CAF worker fail closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerG37CafcodeCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import MstgAst
import JvmProductionLower
  ( lowerProductionArchive, lowerProductionProgram, plManifests )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"
modName = "CafCheck"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just modName) "v" name Nothing Nothing

intBox :: MstgIdent
intBox = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "I#" Nothing Nothing

xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)

cafIdent :: MstgIdent
cafIdent = top "caf1"

binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing

cafBody :: MstgExpr
cafBody = MCon intBox [MLitArg (NumberLit "int" "7")]

cafBind :: MstgRhs -> MstgBind
cafBind rhs = MstgBind (binder cafIdent ["lifted"]) rhs

entryBind :: MstgBind
entryBind = MstgBind (binder (top "entry") ["int"])
  (MClosure "reentrant" "dont-care" []
    [binder xIdent ["int"]]
    (MOp (MPrimOp "+#") [MVarArg xIdent, MLitArg (NumberLit "int" "1")]
      [MstgRep "int"] Nothing)
    (Just [MstgRep "int"]) Nothing)

directCallBind :: MstgBind
directCallBind = MstgBind (binder (top "entry") ["int"])
  (MClosure "reentrant" "dont-care" []
    [binder xIdent ["int"]]
    (MApp cafIdent [])
    (Just [MstgRep "int"]) Nothing)

mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = []
  , mstgAdvisory = []
  , mstgDataCons = []
  , mstgTyCons = []
  , mstgExternals = []
  , mstgItems = [MBindGroup False binds]
  }

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

leftHas :: Either String a -> String -> Bool
leftHas (Left why) needle = needle `isInfixOf` why
leftHas (Right _) _ = False

archive :: MstgBind -> Either String ()
archive b = fmap (const ()) (lowerProductionArchive [mkMod [b, entryBind]])

cafBindingOf :: LM.Manifest -> Maybe LM.Binding
cafBindingOf man = case filter p (LM.manifestBindings man) of
  (b : _) -> Just b
  [] -> Nothing
  where
    p b = LM.identName (LM.bindingId b) == "caf1"

die :: String -> IO ()
die msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure

main :: IO ()
main = do
  let updatableCaf = cafBind
        (MClosure "updatable" "caf" [] [] cafBody (Just [MstgRep "lifted"]) Nothing)
      singleEntryCaf = cafBind
        (MClosure "single-entry" "caf" [] [] cafBody (Just [MstgRep "lifted"]) Nothing)
      thunkCaf = cafBind (MThunk cafBody)
      unliftedCaf = cafBind
        (MClosure "updatable" "caf" [] []
          (MLit (NumberLit "int" "7")) (Just [MstgRep "int"]) Nothing)
      wordThunkCaf = cafBind (MThunk (MLit (NumberLit "int" "7")))
      openCaf = cafBind
        (MClosure "updatable" "caf" [xIdent] [] cafBody
          (Just [MstgRep "lifted"]) Nothing)
      reentrantZero = cafBind
        (MClosure "reentrant" "dont-care" [] [] cafBody
          (Just [MstgRep "lifted"]) Nothing)
      jumpedZero = cafBind
        (MClosure "jumped-to" "caf" [] [] cafBody
          (Just [MstgRep "lifted"]) Nothing)
  -- (R)+(+) closed lifted CAFs archive; manifest is KindCaf label-only.
  unless (isRight (archive updatableCaf)) $ die "updatable CAF archive"
  unless (isRight (archive singleEntryCaf)) $ die "single-entry CAF archive"
  unless (isRight (archive thunkCaf)) $ die "MThunk CAF archive"
  case lowerProductionProgram [mkMod [updatableCaf, entryBind]]
         (modName ++ ".entry") of
    Left why -> die ("program with CAF refused: " ++ why)
    Right link -> case plManifests link of
      [(_, text)] -> case LM.decodeManifest text of
        Left why -> die ("manifest decode: " ++ why)
        Right man -> case cafBindingOf man of
          Just b -> unless
            (LM.bindingKind b == LM.KindCaf
              && LM.bindingLabel b /= Nothing
              && LM.bindingArity b == Nothing
              && LM.bindingArgReps b == Nothing
              && LM.bindingResultReps b == Nothing)
            (die "CAF manifest row is not label-only KindCaf")
          Nothing -> die "CAF manifest row missing"
      _ -> die "expected exactly one manifest"
  -- (-) fail-closed refusals.
  unless (leftHas (archive unliftedCaf) "unlifted CAF") $ die "unlifted CAF"
  unless (leftHas (archive wordThunkCaf) "unlifted CAF") $ die "word MThunk CAF"
  unless (leftHas (archive openCaf) "open CAF") $ die "open CAF"
  unless (isRight (archive reentrantZero) == False) $ die "reentrant zero-arg"
  unless (leftHas (archive jumpedZero) "unsupported top-level closure")
    $ die "unknown-update zero-arg"
  case lowerProductionProgram [mkMod [updatableCaf, directCallBind]]
         (modName ++ ".entry") of
    Left why -> unless ("zero-argument CAF in word position" `isInfixOf` why)
      (die ("direct CAF call refusal text: " ++ why))
    Right _ -> die "direct call to CAF worker accepted"
  putStrLn "JvmProductionLowerG37CafcodeCheck: ok"
