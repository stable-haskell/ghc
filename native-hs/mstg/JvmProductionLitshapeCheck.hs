-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for reference-lane rubbish literal tails in
-- 'JvmProductionLower' (slot litshape, Goal 0037), through the
-- public emitter only: 'lowerProductionArchive' over one-bind
-- closures. No helper exports are used.
--
-- Evidence (pinned corpus @demo-bootlib\/docs@, probe28):
-- (R) one @literal shape@ failure -- the @RubbishLit
-- [\"lifted\"]@ scrutinee of the poly case heading
-- @GHC.Internal.Event.Manager.$wstep@ (the only
-- expression-position rubbish in the pinned 207), forced at
-- 'ResR' into 'lowerLitTail', which had the word-lane rubbish
-- row but no reference-lane row.
-- (+) single reference-rep rubbish tails (@lifted@\/
-- @unlifted@\/@addr@\/@boxed@) deliver the reference lane zero
-- -- the exact 'lowerRArg' carrier dual to the word zero.
-- (-) zero\/multi-rep rubbish, a word rep on the reference
-- lane, a reference rep on the word lane or in a tuple
-- result, and a word-rep rubbish poly scrutinee all fail
-- closed: no word zero is widened into a reference and no
-- carrier is invented.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLitshapeCheck.hs
module Main (main) where

import Control.Monad (unless)
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"
modName = "LitshapeCheck"

top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing

local :: String -> Int -> MstgIdent
local n ord = MstgIdent Nothing Nothing "v" n Nothing (Just (toInteger ord))

xId, scrId :: MstgIdent
xId = local "x" 0; scrId = local "ww9" 0

binder :: MstgIdent -> String -> MstgBinder
binder i rep = MstgBinder i [MstgRep rep] Nothing

-- | One-bind entry closure: one unused int formal, declared result.
mkMod :: [String] -> MstgExpr -> MstgModule
mkMod resReps body = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind
      (MstgBinder (top "v" "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [binder xId "int"] body
        (Just (map MstgRep resReps)) Nothing)

run :: [String] -> MstgExpr -> Either String ProductionProgram
run resReps body = case lowerProductionArchive [mkMod resReps body] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)

isR, isL :: Either String ProductionProgram -> Bool
isR (Right _) = True; isR (Left _) = False
isL (Left _) = True; isL (Right _) = False

rub :: [String] -> MstgLit
rub reps = RubbishLit (map MstgRep reps)

-- | The exact $wstep shape: poly case, single default arm,
-- scrutinee the lifted rubbish literal, binder returned.
wstepCase :: MstgLit -> MstgExpr
wstepCase scrut = MCase (MLit scrut) (binder scrId "lifted") MPolyAlt
  [MstgAlt MDefaultAlt [] (MVar scrId)]

checks :: [(String, Bool)]
checks =
  [ -- (R) probe28: lifted rubbish poly scrutinee forced at ResR.
    ("R-wstep-scrutinee", isR (run ["lifted"] (wstepCase (rub ["lifted"]))))
    -- (+) single reference-rep rubbish tails on the ref lane.
  , ("+rubbish-lifted-tail", isR (run ["lifted"] (MLit (rub ["lifted"]))))
  , ("+rubbish-unlifted-tail", isR (run ["unlifted"] (MLit (rub ["unlifted"]))))
  , ("+rubbish-addr-tail", isR (run ["addr"] (MLit (rub ["addr"]))))
  , ("+rubbish-boxed-tail", isR (run ["boxed"] (MLit (rub ["boxed"]))))
    -- (+) the pre-existing word-lane row is unchanged.
  , ("+rubbish-word-tail", isR (run ["int"] (MLit (rub ["int"]))))
    -- (-) rubbish outside the single reference-rep row.
  , ("-rubbish-empty-tail", isL (run ["lifted"] (MLit (rub []))))
  , ("-rubbish-two-tail", isL (run ["lifted"] (MLit (rub ["lifted", "lifted"]))))
  , ("-rubbish-int-ref-tail", isL (run ["lifted"] (MLit (rub ["int"]))))
  , ("-rubbish-float-ref-tail", isL (run ["lifted"] (MLit (rub ["float"]))))
  , ("-rubbish-lifted-word-tail", isL (run ["int"] (MLit (rub ["lifted"]))))
  , ("-rubbish-tuple-tail", isL (run ["lifted", "int"] (MLit (rub ["lifted"]))))
    -- (-) a word-rep rubbish scrutinee never enters the ref lane.
  , ("-wstep-word-scrutinee", isL (run ["lifted"] (wstepCase (rub ["int"]))))
  ]

main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn "JvmProductionLitshapeCheck: ok"
