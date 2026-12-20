-- SPDX-License-Identifier: Apache-2.0
-- | Production-seam follow-up to 'MstgOptFoldRebindCheck': the live
-- numeric-literal fold rebinds its @Int#@ case binder as
-- @MLet [binder = MThunk (MLit …)]@. Planning infers the literal's
-- own lane (@planResultReps@ -> @[int]@ -> @ResW@), so
-- 'lowerNonRecBinds' allocates no heap @Thunk@ cell: the binder is
-- an @LWExpr@ word location recomputed per use.
--
-- * (+) @+#@ operands (@lowerWArg@), the @Int#@ constructor-field
--   lane (@lowerConValue@), an @MPrimAlt@ scrutinee
--   (@lowerWordCase@), and the @ResW@ tail all accept the folded
--   module in production lowering, evaluator identity preserved.
-- * (-) A live tick or charge stays on its original case. A manual
--   wrapped word rebind cannot lower as an argument.
-- * Constructor fields are compared in normal form so a lazy
--   evaluator field has to yield the same integer as a strict field.
-- * (-) an @Int#@ thunk binder in a lifted tail refuses
--   @variable lane mismatch@ fail-closed, never a silent box.
--
-- ghc --make -Wall -Werror -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionFoldProbeCheck.hs
module Main (main) where
import Data.List (isInfixOf)
import MstgAst
import MstgEval (EvalValue (..), evalModuleNF)
import MstgLint (LintError (..), lintModule)
import MstgOpt (defaultOptEnv, passPeephole, runMstgPipeline)
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure, exitSuccess)
runCheck :: String -> Bool -> IO Bool
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok
g :: String -> MstgIdent
g n = MstgIdent (Just "main") (Just "FoldProbe") "v" n Nothing Nothing
l :: String -> Integer -> MstgIdent
l n o = localIdent n o
intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"
nvB, mvB, argFormal :: MstgBinder
nvB = MstgBinder (l "nv" 1) [intR] Nothing
mvB = MstgBinder (l "mv" 2) [intR] Nothing
argFormal = MstgBinder (l "arg" 0) [intR] Nothing
nvL, mvL :: MstgIdent
nvL = l "nv" 1
mvL = l "mv" 2
lit5 :: MstgExpr
lit5 = MLit (NumberLit "int" "5")
plusRhs, plus2Rhs :: MstgExpr
plusRhs = MOp (MPrimOp "+#") [MVarArg nvL, MLitArg (NumberLit "int" "1")] [intR] Nothing
plus2Rhs = MOp (MPrimOp "+#") [MVarArg mvL, MLitArg (NumberLit "int" "2")] [intR] Nothing
intBoxC, intBoxT :: MstgIdent
intBoxC = MstgIdent (Just "main") (Just "FoldProbe") "d" "IntBox" Nothing Nothing
intBoxT = MstgIdent (Just "main") (Just "FoldProbe") "t" "IntBoxT" Nothing Nothing
intBoxDC :: MstgDataCon
intBoxDC = MstgDataCon intBoxC intBoxT 1 1 (FieldReps [intR])
litCase :: (MstgExpr -> MstgExpr) -> MstgBinder -> MstgExpr -> MstgExpr
litCase wrap binder rhs =
  MCase (wrap lit5) binder (MPrimAlt intR) [MstgAlt MDefaultAlt [] rhs]
rebind :: MstgExpr -> MstgExpr -> MstgExpr
rebind scrut rhs = MLet False [MstgBind nvB (MThunk scrut)] rhs
mkMod :: String -> [MstgRep] -> [MstgBinder] -> MstgExpr -> [MstgDataCon] -> MstgModule
mkMod name resReps formals body cons = MstgModule
  { mstgUnit = "main", mstgName = "FoldProbe", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [MstgTyCon t [(c, 1)] | MstgDataCon c t _ _ _ <- cons]
  , mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (g name) [liftedR] (Just False))
      (MClosure "reentrant" "dont-care" [] formals body (Just resReps) Nothing)
peep :: MstgModule -> Either [LintError] MstgModule
peep = runMstgPipeline (defaultOptEnv jvm25Profile) [passPeephole]
folded :: MstgModule -> Maybe MstgModule
folded m = case peep m of { Right m2 -> Just m2; Left _ -> Nothing }
entryBody :: MstgModule -> String -> Maybe MstgExpr
entryBody mm name = go (mstgItems mm)
  where
    go [] = Nothing
    go (MBindGroup _ binds : rest) = case [b | MstgBind bd (MClosure _ _ _ _ b _ _) <- binds, binderIdent bd == g name] of
      (f : _) -> Just f
      [] -> go rest
    go (_ : rest) = go rest
prod :: MstgModule -> Either String Int
prod m = case lowerProductionArchive [m] of
  Left e -> Left e
  Right (classes, _) -> Right (length classes)
isRightE :: Either a b -> Bool
isRightE (Right _) = True
isRightE _ = False
refuses :: String -> Either String Int -> Bool
refuses needle (Left e) = needle `isInfixOf` e
refuses _ (Right _) = False
data Leg = Leg { legName :: String, legRes :: [MstgRep], legBody :: MstgExpr
               , legCons :: [MstgDataCon], legWant :: MstgExpr, legVal :: EvalValue }
runLeg :: Leg -> IO Bool
runLeg leg = runCheck (legName leg) ok
  where
    ev = mkMod (legName leg) (legRes leg) [] (legBody leg) (legCons leg)
    pr = mkMod (legName leg) (legRes leg) [argFormal] (legBody leg) (legCons leg)
    pr2 = mkMod (legName leg) (legRes leg) [argFormal] (legWant leg) (legCons leg)
    ok = case folded ev of
      Just ev2 ->
        entryBody ev2 (legName leg) == Just (legWant leg)
          && evalModuleNF ev (g (legName leg)) [] == Right (legVal leg)
          && evalModuleNF ev2 (g (legName leg)) [] == Right (legVal leg)
          && lintModule ev == Right () && lintModule ev2 == Right ()
          && isRightE (prod pr) && isRightE (prod pr2)
      _ -> False
boxBody, scrutBody :: MstgExpr
boxBody = MCon intBoxC [MVarArg nvL]
scrutBody = MCase (MVar nvL) mvB (MPrimAlt intR) [MstgAlt MDefaultAlt [] plus2Rhs]
legs :: [Leg]
legs =
  [ Leg "plus" [intR] (litCase id nvB plusRhs) [] (rebind lit5 plusRhs) (VInt 6)
  , Leg "tail" [intR] (litCase id nvB (MVar nvL)) [] (rebind lit5 (MVar nvL)) (VInt 5)
  , Leg "box" [liftedR] (litCase id nvB boxBody) [intBoxDC]
      (rebind lit5 boxBody) (VCon intBoxC [VInt 5])
  , Leg "scrut" [intR] (litCase id nvB scrutBody) [] (rebind lit5 scrutBody) (VInt 7) ]
data Wrap = TickW | ChargeW
wrappedLeg :: String -> Wrap -> IO Bool
wrappedLeg name w = runCheck ("regression-wrapped-" ++ name) ok
  where
    wrap = case w of { TickW -> MTick "prof"; ChargeW -> MChargeBytes 8 }
    body = litCase wrap nvB plusRhs
    ev = mkMod name [intR] [] body []
    pr = mkMod name [intR] [argFormal] body []
    pr2 = mkMod name [intR] [argFormal] (rebind (wrap lit5) plusRhs) []
    ok = case folded ev of
      Just ev2 ->
        entryBody ev2 name == Just body
          && evalModuleNF ev (g name) [] == Right (VInt 6)
          && evalModuleNF ev2 (g name) [] == Right (VInt 6)
          && lintModule ev == Right () && lintModule ev2 == Right ()
          && isRightE (prod pr) && refuses "word argument shape" (prod pr2)
      _ -> False
laneLeg :: IO Bool
laneLeg = runCheck "negative-lifted-tail-lane-mismatch" ok
  where
    pr = mkMod "lane" [liftedR] [argFormal] (rebind lit5 (MVar nvL)) []
    ok = refuses "variable lane mismatch" (prod pr)
main :: IO ()
main = do
  results <- sequence
    (map runLeg legs ++ [wrappedLeg "tick" TickW, wrappedLeg "charge" ChargeW, laneLeg])
  if and results then exitSuccess else exitFailure
