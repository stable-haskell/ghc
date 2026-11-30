-- SPDX-License-Identifier: Apache-2.0
-- | Executable probe for Note [Join continuations as parameters]
-- (JstgToCil continuation-parameter analysis) and the @emitApply@
-- scalar guard.
--
-- Shapes are generic (an @Int64@ worker, a nullary join, no benchmark,
-- workload, or library symbol). Each case drives 'lowerDoc' (strict,
-- the production pipeline) or 'lowerDocLenient' over a minimal
-- synthetic document and prints one @name:status[:detail]@ line:
--
-- * @joincont-no-unbox-after-newobj@: a top-level worker @u@ whose
--   @Int#@ parameter is used only in nullary-application (jump)
--   position, called with a known nullary join. Pre-fix the caller
--   materializes the join as a 'Pap' and coerces it with
--   @unbox.any Int64@ (an @INewObj@ immediately followed by
--   @IUnboxAny@), which dies at runtime with @InvalidCastException@
--   (@Int64@ vs @GhcClr.Rts.Pap@). Post-fix the caller passes the
--   'Pap' object and the worker dispatches through @PapApply0@, so no
--   @INewObj@\/@IUnboxAny@ adjacency remains anywhere.
-- * @joincont-dispatch-via-papapply@: a user (non-@PapApply@) method
--   calls @PapApply0@ (the worker invoking its continuation
--   parameter). Absent pre-fix, present post-fix.
-- * @overapply-scalar@: a known @Int64 -> Int64@ worker applied to two
--   arguments. The over-application remainder applies the scalar call
--   result through @PapApplyK@; pre-fix this lowers (boxing the scalar
--   into a @PapApply1@ call that dies at runtime), post-fix it refuses
--   closed with @higher-order apply of scalar value@.
-- * @saturated-int-worker@: the same worker applied to exactly one
--   argument (valid unboxed-int direct call; must lower).
-- * @higher-order-object-apply@: a @TObject@ function parameter
--   applied to one argument (valid closure\/'Pap' dispatch; must
--   lower).
-- * @pap-value-lenient@: a known worker referenced in value position
--   (a defunctionalized top-level 'Pap' under leniency; must lower).
--
-- Exits nonzero when any expectation fails, so the harness treats the
-- pre-fix tree as red and the fixed tree as green.
module Main where

import Data.List (isPrefixOf)
import qualified Jstg.Ast as Ast
import JstgToCil (lowerDoc, lowerDocLenient)
import CilAst
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ---------------------------------------------------------------------------
-- Builders.

top :: String -> Ast.AstIdent
top name =
  Ast.AstIdent Ast.BindingEntity (Just "probe") (Just "Probe") "v" name
    Nothing Nothing

intBinder :: String -> Ast.AstBinder
intBinder name = Ast.AstBinder (top name) [Ast.AstRep "int64"] Nothing

objBinder :: String -> Ast.AstBinder
objBinder name = Ast.AstBinder (top name) [] Nothing

topBinder :: String -> Ast.AstBinder
topBinder name = Ast.AstBinder (top name) [] Nothing

intRet :: Maybe [Ast.AstRep]
intRet = Just [Ast.AstRep "int64"]

objRet :: Maybe [Ast.AstRep]
objRet = Just [Ast.AstRep "lifted"]

num :: String -> Ast.AstArg
num val = Ast.AstLitArg (Ast.NumberLiteral "int64" val)

var :: String -> Ast.AstArg
var name = Ast.AstVar (top name)

mkClosure :: [Ast.AstBinder] -> Ast.AstExpr -> Maybe [Ast.AstRep]
  -> Ast.AstRhs
mkClosure args body ret =
  Ast.AstClosure "reentrant" "current" [] args body ret Nothing

mkJoin :: String -> Ast.AstExpr -> Ast.AstBind
mkJoin name body =
  Ast.AstBind (topBinder name)
    (Ast.AstClosure "jumped-to" "current" [] [] body intRet Nothing)

mkDoc :: [Ast.AstBind] -> Ast.AstDoc
mkDoc binds =
  Ast.AstDoc "2.2" "probe" "Probe" [] [Ast.AstBindGroup False binds] [] [] []

-- | @g :: Int64 -> Int64@ (body ignores its parameter; the parameter
-- keeps the declared arity at one).
gBind :: Ast.AstBind
gBind = Ast.AstBind (topBinder "g")
  (mkClosure [intBinder "x"] (Ast.AstLit (Ast.NumberLiteral "int64" "1"))
    intRet)

-- | Over-application of the scalar worker: @entry = g 42 7@.
overDoc :: Ast.AstDoc
overDoc = mkDoc
  [ gBind
  , Ast.AstBind (topBinder "entry")
      (mkClosure [] (Ast.AstApp (top "g") [num "42", num "7"]) intRet)
  ]

-- | Saturated application of the scalar worker: @entry = g 42@.
satDoc :: Ast.AstDoc
satDoc = mkDoc
  [ gBind
  , Ast.AstBind (topBinder "entry")
      (mkClosure [] (Ast.AstApp (top "g") [num "42"]) intRet)
  ]

-- | Higher-order application of an object function value:
-- @app f x = f x@.
hoDoc :: Ast.AstDoc
hoDoc = mkDoc
  [ Ast.AstBind (topBinder "app")
      (mkClosure [objBinder "f", objBinder "x"]
        (Ast.AstApp (top "f") [var "x"]) objRet)
  ]

-- | Value-position worker reference (a top-level Pap under leniency):
-- @mk = g@, encoded as a zero-argument application.
papDoc :: Ast.AstDoc
papDoc = mkDoc
  [ gBind
  , Ast.AstBind (topBinder "mk")
      (mkClosure [] (Ast.AstApp (top "g") []) objRet)
  ]

-- | Join-continuation parameter shape (see Note [Join continuations
-- as parameters]): worker @u@ takes two @Int#@ parameters, uses @ju@
-- only in nullary-application (jump) position plus self passthrough,
-- and computes on @ku@. @entry@ passes its nullary join @$l@ for @ju@.
uBind :: Ast.AstBind
uBind = Ast.AstBind (topBinder "u")
  (mkClosure [intBinder "ju", intBinder "ku"] uBody intRet)
  where
    uBody =
      Ast.AstCase (Ast.AstOp (Ast.PrimOp "ltInt#") [var "ku", num "10"]
                    [Ast.AstRep "int64"] Nothing)
        (intBinder "w")
        (Ast.PrimAlt (Ast.AstRep "int64"))
        [ Ast.AstAlt (Ast.LitAlt (Ast.NumberLiteral "int64" "1")) []
            (Ast.AstApp (top "ju") [])
        , Ast.AstAlt Ast.DefaultAlt []
            (Ast.AstApp (top "u") [var "ju", var "ku"])
        ]

entryBind :: Ast.AstBind
entryBind = Ast.AstBind (topBinder "entry")
  (mkClosure []
    (Ast.AstLetNoEscape False
      [mkJoin "jl" (Ast.AstLit (Ast.NumberLiteral "int64" "7"))]
      (Ast.AstApp (top "u") [var "jl", num "42"]))
    intRet)

joinDoc :: Ast.AstDoc
joinDoc = mkDoc [uBind, entryBind]

-- ---------------------------------------------------------------------------
-- IL shape inspection.

allBodies :: CilAssembly -> [[CilInstr]]
allBodies asm =
  [ metBody m | t <- caTypes asm, m <- tdMethods t ]

hasNewobjUnboxAdj :: [CilInstr] -> Bool
hasNewobjUnboxAdj (INewObj _ : IUnboxAny _ : _) = True
hasNewobjUnboxAdj (_ : rest) = hasNewobjUnboxAdj rest
hasNewobjUnboxAdj [] = False

callsPapApply0 :: [CilInstr] -> Bool
callsPapApply0 = any isPapApply
  where
    isPapApply (ICall site) = csMethod site == "PapApply0"
    isPapApply _ = False

userBodies :: CilAssembly -> [[CilInstr]]
userBodies asm =
  [ metBody m
  | t <- caTypes asm, m <- tdMethods t
  , not ("PapApply" `isPrefixOf` metName m)
  ]

-- ---------------------------------------------------------------------------
-- Checks.

expectRefused :: String -> Either String a -> String -> IO Bool
expectRefused name result prefix = case result of
  Left err
    | prefix `isPrefixOf` err -> do
        putStrLn (name ++ ":refused:" ++ err)
        return True
    | otherwise -> do
        hPutStrLn stderr (name ++ ": WRONG REFUSAL: " ++ err)
        return False
  Right _ -> do
    hPutStrLn stderr (name ++ ": UNEXPECTEDLY LOWERED (want refusal)")
    return False

expectLowered :: String -> Either String a -> IO Bool
expectLowered name result = case result of
  Right _ -> do
    putStrLn (name ++ ":lowered")
    return True
  Left err -> do
    hPutStrLn stderr (name ++ ": UNEXPECTED REFUSAL: " ++ err)
    return False

checkJoinCont :: IO Bool
checkJoinCont = case lowerDoc joinDoc of
  Left err -> do
    hPutStrLn stderr ("joincont: UNEXPECTED REFUSAL: " ++ err)
    return False
  Right asm -> do
    let bodies = allBodies asm
        badAdj = any hasNewobjUnboxAdj bodies
        dispatches = any callsPapApply0 bodies
        userDispatch = any callsPapApply0 (userBodies asm)
    putStrLn ("joincont-no-unbox-after-newobj:"
      ++ if badAdj then "present" else "absent")
    putStrLn ("joincont-dispatch-via-papapply:"
      ++ if userDispatch then "present" else "absent")
    if not badAdj && dispatches && userDispatch
      then return True
      else do
        hPutStrLn stderr "joincont: SHAPE MISMATCH (want absent+present)"
        return False

main :: IO ()
main = do
  okJoin <- checkJoinCont
  okOver <- expectRefused "overapply-scalar" (lowerDoc overDoc)
    "higher-order apply of scalar value"
  okSat <- expectLowered "saturated-int-worker" (lowerDoc satDoc)
  okHo <- expectLowered "higher-order-object-apply" (lowerDoc hoDoc)
  okPap <- case lowerDocLenient papDoc of
    Right (_, refusals)
      | not (any ((== "probe.Probe.mk") . fst) refusals) -> do
          putStrLn "pap-value-lenient:lowered"
          return True
      | otherwise -> do
          hPutStrLn stderr "pap-value-lenient: UNEXPECTED REFUSAL"
          return False
    Left err -> do
      hPutStrLn stderr ("pap-value-lenient: UNEXPECTED REFUSAL: " ++ err)
      return False
  if okJoin && okOver && okSat && okHo && okPap
    then putStrLn "probe: OK"
    else do
      hPutStrLn stderr "probe: FAILED"
      exitFailure
