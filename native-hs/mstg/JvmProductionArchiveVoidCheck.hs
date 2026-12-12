-- SPDX-License-Identifier: Apache-2.0
-- | Triad for erased void import formals in 'JvmProductionLower'
-- (voidimport37): archive rows carry logical @arity@ but physical
-- @arg_reps@ (@mplusIO@: arity 3, @[lifted,lifted]@ in one.jar,
-- trailing @State#@ erased), so 'resolveCallee' refused every such
-- import. Positions are recovered from 'voidFormalArg' evidence on
-- the supplied saturated prefix only; already-logical sibling rows
-- are preserved verbatim.
-- (R) erased trailing state token on a saturated call.
-- (+) erased trailing void, erased mid-list void (same physical
-- reps, evidence decides position), partial-application prefix,
-- and function-as-value PAP (@[]@ supplied) all link.
-- (-) saturated call missing its state token, saturated call with
-- excess void evidence, a bogus physical lane, and a partial
-- prefix over-consuming physical reps all refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionArchiveVoidCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import qualified LinkMetadata as LM
import JvmProductionLower (lowerProductionArchiveWith)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
top :: String -> String -> String -> String -> MstgIdent
top u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> String -> [String] -> MstgBinder
binder u m ns n reps = MstgBinder (top u m ns n) (map MstgRep reps) Nothing
calleeId, voidGlobal, xId, yId, zId :: MstgIdent
calleeId = top "ghc-internal" "GHC.Internal.IO" "v" "mplusIO"
voidGlobal = top "ghc-internal" "GHC.Internal.Prim" "v" "void#"
xId = top "main" "Main" "v" "x"
yId = top "main" "Main" "v" "y"
zId = top "main" "Main" "v" "z"
xA, yA, zA, voidA :: MstgArg
xA = MVarArg xId; yA = MVarArg yId; zA = MVarArg zId; voidA = MVarArg voidGlobal
caller :: MstgExpr -> MstgModule
caller body = MstgModule
  { mstgUnit = "main", mstgName = "Main", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [fun]] }
  where
    fun = MstgBind (binder "main" "Main" "v" "f" ["lifted"])
      (MClosure "reentrant" "" []
        [ binder "main" "Main" "v" "x" ["lifted"]
        , binder "main" "Main" "v" "y" ["lifted"]
        , binder "main" "Main" "v" "z" ["lifted"] ]
        body (Just [MstgRep "lifted"]) Nothing)
callWith :: [MstgArg] -> MstgModule
callWith args = caller (MApp calleeId args)
ident :: LM.Identity
ident = LM.Identity
  { LM.identEntity = "binding", LM.identUnit = "ghc-internal"
  , LM.identModule = "GHC.Internal.IO", LM.identName = "mplusIO"
  , LM.identNs = "v", LM.identOrd = Nothing, LM.identParent = Nothing }
manifest :: Int -> [String] -> LM.Manifest
manifest arity reps = LM.Manifest
  { LM.manifestUnit = "ghc-internal"
  , LM.manifestModule = "GHC.Internal.IO"
  , LM.manifestClass = "hs/ghc-internal/GHC/Internal/IO"
  , LM.manifestBindings = [LM.Binding
      { LM.bindingId = ident, LM.bindingRefs = []
      , LM.bindingKind = LM.KindFunction, LM.bindingLabel = Just 0
      , LM.bindingArity = Just arity, LM.bindingArgReps = Just reps
      , LM.bindingResultReps = Just ["lifted"], LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing }]
  , LM.manifestImports = [], LM.manifestStatics = []
  , LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
erased, logical, thin, bogus :: LM.Manifest
erased = manifest 3 ["lifted", "lifted"]
logical = manifest 3 ["lifted", "lifted", "void"]
thin = manifest 3 ["lifted"]
bogus = manifest 3 ["bogus", "lifted"]
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
run :: LM.Manifest -> MstgModule -> Out
run mf m = lowerProductionArchiveWith [mf] [m]
ok :: Out -> Bool
ok (Right (classes, jar)) = not (null classes) && BS.take 4 jar == BS.pack [80,75,3,4]
ok (Left _) = False
errHas :: String -> Out -> Bool
errHas needle (Left why) = needle `isInfixOf` why
errHas _ (Right _) = False
checks :: [(String, Bool)]
checks =
  [ ("-explicit-void-on-wire", errHas "unsupported rep void" (run logical (callWith [xA, yA, voidA])))
  , ("R-erased-trailing-void", ok (run erased (callWith [xA, yA, voidA])))
  , ("+erased-mid-void", ok (run erased (callWith [xA, voidA, yA])))
  , ("+partial-prefix-pap", ok (run erased (callWith [xA])))
  , ("+function-as-value-pap", ok (run erased (caller (MVar calleeId))))
  , ("-missing-state-token", errHas "import arity mismatch"
      (run erased (callWith [xA, yA, zA])))
  , ("-excess-void-evidence", errHas "import arity mismatch"
      (run erased (callWith [voidA, voidA, xA])))
  , ("-bogus-physical-lane", errHas "bogus"
      (run bogus (callWith [xA, yA, voidA])))
  , ("-partial-overconsumption", errHas "import arity mismatch"
      (run thin (callWith [xA, yA])))
  ]
main :: IO ()
main = do
  let fails = [n | (n, good) <- checks, not good]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionArchiveVoidCheck ok=" ++ show (length checks))
