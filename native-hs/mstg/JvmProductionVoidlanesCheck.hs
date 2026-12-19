-- SPDX-License-Identifier: Apache-2.0
-- | Triad for void (State#) formals in 'JvmProductionLower'. Manifest
-- rows serialize PHYSICAL arg reps (void emits no lane/entry) while
-- arity keeps the LOGICAL count, as in the real Ext row for
-- @getThreadAllocationCounter#@ (arity 1, @arg_reps@ []), the oracle
-- below. (+) arity/physical split end to end; void tokens threaded
-- or supplied as exact @void#@\/@(##)@\/@MkSolo#@ globals. (-)
-- non-tokens and same-named tokens in wrong unit\/module\/namespace
-- at void formals, multi-rep void binders, tokens in value lanes,
-- and void results all refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionVoidlanesCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified LinkMetadata as LM
import MstgAst
import JvmProductionLower
  (ProductionLink (..), ProductionProgram (..), lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "ghc-internal"; moduleName = "GHC.Internal.VoidlanesCheck"
top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just moduleName) "v" name Nothing Nothing
glob :: String -> String -> String -> String -> MstgIdent
glob unit md ns name = MstgIdent (Just unit) (Just md) ns name Nothing Nothing
voidGlobal, unitHashGlobal, soloGlobal :: MstgIdent
voidGlobal = glob unitName "GHC.Internal.Prim" "v" "void#"
unitHashGlobal = glob unitName "GHC.Internal.Types" "v" "(##)"
soloGlobal = glob unitName "GHC.Internal.Types" "d" "MkSolo#"
loc :: String -> Integer -> MstgIdent
loc name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)
arg :: String -> [String] -> Integer -> MstgBinder
arg name reps ord = MstgBinder (loc name ord) (map MstgRep reps) Nothing
xI, sV, sV2, yI, aI :: MstgIdent
xI = loc "x" 1; sV = loc "s" 2; sV2 = loc "s2" 3; yI = loc "y" 4; aI = loc "a" 5
fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun name args res body = MstgBind (MstgBinder (top name) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
fBind, gBind, allocBind, entryBind :: MstgBind
fBind = fun "f" [arg "x" ["int"] 1, arg "s" ["void"] 2] ["int"] (MVar xI)
gBind = fun "g" [arg "s2" ["void"] 3, arg "y" ["int"] 4] ["int"]
  (MApp (top "f") [MVarArg yI, MVarArg sV2])
-- alloc mirrors the Ext oracle shape: State# -> Int# (logical 1, physical 0)
allocBind = fun "alloc" [arg "s" ["void"] 2] ["int"]
  (MApp (top "f") [MLitArg (NumberLit "int" "0"), MVarArg sV])
entryBind = fun "entry" [arg "a" ["int"] 5] ["int"]
  (MApp (top "g") [MVarArg voidGlobal, MVarArg aI])
mkModule :: [MstgBind] -> MstgModule
mkModule binds = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }
good :: MstgModule
good = mkModule [fBind, gBind, allocBind, entryBind]
entryName :: String
entryName = moduleName ++ ".entry"
callGWith :: MstgIdent -> MstgModule
callGWith token = mkModule [fBind, gBind
  , fun "entry" [arg "a" ["int"] 5] ["int"] (MApp (top "g") [MVarArg token, MVarArg aI])]
badToken, badTokenAtValue, badMultiRep, badVoidAsValue, badVoidResult :: MstgModule
badToken = mkModule [fBind, fun "entry" [arg "a" ["int"] 5] ["int"]
  (MApp (top "f") [MVarArg aI, MVarArg aI])]
badTokenAtValue = mkModule [fBind, fun "entry" [arg "a" ["int"] 5] ["int"]
  (MApp (top "f") [MVarArg voidGlobal, MVarArg aI])]
badMultiRep = mkModule [fun "f" [arg "x" ["void", "int"] 1] ["int"] (MVar xI), entryBind]
badVoidAsValue = mkModule
  [fun "f" [arg "x" ["int"] 1, arg "s" ["void"] 2] ["int"] (MVar sV), entryBind]
badVoidResult = mkModule [fun "f" [arg "x" ["int"] 1] ["void"] (MVar xI), entryBind]
-- (-) same-named tokens in a wrong unit/module/namespace at g's void formal
impostors :: [(String, MstgIdent)]
impostors =
  [ ("void# wrong unit", glob "evil" "GHC.Internal.Prim" "v" "void#")
  , ("void# wrong module", glob unitName "GHC.Internal.Prim.Ext" "v" "void#")
  , ("void# wrong namespace", glob unitName "GHC.Internal.Prim" "d" "void#")
  , ("(##) wrong unit", glob "evil" "GHC.Internal.Types" "v" "(##)")
  , ("(##) wrong module", glob unitName "GHC.Internal.Prim" "v" "(##)")
  , ("(##) wrong namespace", glob unitName "GHC.Internal.Types" "d" "(##)")
  , ("MkSolo# wrong unit", glob "evil" "GHC.Internal.Types" "d" "MkSolo#")
  , ("MkSolo# wrong module", glob unitName "GHC.Internal.Prim" "d" "MkSolo#")
  , ("MkSolo# wrong namespace", glob unitName "GHC.Internal.Types" "v" "MkSolo#") ]
bytesText :: [BS.ByteString] -> String
bytesText = concatMap (map (toEnum . fromEnum) . BS.unpack)
-- The erased global in a local worker needs no enclosing slot.
localToken :: MstgIdent -> MstgModule
localToken token = mkModule [fBind, gBind, fun "entry" [arg "a" ["int"] 5] ["int"]
    (MLet False [worker] (MApp workerId [MVarArg aI]))]
  where
    workerId = loc "forM__sat" 8
    worker = MstgBind (arg "forM__sat" ["lifted"] 8)
      (MClosure "reentrant" "dont-care" [] [arg "x" ["int"] 1]
        (MApp (top "g") [MVarArg token, MVarArg xI]) (Just [MstgRep "int"]) Nothing)
main :: IO ()
main = do
  case lowerProductionProgram [good] entryName of
    Left why -> die ("positive module refused (regression): " ++ why)
    Right link -> case mapM LM.decodeManifest (map snd (plManifests link)) of
      Left why -> die ("manifest does not decode: " ++ why)
      Right mans -> do
        let binds = concatMap LM.manifestBindings mans
            byName n = [b | b <- binds, LM.identName (LM.bindingId b) == n]
            shape n a reps = case byName n of
              [b] -> LM.bindingArity b == Just a && LM.bindingArgReps b == Just reps
              _ -> False
        unless (shape "f" 2 ["int"]) $ die "f: logical arity 2, physical arg_reps [int]"
        unless (shape "g" 2 ["int"]) $ die "g: logical arity 2, physical arg_reps [int]"
        -- Oracle transcribed from real Ext.link.json: arity 1, arg_reps []
        unless (shape "alloc" 1 []) $ die "alloc must match Ext oracle: arity 1, arg_reps []"
        unless (case byName "alloc" of [b] -> LM.bindingResultReps b == Just ["int"]; _ -> False)
          $ die "alloc result_reps must stay [int]"
        let bytes = bytesText (map snd (prodClasses (plProgram link)))
        unless ("0,1,1,0,2,0,0,1;" `isInfixOf` bytes) $ die "f Info words=1 refs=0 formalArity=2"
        unless ("1,1,1,0,2,0,0,1;" `isInfixOf` bytes) $ die "g Info words=1 refs=0 formalArity=2"
  expectLeft "non-token at void formal" "void formal" badToken
  expectLeft "token at value formal" "" badTokenAtValue
  expectLeft "multi-rep void binder" "multi-rep binder" badMultiRep
  expectLeft "void token as value" "lane mismatch" badVoidAsValue
  expectLeft "void result" "void" badVoidResult
  mapM_ (\(n, t) -> expectLeft n "void formal" (callGWith t)) impostors
  expectRight "wired (##) token" (callGWith unitHashGlobal)
  expectRight "wired MkSolo# token" (callGWith soloGlobal)
  expectRight "local void# regression" (localToken voidGlobal)
  expectRight "local tuple token" (localToken unitHashGlobal)
  expectLeft "local foreign void#" "open local function"
    (localToken (voidGlobal { miUnit = Just "other" }))
  expectLeft "local ordinary call with realWorld#" "void formal"
    (localToken (voidGlobal { miName = "realWorld#" }))
  putStrLn "JvmProductionVoidlanesCheck: ok"
  where
    expectLeft name needle mm = case lowerProductionProgram [mm] entryName of
      Right _ -> die (name ++ ": unexpectedly accepted")
      Left why -> unless (needle `isInfixOf` why) $ die (name ++ ": refusal lacks '" ++ needle ++ "': " ++ why)
    expectRight name mm = case lowerProductionProgram [mm] entryName of
      Left why -> die (name ++ ": unexpectedly refused: " ++ why); Right _ -> pure ()
    die msg = hPutStrLn stderr msg >> exitFailure
