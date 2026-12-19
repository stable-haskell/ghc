-- SPDX-License-Identifier: Apache-2.0
-- | Triad for divergent same-module CAF tails in
-- 'JvmProductionLower' (see Note [Divergent same-module CAF
-- tails]): an omitted-rep closure whose every tail path applies
-- the unique same-module lifted CAF (@return@ shape: closed,
-- nullary, @[\"lifted\"]@ result) whose body saturates the exact
-- @Err.undefined@\\/@error@ call plans @ResForward@ vacuously,
-- entering the cell through the existing @Apply@ machinery; its
-- own guarded dead-end transfer never returns, so no lane is
-- fabricated, and emission re-proves the CAF via 'checkedLocalErrCaf'
-- (defining-module @Err@ row + singleton absent0 external).
-- (R) the @RepPolyDoReturn@ chain (@foo@ -> nullary CAF @return@
-- -> @undefined@) refused "uninferrable result reps" in @foo@.
-- (+) @undefined@(1) and @error@(2) CAF bodies, direct and
-- tick-wrapped tails, emit with the @apply1R@ entry.
-- (-) zero-argument and unknown callees, wrong-unit and
-- non-divergent CAF bodies, omitted\\/word CAF results, formal
-- and let shadowing of the CAF identity, absent\\/forged
-- @Err@ provenance, and CAF bodies whose free variables are
-- merely local/unbound, unknown, self-referential, locally
-- shadowed actuals, or captured (non-closed) all fail closed.
-- Every free variable of the CAF body must be globally qualified
-- and established (exact @Err@ import or sole bind in scope):
-- the real @RepPolyDoReturn@ @$dIP@ is a module top-level, so the
-- positive cases above qualify, while the @JvmProductionErr62Check@
-- @-reppoly-chain-caf-return@ instance (a merely local, unbound
-- dictionary) still refuses "uninferrable result reps" unchanged.
-- Standalone: ghc --make -O0
-- -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionDivergentCafCheck.hs
module Main (main) where

import Data.Word (Word8)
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
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
undefId, errId, wrongUndefId :: MstgIdent
undefId = top "ghc-internal" "GHC.Internal.Err" "v" "undefined"
errId = top "ghc-internal" "GHC.Internal.Err" "v" "error"
wrongUndefId = top "user" "GHC.Internal.Err" "v" "undefined"
retId, fooId, dipId, ghostId :: MstgIdent
retId = top "main" "DivCafCheck" "v" "return"
fooId = top "main" "DivCafCheck" "v" "foo"
dipId = top "main" "DivCafCheck" "v" "$dIP"
ghostId = top "main" "DivCafCheck" "v" "ghost"
ghostTopId, localDipId :: MstgIdent
ghostTopId = top "main" "DivCafCheck" "v" "ghostTop"
localDipId = loc "dIP" 7
dId :: MstgIdent
dId = loc "d" 1
dB :: MstgBinder
dB = bnd dId "lifted"
heqCon, heqTy :: MstgIdent
heqCon = top "ghc-internal" "GHC.Internal.Types" "d" "HEq#"
heqTy = top "ghc-internal" "GHC.Internal.Types" "t" "~~"
undefApp, errApp :: MstgExpr
undefApp = MApp undefId [var dipId]
errApp = MApp errId [var dipId, var dipId]
omitBind :: MstgIdent -> [MstgBinder] -> MstgExpr -> MstgBind
omitBind i formals body = MstgBind (bnd i "lifted")
  (MClosure "reentrant" "dont-care" [] formals body Nothing Nothing)
cafBind :: MstgExpr -> Maybe [MstgRep] -> MstgBind
cafBind body reps = MstgBind (bnd retId "lifted")
  (MClosure "updatable" "caf" [] [] body reps Nothing)
dipBind :: MstgBind
dipBind = MstgBind (bnd dipId "lifted")
  (MClosure "updatable" "caf" [] [] (MCon heqCon []) (Just [MstgRep "lifted"]) Nothing)
fooApp :: MstgExpr
fooApp = MApp retId [var dId]
retBind, retErrBind, fooBind :: MstgBind
retBind = cafBind undefApp (Just [MstgRep "lifted"])
retErrBind = cafBind errApp (Just [MstgRep "lifted"])
fooBind = omitBind fooId [dB] fooApp
modWith :: [MstgExternal] -> [MstgBind] -> MstgModule
modWith exts binds = MstgModule
  { mstgUnit = "main", mstgName = "DivCafCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon heqCon heqTy 1 0 (FieldReps [])]
  , mstgTyCons = [MstgTyCon heqTy [(heqCon, 1)]]
  , mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
manifestBinding :: String -> Int -> [String] -> Maybe [String] -> LM.Manifest
manifestBinding name arity argReps res = LM.Manifest
  { LM.manifestUnit = "ghc-internal"
  , LM.manifestModule = "GHC.Internal.Err"
  , LM.manifestClass = "hs/ghc-internal/GHC/Internal/Err"
  , LM.manifestBindings = [LM.Binding
      { LM.bindingId = LM.Identity
          { LM.identEntity = "binding", LM.identUnit = "ghc-internal"
          , LM.identModule = "GHC.Internal.Err", LM.identName = name
          , LM.identNs = "v", LM.identOrd = Nothing, LM.identParent = Nothing }
      , LM.bindingRefs = []
      , LM.bindingKind = LM.KindFunction, LM.bindingLabel = Just 0
      , LM.bindingArity = Just arity
      , LM.bindingArgReps = Just argReps
      , LM.bindingResultReps = res, LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing }]
  , LM.manifestImports = [], LM.manifestStatics = []
  , LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
undefMan, errMan :: LM.Manifest
undefMan = manifestBinding "undefined" 1 ["lifted"] (Just ["lifted"])
errMan = manifestBinding "error" 2 ["lifted", "lifted"] (Just ["lifted"])
absent0For :: MstgIdent -> MstgExternal
absent0For i = MstgExternal i 0 "absent" "other" (Just [MstgRep "lifted"]) Nothing
absent0Undef, absent0Err :: MstgExternal
absent0Undef = absent0For undefId
absent0Err = absent0For errId
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
runWith :: LM.Manifest -> MstgModule -> Out
runWith man m = lowerProductionArchiveWith [man] [m]
runUndef, runErr :: MstgModule -> Out
runUndef = runWith undefMan
runErr = runWith errMan
ok :: Out -> Bool
ok (Right (classes, jar)) =
  not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
ok (Left _) = False
-- | Exact static outcome: @foo@ applies the same-module CAF cell
-- through the CAF-cell caller (@lowerHigherOrderTail False@ in
-- 'JvmProductionLower': a proven @Thunk@ cell, never the generic
-- unknown-callee PIC route), so this input emits the static
-- @Apply.apply1R@ entry and must never intern the @applyRef@ PIC
-- bootstrap or an @invokedynamic@ opcode. A disjunction of the two
-- needles would silently accept a wrong-route regression.
appliedStatic :: Out -> Bool
appliedStatic (Right (classes, _)) =
  let bytes :: String
      bytes = map (toEnum . fromIntegral)
        (concatMap (BS.unpack . snd) classes)
  in "apply1R" `isInfixOf` bytes
       && not ("bootstrapRef" `isInfixOf` bytes)
       && not ("applyRef" `isInfixOf` bytes)
       && not (any (indyOpcode . drop 8 . BS.unpack . snd) classes)
appliedStatic (Left _) = False
-- | JVMS @invokedynamic@ (@0xBA@) followed by a pool index and the
-- two mandatory zero bytes, scanned past the 8-byte class header
-- (whose magic @0xCAFEBABE@ contains a spurious @0xBA@).
indyOpcode :: [Word8] -> Bool
indyOpcode (186 : _ : _ : 0 : 0 : _) = True
indyOpcode (_ : rest) = indyOpcode rest
indyOpcode [] = False
uninferrable :: Out -> Bool
uninferrable (Left why) = "uninferrable result reps" `isInfixOf` why
uninferrable (Right _) = False
refuses :: Out -> Bool
refuses (Left _) = True
refuses (Right _) = False
chain :: MstgBind -> MstgBind -> [MstgExternal] -> LM.Manifest -> MstgModule
chain rb fb exts _ = modWith exts [dipBind, rb, fb]
shadowLetBody :: MstgExpr
shadowLetBody = MLet False
  [MstgBind (bnd retId "lifted") (MThunk (MLit (NumberLit "int" "1")))]
  fooApp
shadowArgBody :: MstgExpr
shadowArgBody = MLet False
  [MstgBind (bnd localDipId "lifted") (MThunk (MLit (NumberLit "int" "1")))]
  (MApp undefId [var localDipId])
cafBindCaptured :: MstgBind
cafBindCaptured = MstgBind (bnd retId "lifted")
  (MClosure "updatable" "caf" [dipId] [] undefApp (Just [MstgRep "lifted"]) Nothing)
checks :: [(String, Bool)]
checks =
  [ ("R-reppoly-caf-chain"
    , ok rUndef && appliedStatic rUndef)
  , ("-local-proof-does-not-publish-bottom-caf"
    , case rUndef of
        Right (_, jar) -> not ("\"dead_end\":true" `isInfixOf`
                                   map (toEnum . fromIntegral) (BS.unpack jar))
        Left _ -> False)
  , ("+err-caf-chain"
    , ok rErr && appliedStatic rErr)
  , ("+tick-wrapped-tail"
    , ok rTick && appliedStatic rTick)
  , ("-zero-arg-caf-app"
    , uninferrable (runUndef (chain retBind
        (omitBind fooId [dB] (MApp retId [])) [absent0Undef] undefMan)))
  , ("-unknown-callee"
    , uninferrable (runUndef (chain retBind
        (omitBind fooId [dB] (MApp ghostId [var dId])) [absent0Undef] undefMan)))
  , ("-wrong-unit-undef-caf"
    , uninferrable (runUndef (chain
        (cafBind (MApp wrongUndefId [var dipId]) (Just [MstgRep "lifted"]))
        fooBind [absent0Undef] undefMan)))
  , ("-nondivergent-caf"
    , uninferrable (runUndef (chain
        (cafBind (MVar dipId) (Just [MstgRep "lifted"]))
        fooBind [absent0Undef] undefMan)))
  , ("-caf-omitted-results"
    , uninferrable (runUndef (chain (cafBind undefApp Nothing)
        fooBind [absent0Undef] undefMan)))
  , ("-caf-word-result"
    , refuses (runUndef (chain
        (cafBind undefApp (Just [MstgRep "word"]))
        fooBind [absent0Undef] undefMan)))
  , ("-shadowed-caf-formal"
    , uninferrable (runUndef (chain retBind
        (omitBind fooId [bnd retId "int", dB] fooApp)
        [absent0Undef] undefMan)))
  , ("-shadowed-caf-let"
    , uninferrable (runUndef (chain retBind
        (omitBind fooId [dB] shadowLetBody) [absent0Undef] undefMan)))
  , ("-caf-local-unbound-arg"
    , uninferrable (runUndef (chain
        (cafBind (MApp undefId [var localDipId]) (Just [MstgRep "lifted"]))
        fooBind [absent0Undef] undefMan)))
  , ("-caf-unknown-global-arg"
    , uninferrable (runUndef (chain
        (cafBind (MApp undefId [var ghostTopId]) (Just [MstgRep "lifted"]))
        fooBind [absent0Undef] undefMan)))
  , ("-caf-self-arg"
    , uninferrable (runUndef (chain
        (cafBind (MApp undefId [var retId]) (Just [MstgRep "lifted"]))
        fooBind [absent0Undef] undefMan)))
  , ("-caf-shadowed-arg"
    , uninferrable (runUndef (chain
        (cafBind shadowArgBody (Just [MstgRep "lifted"]))
        fooBind [absent0Undef] undefMan)))
  , ("-caf-captured-nonclosed"
    , refuses (runUndef (chain cafBindCaptured
        fooBind [absent0Undef] undefMan)))
  , ("-absent-err-provenance"
    , refuses (lowerProductionArchiveWith []
        [modWith [absent0Undef] [dipBind, retBind, fooBind]]))
  , ("-forged-err-external"
    , refuses (runUndef (modWith
        [MstgExternal undefId 1 "absent" "other"
          (Just [MstgRep "lifted"]) Nothing]
        [dipBind, retBind, fooBind])))
  ]
  where
    rUndef = runUndef (chain retBind fooBind [absent0Undef] undefMan)
    rErr = runErr (chain retErrBind fooBind [absent0Err] errMan)
    rTick = runUndef (chain retBind
      (omitBind fooId [dB] (MTick "t" fooApp)) [absent0Undef] undefMan)
main :: IO ()
main = do
  let failures = [n | (n, okv) <- checks, not okv]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionDivergentCafCheck ok=" ++ show (length checks))
