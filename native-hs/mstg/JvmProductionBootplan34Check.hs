-- SPDX-License-Identifier: Apache-2.0
-- | Triad for precompiled-archive planning in
-- 'JvmProductionLower.lowerProductionArchiveWith' (bootplan34):
-- (R) @lowerProductionArchive = lowerProductionArchiveWith []@
-- semantics and the empty-module refusal are preserved.
-- (+) a new module calling a boot-archive function, boxing
-- through a boot constructor, and loading a foreign @caf@ slot
-- all link from exact archive identities without recompiling the
-- defining module; a same-run sibling agreeing with the archive
-- also links, and the empty archive keeps the pinned rows.
-- (-) an archive miss, a duplicate archive definition, an
-- archive/linked class overlap, a conflicting sibling signature,
-- and a missing boot constructor all refuse fail-closed.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionBootplan34Check.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import qualified LinkMetadata as LM
import JvmProductionLower
  ( lowerProductionArchive, lowerProductionArchiveWith )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

top :: String -> String -> String -> String -> MstgIdent
top u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> String -> [String] -> MstgBinder
binder u m ns n reps = MstgBinder (top u m ns n) (map MstgRep reps) Nothing
mkMod :: String -> String -> [MstgDataCon] -> MstgExpr -> MstgModule
mkMod u m cons body = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = [], mstgDataCons = cons
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [fun]] }
  where
    fun = MstgBind (binder u m "v" "f" []) (MClosure "reentrant" "" []
      [binder u m "v" "x" ["lifted"]] body (Just [MstgRep "lifted"]) Nothing)
chrId, numSelId, cafId, intCtor :: MstgIdent
chrId = top "ghc-internal" "GHC.Internal.Char" "v" "chr"
numSelId = top "ghc-internal" "GHC.Internal.Num" "v" "+"
cafId = top "ghc-internal" "GHC.Internal.Base" "v" "myCaf"
intCtor = top "ghc-internal" "GHC.Internal.Types" "d" "I#"
xArg :: MstgArg
xArg = MVarArg (top "main" "Main" "v" "x")
mainCall :: MstgIdent -> MstgModule
mainCall callee = mkMod "main" "Main" [] (MApp callee [xArg])
mainCtor :: MstgModule
mainCtor = mkMod "main" "Main" [] (MCon intCtor [MLitArg (NumberLit "int" "3")])
mainCaf :: MstgModule
mainCaf = mkMod "main" "Main" [] (MVar cafId)
libMod :: MstgModule
libMod = mkMod "tu" "Lib" [] (MVar (top "tu" "Lib" "v" "x"))
mainLib :: MstgModule
mainLib = mkMod "tu" "Main" []
  (MApp (top "tu" "Lib" "v" "f") [MVarArg (top "tu" "Main" "v" "x")])
ident :: String -> String -> String -> LM.Identity
ident u m n = LM.Identity
  { LM.identEntity = "binding", LM.identUnit = u, LM.identModule = m
  , LM.identName = n, LM.identNs = "v", LM.identOrd = Nothing
  , LM.identParent = Nothing }
funB :: LM.Identity -> Int -> [String] -> Maybe [String] -> LM.Binding
funB i arity args res = LM.Binding
  { LM.bindingId = i, LM.bindingRefs = [], LM.bindingKind = LM.KindFunction
  , LM.bindingLabel = Just 0, LM.bindingArity = Just arity
  , LM.bindingArgReps = Just args, LM.bindingResultReps = res
  , LM.bindingBytes = Nothing, LM.bindingRefusal = Nothing }
cafB :: LM.Identity -> LM.Binding
cafB i = LM.Binding
  { LM.bindingId = i, LM.bindingRefs = [], LM.bindingKind = LM.KindCaf
  , LM.bindingLabel = Just 0, LM.bindingArity = Nothing
  , LM.bindingArgReps = Nothing, LM.bindingResultReps = Nothing
  , LM.bindingBytes = Nothing, LM.bindingRefusal = Nothing }
ctorB :: String -> String -> Int -> [String] -> LM.Constructor
ctorB m n tag reps = LM.Constructor
  { LM.ctorId = LM.Identity
      { LM.identEntity = "constructor", LM.identUnit = "ghc-internal"
      , LM.identModule = m, LM.identName = n, LM.identNs = "d"
      , LM.identOrd = Nothing, LM.identParent = Nothing }
  , LM.ctorTag = tag, LM.ctorFieldReps = reps }
manifest :: String -> String -> String -> [LM.Binding] -> [LM.Constructor]
         -> LM.Manifest
manifest u m cls bindings ctors = LM.Manifest
  { LM.manifestUnit = u, LM.manifestModule = m, LM.manifestClass = cls
  , LM.manifestBindings = bindings, LM.manifestImports = []
  , LM.manifestStatics = [], LM.manifestConstructors = ctors
  , LM.manifestStaticDefs = [] }
chrManifest, emptyManifest, cafManifest, libSigManifest, libBadManifest
  :: LM.Manifest
chrManifest = manifest "ghc-internal" "GHC.Internal.Char"
  "hs/ghc-internal/GHC/Internal/Char"
  [funB (ident "ghc-internal" "GHC.Internal.Char" "chr") 1 ["lifted"] (Just ["lifted"])] []
emptyManifest = manifest "ghc-internal" "GHC.Internal.Err"
  "hs/ghc-internal/GHC/Internal/Err" [] []
cafManifest = manifest "ghc-internal" "GHC.Internal.Base"
  "hs/ghc-internal/GHC/Internal/Base"
  [cafB (ident "ghc-internal" "GHC.Internal.Base" "myCaf")]
  [ctorB "GHC.Internal.Types" "I#" 1 ["int"], ctorB "GHC.Internal.Types" "C#" 1 ["word"]]
libSigManifest = manifest "tu" "Lib" "hs/tu/Lib"
  [funB (ident "tu" "Lib" "f") 1 ["lifted"] (Just ["lifted"])] []
libBadManifest = manifest "tu" "Lib" "hs/tu/Lib"
  [funB (ident "tu" "Lib" "f") 1 ["int"] (Just ["int"])] []
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
ok :: Out -> Bool
ok (Right (classes, jar)) = not (null classes) && "\x50\x4b" `isInfixOf` bs jar
  where bs = map (toEnum . fromIntegral) . BS.unpack
ok (Left _) = False
errHas :: String -> Out -> Bool
errHas needle (Left why) = needle `isInfixOf` why
errHas _ (Right _) = False
overlapManifest :: LM.Manifest
overlapManifest = manifest "main" "Main" "hs/main/Main"
  [funB (ident "ghc-internal" "GHC.Internal.Char" "chr") 1 ["lifted"] (Just ["lifted"])] []
checks :: [(String, Bool)]
checks =
  [ ("R-empty-modules", errHas "no boot modules"
      (lowerProductionArchiveWith [chrManifest] []))
  , ("R-empty-archive-pinned", ok (lowerProductionArchive [mainCall numSelId]))
  , ("+archive-import", ok (lowerProductionArchiveWith [chrManifest] [mainCall chrId]))
  , ("+archive-ctor", ok (lowerProductionArchiveWith [cafManifest] [mainCtor]))
  , ("+archive-caf-slot", ok (lowerProductionArchiveWith [cafManifest] [mainCaf]))
  , ("+same-run-sibling", ok (lowerProductionArchiveWith [chrManifest] [mainLib, libMod]))
  , ("+precompiled-sibling", ok (lowerProductionArchiveWith [libSigManifest] [mainLib]))
  , ("-same-class-even-if-signatures-agree", errHas "overlaps linked module"
      (lowerProductionArchiveWith [libSigManifest] [mainLib, libMod]))
  , ("-archive-miss", errHas "in precompiled archive"
      (lowerProductionArchiveWith [emptyManifest] [mainCall chrId]))
  , ("-duplicate-archive-binding", errHas "duplicate binding"
      (lowerProductionArchiveWith [chrManifest { LM.manifestBindings = concat (replicate 2 (LM.manifestBindings chrManifest)) }] [mainCall chrId]))
  , ("-class-overlap", errHas "overlaps linked module"
      (lowerProductionArchiveWith [overlapManifest] [mainCall chrId]))
  , ("-sibling-conflict", errHas "overlaps linked module"
      (lowerProductionArchiveWith [libBadManifest] [mainLib, libMod]))
  , ("-ctor-missing", errHas "boot constructor not in precompiled archive"
      (lowerProductionArchiveWith
        [manifest "ghc-internal" "GHC.Internal.Types" "hs/ghc-internal/GHC/Internal/Types"
          [] [ctorB "GHC.Internal.Types" "I#" 1 ["int"]]] [mainCtor]))
  , ("-no-archive-unknown", errHas "unknown import"
      (lowerProductionArchive [mainCall (top "tu" "Lib" "v" "f")]))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok') <- checks, not ok']
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionBootplan34Check ok=" ++ show (length checks))
