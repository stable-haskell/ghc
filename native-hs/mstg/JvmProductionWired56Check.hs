-- SPDX-License-Identifier: Apache-2.0
-- | Text.Printf invokes patError through a CAF in a word-returning worker.
-- Test the importer against a real archive row with no LF info at the use.
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString.Char8 as BS
import Data.List (isInfixOf)
import JvmProductionLower (lowerProductionArchiveWith)
import qualified LinkMetadata as LM
import MstgAst

base :: String
base = "GHC.Internal.Control.Exception.Base"

lower :: String -> String -> String -> Either String Bool
lower unit name lf = do
  (classes, _) <- lowerProductionArchiveWith [archive] [program]
  pure (any (BS.isInfixOf (BS.pack "dead-end CAF returned unexpectedly") . snd) classes)
  where
    runtimeId = MstgIdent (Just unit) (Just base) "v" name Nothing Nothing
    top n = MstgIdent (Just "main") (Just "Text.Printf") "v" n Nothing Nothing
    remote = LM.Identity { LM.identEntity = "binding", LM.identUnit = unit
      , LM.identModule = base, LM.identName = name, LM.identNs = "v"
      , LM.identOrd = Nothing, LM.identParent = Nothing }
    archive = LM.Manifest
      { LM.manifestUnit = unit, LM.manifestModule = base
      , LM.manifestClass = "hs/" ++ unit ++ "/GHC/Internal/Control/Exception/Base"
      , LM.manifestBindings = [LM.Binding
          { LM.bindingId = remote, LM.bindingRefs = []
          , LM.bindingKind = LM.KindFunction, LM.bindingLabel = Just 0
          , LM.bindingArity = Just 1, LM.bindingArgReps = Just ["addr"]
          , LM.bindingResultReps = Just ["lifted"], LM.bindingBytes = Nothing
          , LM.bindingRefusal = Nothing }]
      , LM.manifestImports = [], LM.manifestStatics = []
      , LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
    binder i r = MstgBinder i [MstgRep r] Nothing
    caf = MstgBind (binder (top "lvl31") "lifted")
      (MClosure "updatable" "caf" [] [] (MApp runtimeId [MVarArg (top "msg")])
        (Just [MstgRep "lifted"]) Nothing)
    use = MstgBind (binder (top "$wfmtu") "lifted")
      (MClosure "reentrant" "dont-care" []
        [binder (MstgIdent Nothing Nothing "v" "n" Nothing (Just 0)) "int"]
        (MVar (top "lvl31")) (Just [MstgRep "word"]) Nothing)
    program = MstgModule
      { mstgUnit = "main", mstgName = "Text.Printf", mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [], mstgTyCons = []
      , mstgExternals = [MstgExternal runtimeId 1 lf "other" (Just [MstgRep "lifted"]) Nothing]
      , mstgItems = [MStringItem (binder (top "msg") "addr") "626f6f6d",
                     MBindGroup False [caf,use]] }

main :: IO ()
main = do
  let yes n = case lower "ghc-internal" n "absent" of
        Right True -> pure ()
        v -> fail (n ++ ": " ++ show v)
      refused v = unless (either (isInfixOf "static slot in word position") (const False) v)
        (fail ("unexpected import result: " ++ show v))
  mapM_ yes ["patError","recConError","recSelError","typeError",
             "noMethodBindingError","nonExhaustiveGuardsError"]
  refused (lower "user" "patError" "absent")
  refused (lower "ghc-internal" "patternFailure" "absent")
  refused (lower "ghc-internal" "patError" "function")
