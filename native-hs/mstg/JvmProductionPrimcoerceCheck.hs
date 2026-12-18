-- SPDX-License-Identifier: Apache-2.0
-- | Triad for erased @coercionToken@# in value position
-- (Goal 0037, probe22: @unbound variable coercionToken@# at
-- @coercible_sel@\\/@eq_sel@\\/@heq_sel@). Pinned-corpus evidence
-- (@demo-bootlib\\/docs@, 207 modules): exactly three zero-argument
-- applications of a zero-width external in value position, all
-- @coercionToken@# (@ghc-internal\\/GHC.Internal.Prim\\/v@, external
-- reps @[]@, arity 0) returning the empty-reps result; the adapter
-- collapses the zero-argument application to a bare @MVar@, which
-- 'lowerVarTail' refused as unbound because it is never a
-- void-formal actual. No other zero-width global (@realWorld@#,
-- @void@#) occurs in value position in the corpus.
--
-- * Regression: @g@ returns the token as its whole empty-reps
--   result, in both @MVar@ and @MApp f []@ spellings (pre-fix
--   @Left "unbound variable coercionToken#"@; post-fix @Right@).
-- * Positive: the @[void]@ external-reps spelling is admitted with
--   the same evidence, mirroring 'voidFormalArg'.
-- * Negative: undeclared, duplicate or non-empty external reps, a
--   wrong-unit twin, the token at a reference\\/word result, the
--   token applied to an argument, and an unevidenced @realWorld@#
--   in value position all refuse fail-closed (evidenced
--   @realWorld@# is admitted only in State# result position; see
--   'JvmProductionRwtailCheck').
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionPrimcoerceCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "ghc-internal"; moduleName = "GHC.Internal.PrimcoerceCheck"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just moduleName) "v" name Nothing Nothing

glob :: String -> String -> String -> String -> MstgIdent
glob u md ns name = MstgIdent (Just u) (Just md) ns name Nothing Nothing

coercionGlobal, realWorldGlobal, evilGlobal :: MstgIdent
coercionGlobal = glob unitName "GHC.Internal.Prim" "v" "coercionToken#"
realWorldGlobal = glob unitName "GHC.Internal.Prim" "v" "realWorld#"
evilGlobal = glob "evil" "GHC.Internal.Prim" "v" "coercionToken#"

loc :: String -> Integer -> MstgIdent
loc name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)

arg :: String -> [String] -> Integer -> MstgBinder
arg name reps ord = MstgBinder (loc name ord) (map MstgRep reps) Nothing

xI :: MstgIdent
xI = loc "x" 1

-- | @g x = token@ with declared result reps @res@.
funVar :: MstgIdent -> [String] -> MstgBind
funVar tok res = MstgBind (MstgBinder (top "g") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] [arg "x" ["lifted"] 1]
    (MVar tok) (Just (map MstgRep res)) Nothing)

-- | @g x = token <args>@ with declared result reps @res@.
funApp :: MstgIdent -> [MstgArg] -> [String] -> MstgBind
funApp tok args res = MstgBind (MstgBinder (top "g") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] [arg "x" ["lifted"] 1]
    (MApp tok args) (Just (map MstgRep res)) Nothing)

ext :: MstgIdent -> [MstgRep] -> MstgExternal
ext v reps = MstgExternal v 0 "absent" "other" (Just reps) Nothing

mkModule :: [MstgExternal] -> MstgBind -> MstgModule
mkModule exts b = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = exts
  , mstgItems = [MBindGroup False [b]] }

runMod :: MstgModule -> Either String [(String, BS.ByteString)]
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right classes

voidExts :: [MstgExternal]
voidExts = [ext coercionGlobal []]

main :: IO ()
main = do
  -- Regression + positive: bare-variable and zero-argument-app
  -- spellings of the erased token as the whole empty result, under
  -- both zero-width external-reps spellings.
  expectRight "MVar token, [] reps"
    (mkModule voidExts (funVar coercionGlobal []))
  expectRight "MVar token, [void] reps"
    (mkModule [ext coercionGlobal [MstgRep "void"]] (funVar coercionGlobal []))
  expectRight "MApp token [], [] reps"
    (mkModule voidExts (funApp coercionGlobal [] []))
  -- Negative: evidence must be exact and singular.
  expectLeft "undeclared token" "unbound variable coercionToken#"
    (mkModule [] (funVar coercionGlobal []))
  expectLeft "duplicate external rows" "unbound variable coercionToken#"
    (mkModule [ext coercionGlobal [], ext coercionGlobal []] (funVar coercionGlobal []))
  expectLeft "non-empty external reps" "unbound variable coercionToken#"
    (mkModule [ext coercionGlobal [MstgRep "word"]] (funVar coercionGlobal []))
  expectLeft "wrong-unit twin" "unbound variable coercionToken#"
    (mkModule [ext evilGlobal []] (funVar evilGlobal []))
  -- Negative: the erased value has no lane in any other result
  -- shape, and takes no arguments.
  expectLeft "token at reference result" "erased coercionToken#"
    (mkModule voidExts (funVar coercionGlobal ["lifted"]))
  expectLeft "token at word result" "erased coercionToken#"
    (mkModule voidExts (funVar coercionGlobal ["int"]))
  expectLeft "token applied to an argument" "zero-argument"
    (mkModule voidExts (funApp coercionGlobal [MVarArg xI] []))
  -- Negative: @realWorld@# needs its own zero-width evidence in
  -- value position (the evidenced State# shape is covered by
  -- 'JvmProductionRwtailCheck'); unevidenced it refuses.
  expectRight "evidenced realWorld# in value position"
    (mkModule [ext realWorldGlobal []] (funVar realWorldGlobal []))
  expectLeft "unevidenced realWorld# in value position" "unbound variable realWorld#"
    (mkModule [] (funVar realWorldGlobal []))
  putStrLn "JvmProductionPrimcoerceCheck: ok"
  where
    expectRight name mm = case runMod mm of
      Left why -> die (name ++ ": unexpectedly refused: " ++ why)
      Right classes -> unless (not (null classes))
        (die (name ++ ": emitted no classes"))
    expectLeft name needle mm = case runMod mm of
      Right _ -> die (name ++ ": unexpectedly accepted")
      Left why -> unless (needle `isInfixOf` why)
        (die (name ++ ": refusal lacks '" ++ needle ++ "': " ++ why))
    die msg = hPutStrLn stderr msg >> exitFailure
