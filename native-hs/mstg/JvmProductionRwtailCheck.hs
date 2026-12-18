-- SPDX-License-Identifier: Apache-2.0
-- | Triad for erased @realWorld@# in State# result position
-- (T7643: @foo _ = unsafeCoerce# realWorld@# at
-- @() -> State# RealWorld@). After unarisation the pinned frontend
-- emits @foo1 = \\ds -> realWorld@#@ with empty result reps and a
-- zero-width @realWorld@# external (arity 0, reps @[]@): a bare
-- variable in the empty-reps tail position, never an ordinary call
-- or a primop operand. Lowering refused it as unbound.
--
-- * Regression (+): the exact @foo1@ shape, its @foo@ wrapper
--   calling it in the empty-reps tail, the @[void]@ external-reps
--   spelling, and the nullary @MApp realWorld@# @[]@ spelling all
--   emit through the production emitter.
-- * Negative (-): undeclared, duplicate or non-empty external
--   reps, wrong-unit\\/module\\/namespace twins, a lexically
--   shadowed @realWorld@# binder, the token at a reference\\/word
--   result, the token applied to an argument, and the token as a
--   word actual to an ordinary function all refuse fail-closed.
--   State#-token consumption by primops and void formals is
--   unchanged (see 'JvmProductionVoidargCheck').
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionRwtailCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "ghc-internal"; moduleName = "GHC.Internal.RwtailCheck"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just moduleName) "v" name Nothing Nothing

glob :: String -> String -> String -> String -> MstgIdent
glob u md ns name = MstgIdent (Just u) (Just md) ns name Nothing Nothing

realWorldGlobal :: MstgIdent
realWorldGlobal = glob unitName "GHC.Internal.Prim" "v" "realWorld#"

loc :: String -> Integer -> MstgIdent
loc name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)

arg :: String -> [String] -> Integer -> MstgBinder
arg name reps ord = MstgBinder (loc name ord) (map MstgRep reps) Nothing

xI :: MstgIdent
xI = loc "x" 1

fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun name args res body = MstgBind (MstgBinder (top name) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)

-- | @g x = token@ with declared result reps @res@.
funVar :: MstgIdent -> [String] -> MstgBind
funVar tok res = fun "g" [arg "x" ["lifted"] 1] res (MVar tok)

-- | @g x = token <args>@ with declared result reps @res@.
funApp :: MstgIdent -> [MstgArg] -> [String] -> MstgBind
funApp tok args res = fun "g" [arg "x" ["lifted"] 1] res (MApp tok args)

ext :: MstgIdent -> [MstgRep] -> MstgExternal
ext v reps = MstgExternal v 0 "absent" "other" (Just reps) Nothing

mkModule :: [MstgExternal] -> [MstgBind] -> MstgModule
mkModule exts binds = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }

runMod :: MstgModule -> Either String [(String, BS.ByteString)]
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right classes

voidExts :: [MstgExternal]
voidExts = [ext realWorldGlobal []]

-- | The exact T7643 pair: @foo1 ds = realWorld@#@ (reps @[]@) and
-- @foo eta = foo1 eta@ (reps @[]@).
t7643Module :: MstgModule
t7643Module = mkModule voidExts
  [ fun "foo1" [arg "ds" ["lifted"] 1] [] (MVar realWorldGlobal)
  , fun "foo" [arg "eta" ["lifted"] 1] [] (MApp (top "foo1") [MVarArg (loc "eta" 1)]) ]

-- | A lexically shadowed token: the formal carries the global
-- identity, so the body variable is the local, not the token.
shadowedModule :: MstgModule
shadowedModule = mkModule voidExts
  [ MstgBind (MstgBinder (top "g") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        [MstgBinder realWorldGlobal [MstgRep "lifted"] Nothing]
        (MVar realWorldGlobal) (Just []) Nothing) ]

-- | The token as a word actual to an ordinary function.
wordActualModule :: MstgModule
wordActualModule = mkModule voidExts
  [ fun "f" [arg "y" ["int"] 1] ["int"] (MVar (loc "y" 1))
  , fun "entry" [arg "a" ["int"] 5] ["int"] (MApp (top "f") [MVarArg realWorldGlobal]) ]

impostors :: [(String, MstgIdent)]
impostors =
  [ ("wrong unit", glob "evil" "GHC.Internal.Prim" "v" "realWorld#")
  , ("wrong module", glob unitName "GHC.Internal.Prim.Ext" "v" "realWorld#")
  , ("wrong namespace", glob unitName "GHC.Internal.Prim" "d" "realWorld#") ]

main :: IO ()
main = do
  -- Regression + positive: bare-variable, wrapper-call and
  -- zero-argument-app spellings in the empty-reps result, under
  -- both zero-width external-reps spellings.
  expectRight "T7643 foo1/foo pair"
    t7643Module
  expectRight "MVar token, [void] reps"
    (mkModule [ext realWorldGlobal [MstgRep "void"]] [funVar realWorldGlobal []])
  expectRight "MApp token [], [] reps"
    (mkModule voidExts [funApp realWorldGlobal [] []])
  -- Negative: evidence must be exact and singular.
  expectLeft "undeclared token" "unbound variable realWorld#"
    (mkModule [] [funVar realWorldGlobal []])
  expectLeft "duplicate external rows" "unbound variable realWorld#"
    (mkModule [ext realWorldGlobal [], ext realWorldGlobal []] [funVar realWorldGlobal []])
  expectLeft "non-empty external reps" "unbound variable realWorld#"
    (mkModule [ext realWorldGlobal [MstgRep "word"]] [funVar realWorldGlobal []])
  mapM_ (\(n, t) -> expectLeft n "unbound variable realWorld#"
    (mkModule [ext t []] [funVar t []])) impostors
  expectLeft "shadowed token binder" ""
    shadowedModule
  -- Negative: the erased value has no lane in any other result
  -- shape, takes no arguments, and is not a word actual.
  expectLeft "token at reference result" "erased realWorld#"
    (mkModule voidExts [funVar realWorldGlobal ["lifted"]])
  expectLeft "token at word result" "erased realWorld#"
    (mkModule voidExts [funVar realWorldGlobal ["int"]])
  expectLeft "token applied to an argument" "zero-argument"
    (mkModule voidExts [funApp realWorldGlobal [MVarArg xI] []])
  expectLeft "token as word actual" ""
    wordActualModule
  putStrLn "JvmProductionRwtailCheck: ok"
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
