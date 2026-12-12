-- SPDX-License-Identifier: Apache-2.0
-- | Triad for erased void-formal actuals @coercionToken#@ and
-- @realWorld#@ in 'JvmProductionLower' (Goal 0037, probe16 void-arg
-- refusals: 34 entries). Pinned-corpus evidence
-- (@demo-bootlib\/docs@): both globals are @ghc-internal\/
-- GHC.Internal.Prim\/v@ with external reps @[]@; @coercionToken#@
-- occurs 72 times at void formals of @Data@\/@Type.Coercion@\/
-- @Type.Equality@\/@Typeable@ workers, and @realWorld#@ is passed at
-- ordinary tail-call void formals (@bigNatFromByteArrayBE#[int,
-- word,word,void shape], @$wallocaBytesAligned@, @$wunpack@), the
-- same callees elsewhere called with @void#@. Both were missing
-- from the exact-identity token list, so 'lowerCallTail' refused
-- them as "non-state-token argument for void formal".
--
-- * Regression: @g@ tail-calls @f@ with each token at @f@'s void
--   formal (pre-fix @Left@; post-fix @Right@ with the same emitted
--   @Info@ shapes as the @void#@ case).
-- * Positive: @void#@ still accepted; emitted class bytes carry
--   @f@\/@g@ Info tuples (words, refs, logical arity 2).
-- * Negative: a value variable at a void formal, either token in
--   a wrong unit\/module\/namespace, and either token at a value
--   formal all refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionVoidargCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "ghc-internal"; moduleName = "GHC.Internal.VoidargCheck"
top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just moduleName) "v" name Nothing Nothing
glob :: String -> String -> String -> String -> MstgIdent
glob unit md ns name = MstgIdent (Just unit) (Just md) ns name Nothing Nothing
voidGlobal, coercionGlobal, realWorldGlobal :: MstgIdent
voidGlobal = glob unitName "GHC.Internal.Prim" "v" "void#"
coercionGlobal = glob unitName "GHC.Internal.Prim" "v" "coercionToken#"
realWorldGlobal = glob unitName "GHC.Internal.Prim" "v" "realWorld#"
loc :: String -> Integer -> MstgIdent
loc name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)
arg :: String -> [String] -> Integer -> MstgBinder
arg name reps ord = MstgBinder (loc name ord) (map MstgRep reps) Nothing
xI, sV2, yI :: MstgIdent
xI = loc "x" 1; sV2 = loc "s2" 3; yI = loc "y" 4
fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun name args res body = MstgBind (MstgBinder (top name) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
fBind :: MstgBind
fBind = fun "f" [arg "x" ["int"] 1, arg "s" ["void"] 2] ["int"] (MVar xI)
-- | @g@ tail-calls @f y <token>@: token sits at @f@'s void formal.
callWith :: MstgIdent -> MstgModule
callWith token = mkModule [fBind
  , fun "g" [arg "s2" ["void"] 3, arg "y" ["int"] 4] ["int"]
      (MApp (top "f") [MVarArg yI, MVarArg token])]
-- | Same call with a value variable at the void formal.
callValueAtVoid :: MstgModule
callValueAtVoid = mkModule [fBind
  , fun "g" [arg "s2" ["void"] 3, arg "y" ["int"] 4] ["int"]
      (MApp (top "f") [MVarArg yI, MVarArg yI])]
-- | Token at @f@'s value (int) formal instead.
callTokenAtValue :: MstgIdent -> MstgModule
callTokenAtValue token = mkModule [fBind
  , fun "g" [arg "s2" ["void"] 3, arg "y" ["int"] 4] ["int"]
      (MApp (top "f") [MVarArg token, MVarArg sV2])]
mkModule :: [MstgBind] -> MstgModule
mkModule binds = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals =
      [MstgExternal v 0 "absent" "other" (Just []) Nothing
      | v <- [coercionGlobal, realWorldGlobal]]
  , mstgItems = [MBindGroup False binds] }
runMod :: MstgModule -> Either String [(String, BS.ByteString)]
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right classes
bytesText :: [(String, BS.ByteString)] -> String
bytesText = concatMap (map (toEnum . fromEnum) . BS.unpack . snd)
-- (-) same-named tokens in a wrong unit/module/namespace.
impostors :: [(String, MstgIdent)]
impostors =
  [ ("coercionToken# wrong unit", glob "evil" "GHC.Internal.Prim" "v" "coercionToken#")
  , ("coercionToken# wrong module", glob unitName "GHC.Internal.Prim.Ext" "v" "coercionToken#")
  , ("coercionToken# wrong namespace", glob unitName "GHC.Internal.Prim" "d" "coercionToken#")
  , ("realWorld# wrong unit", glob "evil" "GHC.Internal.Prim" "v" "realWorld#")
  , ("realWorld# wrong module", glob unitName "GHC.Internal.Prim.Ext" "v" "realWorld#")
  , ("realWorld# wrong namespace", glob unitName "GHC.Internal.Prim" "d" "realWorld#") ]
main :: IO ()
main = do
  -- Regression + positive: both tokens at the void formal emit the
  -- same Info shapes as the long-standing void# case (f: 1 word,
  -- 0 refs, logical arity 2; g likewise).
  mapM_ (\t -> expectRight "token at void formal" (callWith t)
    ["0,1,1,0,2,0,0,0;", "1,1,1,0,2,0,0,0;"])
    [coercionGlobal, realWorldGlobal, voidGlobal]
  expectLeft "undeclared token" "void formal"
    ((callWith realWorldGlobal) { mstgExternals = [] })
  expectLeft "nonempty external rep" "void formal"
    ((callWith coercionGlobal) { mstgExternals =
      [MstgExternal coercionGlobal 0 "absent" "other" (Just [MstgRep "word"]) Nothing] })
  expectLeft "value var at void formal" "void formal" callValueAtVoid
  mapM_ (\(n, t) -> expectLeft n "void formal" (callWith t)) impostors
  mapM_ (\t -> expectLeft "token at value formal" "" (callTokenAtValue t))
    [coercionGlobal, realWorldGlobal]
  putStrLn "JvmProductionVoidargCheck: ok"
  where
    expectRight name mm needles = case runMod mm of
      Left why -> die (name ++ ": unexpectedly refused: " ++ why)
      Right classes -> mapM_ (\n -> unless (n `isInfixOf` bytesText classes)
        (die (name ++ ": emitted class lacks Info shape " ++ n))) needles
    expectLeft name needle mm = case runMod mm of
      Right _ -> die (name ++ ": unexpectedly accepted")
      Left why -> unless (needle `isInfixOf` why)
        (die (name ++ ": refusal lacks '" ++ needle ++ "': " ++ why))
    die msg = hPutStrLn stderr msg >> exitFailure
