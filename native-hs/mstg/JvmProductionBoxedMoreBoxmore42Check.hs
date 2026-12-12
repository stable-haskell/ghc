-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for boxed-array clone\/freeze\/thaw primops as
-- @MOp@ scrutinees (boxed-more, Goal 0037), through the public
-- emitter only ('lowerProductionArchive'):
--
-- * Regression: @cloneArray#@, @cloneMutableArray#@,
--   @cloneSmallArray#@, @cloneSmallMutableArray#@, @freezeArray#@,
--   @freezeSmallArray#@, @thawArray#@, @thawSmallArray#@ and
--   @unsafeThawSmallArray#@ (the bare primops inside
--   @GHC.Internal.PrimopWrappers@) were refused as unsupported
--   primops in production lowering.
-- * Positive: the frozen rows emit @HsArray.freezeSlice@, the
--   mutable-copy rows emit @HsArray.cloneSlice@, and
--   @unsafeThawSmallArray#@ emits @HsArray.unsafeThaw@.
-- * Negative: wrong arity (stateful and pure rows), a non-token
--   @State#@, a literal carrier, a word-lane carrier, and a word
--   result rep refuse fail-closed; @unsafeThawArray#@ stays owned
--   by its existing helper and is not re-claimed here.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionBoxedMoreBoxmore42Check
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "BoxedMoreBoxmore42Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
arrId, offId, nId, sId, valId :: MstgIdent
arrId = loc "arr" 1; offId = loc "off" 2; nId = loc "n" 3
sId = loc "s" 4; valId = loc "val" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
bindMod :: MstgExpr -> [MstgBinder] -> MstgModule
bindMod body entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "lifted"]) Nothing)
-- | @entry args -> case prim args of MkSolo# f -> f@ (one ref result).
refMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
refMod prim rep args entryArgs = bindMod body entryArgs
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 3] (MVar (loc "f" 3))]
sliceStateArgs, slicePureArgs, thawArgs :: [MstgArg]
sliceStateArgs = [MVarArg arrId, MVarArg offId, MVarArg nId, MVarArg sId]
slicePureArgs = [MVarArg arrId, MVarArg offId, MVarArg nId]
thawArgs = [MVarArg arrId, MVarArg sId]
sliceStateEntry, slicePureEntry, thawEntry :: [MstgBinder]
sliceStateEntry = [b "arr" ["unlifted"] 1, b "off" ["int"] 2
                  , b "n" ["int"] 3, b "s" ["void"] 4]
slicePureEntry = [b "arr" ["unlifted"] 1, b "off" ["int"] 2, b "n" ["int"] 3]
thawEntry = [b "arr" ["unlifted"] 1, b "s" ["void"] 4]
runMod :: MstgModule -> Either String String
runMod mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack . snd) classes)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> IO ()
expectCall label mm meth = case runMod mm of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right bytes -> unless ("ghcjvm/rts/HsArray" `isInfixOf` bytes
                        && meth `isInfixOf` bytes)
    (failCheck (label ++ " emitted no HsArray." ++ meth))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label mm needle = case runMod mm of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: every admitted primop emits its RTS call.
  expectCall "freezeArray#" (refMod "freezeArray#" "unlifted"
    sliceStateArgs sliceStateEntry) "freezeSlice"
  expectCall "freezeSmallArray#" (refMod "freezeSmallArray#" "unlifted"
    sliceStateArgs sliceStateEntry) "freezeSlice"
  expectCall "cloneArray#" (refMod "cloneArray#" "unlifted"
    slicePureArgs slicePureEntry) "freezeSlice"
  expectCall "cloneSmallArray#" (refMod "cloneSmallArray#" "unlifted"
    slicePureArgs slicePureEntry) "freezeSlice"
  expectCall "cloneMutableArray#" (refMod "cloneMutableArray#" "unlifted"
    sliceStateArgs sliceStateEntry) "cloneSlice"
  expectCall "cloneSmallMutableArray#" (refMod "cloneSmallMutableArray#"
    "unlifted" sliceStateArgs sliceStateEntry) "cloneSlice"
  expectCall "thawArray#" (refMod "thawArray#" "unlifted"
    sliceStateArgs sliceStateEntry) "cloneSlice"
  expectCall "thawSmallArray#" (refMod "thawSmallArray#" "unlifted"
    sliceStateArgs sliceStateEntry) "cloneSlice"
  expectCall "unsafeThawSmallArray#" (refMod "unsafeThawSmallArray#"
    "unlifted" thawArgs thawEntry) "unsafeThaw"
  -- (-) malformed in-family shapes refuse before any RTS call.
  expectLeft "freeze-arity" (refMod "freezeArray#" "unlifted"
    slicePureArgs sliceStateEntry) "arity"
  expectLeft "clone-pure-arity" (refMod "cloneArray#" "unlifted"
    sliceStateArgs sliceStateEntry) "arity"
  expectLeft "thaw-arity" (refMod "unsafeThawSmallArray#" "unlifted"
    sliceStateArgs sliceStateEntry) "arity"
  expectLeft "freeze-state" (refMod "freezeArray#" "unlifted"
    [MVarArg arrId, MVarArg offId, MVarArg nId, MVarArg valId]
    (slicePureEntry ++ [b "val" ["lifted"] 5])) "state token"
  expectLeft "clone-literal-carrier" (refMod "cloneMutableArray#"
    "unlifted" [intL "1", MVarArg offId, MVarArg nId, MVarArg sId]
    sliceStateEntry) "carrier"
  expectLeft "thaw-word-carrier" (refMod "thawArray#" "unlifted"
    sliceStateArgs
    [b "arr" ["int"] 1, b "off" ["int"] 2, b "n" ["int"] 3
    , b "s" ["void"] 4]) "word"
  expectLeft "freeze-word-reps" (refMod "freezeArray#" "int"
    sliceStateArgs sliceStateEntry) "result reps"
  putStrLn "JvmProductionBoxedMoreBoxmore42Check: ok"
