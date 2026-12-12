-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for byte-array resize\/contents\/pinned primops
-- (slot bytesize, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @shrinkMutableByteArray#@ \/ @resizeMutableByteArray#@
--   \/ @byteArrayContents#@ \/ @mutableByteArrayContents#@ \/
--   @is*ByteArray*Pinned#@ as @MOp@ nodes refused as unsupported.
-- * Positive: each emits its exact uncharged @ByteArrayOps@ call
--   (typed @ByteArray@ overloads behind a checkcast for
--   shrink\/resize\/flags; the @(Object)Addr@ contents overloads with
--   no adapter), in multi-scrutinee and tail positions.
-- * Negative: arity, state token, carrier shape, result reps, and
--   out-of-family spellings refuse fail-closed.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionBytesizeCheck
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "BytesizeCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidGlobal :: MstgIdent
voidGlobal = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
baId, iId, fId :: MstgIdent
baId = loc "ba" 1; iId = loc "i" 3; fId = loc "f" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
mkMod :: MstgExpr -> [String] -> [MstgBinder] -> MstgModule
mkMod body res entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep res)) Nothing)
-- | @entry -> case prim args of MkSolo# f -> f@ (multi scrutinee).
refMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
refMod prim rep args entryArgs = mkMod body [rep] entryArgs
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
-- | @entry -> case prim args of s2 -> 7@ (void-result sequencing).
seqMod :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
seqMod prim args entryArgs = mkMod body ["int"] entryArgs
  where
    scrut = MOp (MPrimOp prim) args [] Nothing
    unit = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
    body = MCase scrut (b "s2" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt unit) [] (MLit (NumberLit "int" "7"))]
-- | @entry -> prim args@ (tail position).
tailMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
tailMod prim rep args entryArgs =
  mkMod (MOp (MPrimOp prim) args [MstgRep rep] Nothing) [rep] entryArgs
stdBaArgs :: [MstgBinder]
stdBaArgs = [b "ba" ["unlifted"] 1, b "i" ["int"] 3]
baOnly :: [MstgBinder]
baOnly = [b "ba" ["unlifted"] 1]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> String -> Either String ProductionProgram -> String -> IO ()
expectCall label desc res meth = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/ByteArrayOps" prog
                      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no ByteArrayOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
resizeArgs :: [MstgArg]
resizeArgs = [MVarArg baId, MVarArg iId, MVarArg voidGlobal]
contentsDesc :: String
contentsDesc = "(Ljava/lang/Object;)Lghcjvm/rts/Addr;"
main :: IO ()
main = do
  -- (+) shrink is state-only; resize returns the carrier reference.
  expectCall "shrink-var" "(Lghcjvm/rts/ByteArray;J)V"
    (runMod (seqMod "shrinkMutableByteArray#" resizeArgs stdBaArgs)) "shrink"
  expectCall "shrink-lit" "(Lghcjvm/rts/ByteArray;J)V"
    (runMod (seqMod "shrinkMutableByteArray#"
      [MVarArg baId, intL "4", MVarArg voidGlobal] baOnly)) "shrink"
  expectCall "resize-multi" "(Lghcjvm/rts/ByteArray;J)Lghcjvm/rts/ByteArray;"
    (runMod (refMod "resizeMutableByteArray#" "unlifted" resizeArgs stdBaArgs)) "resize"
  expectCall "resize-tail" "(Lghcjvm/rts/ByteArray;J)Lghcjvm/rts/ByteArray;"
    (runMod (tailMod "resizeMutableByteArray#" "unlifted"
      [MVarArg baId, intL "9", MVarArg voidGlobal] baOnly)) "resize"
  -- (+) contents take the Object overload, no ByteArray adapter.
  mapM_ (\(p, m) -> expectCall p contentsDesc
    (runMod (refMod p "addr" [MVarArg baId] baOnly)) m)
    [("byteArrayContents#", "byteArrayContents")
    ,("mutableByteArrayContents#", "mutableByteArrayContents")]
  -- (+) pinned flags are pure long results, in multi and tail spots.
  expectCall "isByteArrayPinned#-multi" "(Lghcjvm/rts/ByteArray;)J"
    (runMod (refMod "isByteArrayPinned#" "int" [MVarArg baId] baOnly)) "isPinned"
  expectCall "isMutableByteArrayPinned#-tail" "(Lghcjvm/rts/ByteArray;)J"
    (runMod (tailMod "isMutableByteArrayPinned#" "int" [MVarArg baId] baOnly)) "isPinned"
  mapM_ (\(p, m) -> expectCall p "(Lghcjvm/rts/ByteArray;)J"
    (runMod (refMod p "int" [MVarArg baId] baOnly)) m)
    [("isByteArrayWeaklyPinned#", "isWeaklyPinned")
    ,("isMutableByteArrayWeaklyPinned#", "isWeaklyPinned")]
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "shrink-arity-2" (runMod (seqMod "shrinkMutableByteArray#"
    [MVarArg baId, MVarArg iId] stdBaArgs)) "arity/state"
  expectLeft "shrink-bad-state" (runMod (seqMod "shrinkMutableByteArray#"
    [MVarArg baId, MVarArg iId, MVarArg iId] stdBaArgs)) "arity/state"
  expectLeft "resize-wrong-reps" (runMod (refMod "resizeMutableByteArray#" "int"
    resizeArgs stdBaArgs)) "result reps"
  expectLeft "resize-literal-carrier" (runMod (refMod "resizeMutableByteArray#" "unlifted"
    [intL "1", MVarArg iId, MVarArg voidGlobal] stdBaArgs)) "carrier must be a variable"
  expectLeft "contents-arity-2" (runMod (refMod "byteArrayContents#" "addr"
    [MVarArg baId, MVarArg voidGlobal] baOnly)) "arity/state"
  expectLeft "mutable-contents-wrong-reps" (runMod (tailMod "mutableByteArrayContents#" "int"
    [MVarArg baId] baOnly)) "result reps"
  expectLeft "pinned-wrong-reps" (runMod (refMod "isByteArrayPinned#" "word"
    [MVarArg baId] baOnly)) "result reps"
  expectLeft "pinned-arity-0" (runMod (refMod "isMutableByteArrayWeaklyPinned#" "int"
    [] baOnly)) "arity/state"
  -- (-) spellings outside the family refuse fail-closed.
  expectLeft "resizeByteArray#-outside" (runMod (refMod "resizeByteArray#" "unlifted"
    resizeArgs stdBaArgs)) ""
  putStrLn "JvmProductionBytesizeCheck: ok"
