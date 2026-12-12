-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for unsafe-thaw / fetch-NAND byte-array primops
-- (slot thaw51, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: thaw \/ both NAND primops as @MOp@ nodes refused as
--   unsupported in the pinned-corpus sweep (thaw also in reference
--   position); the eager @fetchNandWord@ call was wrong semantics.
-- * Positive: thaw emits the aliasing @ByteArrayOps.thaw@ call behind
--   a checkcast; both NAND primops are terminal resumable transfers
--   installing @NandResume.arrayFrame@ \/ @addrFrame@ (never the
--   spinning @fetchNandWord@), multi-scrutinee and tail positions.
-- * Negative: arity, state token, carrier shape, and result reps
--   refuse fail-closed.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionThaw51Check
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
unitName = "main"; moduleName = "Thaw51Check"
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
baId, iId, vId, fId :: MstgIdent
baId = loc "ba" 1; iId = loc "i" 3; vId = loc "v" 5; fId = loc "f" 7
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
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 7] (MVar fId)]
-- | @entry -> prim args@ (tail position).
tailMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
tailMod prim rep args entryArgs =
  mkMod (MOp (MPrimOp prim) args [MstgRep rep] Nothing) [rep] entryArgs
baOnly, stdArgs, addrArgs :: [MstgBinder]
baOnly = [b "ba" ["unlifted"] 1]
stdArgs = [b "ba" ["unlifted"] 1, b "i" ["int"] 3, b "v" ["int"] 5]
addrArgs = [b "ba" ["addr"] 1, b "v" ["word"] 5]
nandArgs, nandAddrArgs :: [MstgArg]
nandAddrArgs = [MVarArg baId, MVarArg vId, MVarArg voidGlobal]
nandArgs = [MVarArg baId, MVarArg iId, MVarArg vId, MVarArg voidGlobal]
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
expectNand :: String -> Either String ProductionProgram -> String -> IO ()
expectNand label res frame = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> do
    unless (all (`hasUtf8` prog) ["ghcjvm/rts/NandResume", frame, frameDesc,
            "clearResultBank", "next"])
      (failCheck (label ++ " emitted no NandResume." ++ frame ++ " terminal transfer"))
    unless (not (hasUtf8 "fetchNandWord" prog))
      (failCheck (label ++ " emitted the retired spinning fetchNandWord call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
thawDesc, frameDesc :: String
thawDesc = "(Lghcjvm/rts/ByteArray;)Lghcjvm/rts/ByteArray;"
frameDesc = "()Lghcjvm/rts/Info;"
main :: IO ()
main = do
  -- (+) thaw aliases the carrier reference, multi and tail.
  expectCall "thaw-multi" thawDesc
    (runMod (refMod "unsafeThawByteArray#" "unlifted"
      [MVarArg baId, MVarArg voidGlobal] baOnly)) "thaw"
  expectCall "thaw-tail" thawDesc
    (runMod (tailMod "unsafeThawByteArray#" "unlifted"
      [MVarArg baId, MVarArg voidGlobal] baOnly)) "thaw"
  -- (+) fetch-NAND (array) is a terminal resumable transfer.
  expectNand "nand-multi"
    (runMod (refMod "fetchNandIntArray#" "int" nandArgs stdArgs)) "arrayFrame"
  expectNand "nand-tail"
    (runMod (tailMod "fetchNandIntArray#" "int"
      [MVarArg baId, intL "2", intL "6", MVarArg voidGlobal] baOnly)) "arrayFrame"
  -- (+) fetch-NAND (addr) is the word-lane terminal transfer.
  expectNand "nand-addr-multi"
    (runMod (refMod "fetchNandWordAddr#" "word" nandAddrArgs addrArgs)) "addrFrame"
  expectNand "nand-addr-tail" (runMod (tailMod "fetchNandWordAddr#" "word"
    [MVarArg baId, MLitArg (NumberLit "word" "6"), MVarArg voidGlobal]
    [b "ba" ["addr"] 1])) "addrFrame"
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "thaw-arity-1" (runMod (refMod "unsafeThawByteArray#" "unlifted"
    [MVarArg baId] baOnly)) "arity/state"
  expectLeft "thaw-bad-state" (runMod (tailMod "unsafeThawByteArray#" "unlifted"
    [MVarArg baId, MVarArg baId] baOnly)) "arity/state"
  expectLeft "thaw-wrong-reps" (runMod (refMod "unsafeThawByteArray#" "int"
    [MVarArg baId, MVarArg voidGlobal] baOnly)) "result reps"
  expectLeft "thaw-literal-carrier" (runMod (tailMod "unsafeThawByteArray#" "unlifted"
    [intL "1", MVarArg voidGlobal] baOnly)) "carrier must be a variable"
  expectLeft "nand-arity-3" (runMod (refMod "fetchNandIntArray#" "int"
    [MVarArg baId, MVarArg iId, MVarArg voidGlobal] stdArgs)) "arity/state"
  expectLeft "nand-bad-state" (runMod (refMod "fetchNandIntArray#" "int"
    [MVarArg baId, MVarArg iId, MVarArg vId, MVarArg iId] stdArgs)) "arity/state"
  expectLeft "nand-wrong-reps" (runMod (tailMod "fetchNandIntArray#" "word"
    nandArgs stdArgs)) "result reps"
  expectLeft "nand-literal-carrier" (runMod (refMod "fetchNandIntArray#" "int"
    [intL "1", MVarArg iId, MVarArg vId, MVarArg voidGlobal] stdArgs))
    "carrier must be a variable"
  expectLeft "nand-addr-arity-2" (runMod (refMod "fetchNandWordAddr#" "word"
    [MVarArg baId, MVarArg voidGlobal] addrArgs)) "arity/state"
  expectLeft "nand-addr-bad-state" (runMod (tailMod "fetchNandWordAddr#" "word"
    [MVarArg baId, MVarArg vId, MVarArg baId] addrArgs)) "arity/state"
  expectLeft "nand-addr-wrong-reps" (runMod (refMod "fetchNandWordAddr#" "int"
    nandAddrArgs addrArgs)) "result reps"
  expectLeft "nand-addr-literal-carrier" (runMod (tailMod "fetchNandWordAddr#" "word"
    [intL "1", MVarArg vId, MVarArg voidGlobal] addrArgs)) "carrier must be a variable"
  putStrLn "JvmProductionThaw51Check: ok"
