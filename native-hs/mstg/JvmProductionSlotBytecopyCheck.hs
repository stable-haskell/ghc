-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for bulk addr\\/byte-array copy primops as state-only
-- @MOp@ nodes (slot bytecopy, Goal 0037), through the public emitter
-- only ('lowerProductionArchive'):
--
-- * Regression: @copyAddrToAddrNonOverlapping#@, @copyAddrToAddr#@
--   (@Foreign.Marshal.Array@ \\/ @Utils@) and @copyAddrToByteArray#@
--   (@Show@, @Unicode.Bits@) refused as an unsupported multi primop
--   scrutinee (probe16).
-- * Positive: the six assigned rows emit their exact frozen RTS
--   call in the produced class bytes -- @AddrCopyOps.copy@ \\/
--   @copyNonOverlapping@, @ByteArrayAddrCopyOps.fromAddr@ \\/
--   @toAddr@ (both @Object@ rows, both toAddr spellings) and the
--   typed @ByteArrayOps.copy@ for
--   @copyMutableByteArrayNonOverlapping#@ -- over variable and
--   literal word operands, leaving the empty stack.
-- * Negative: wrong arity, a non-state-token state argument, wrong
--   physical result reps, a non-variable or word-lane reference
--   operand, a reference-lane length, and an out-of-family name
--   refuse fail-closed; @copyByteArray#@ \\/ @copyMutableByteArray#@
--   stay with 'lowerStateByteWrites' and are not claimed here.
--
-- Integration note: positives require the one-line hookup of
-- 'lowerByteTransfers' in 'statePrimop' in JvmProductionLower
-- (integrator-owned, with the strict result-rep check at the @MOp@
-- site for tail and multi scrutinees).
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSlotBytecopyCheck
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
unitName = "main"; moduleName = "SlotBytecopyCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidGlobal :: MstgIdent
voidGlobal = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
srcId, dstId, baId, iId :: MstgIdent
srcId = loc "src" 1; dstId = loc "dst" 2; baId = loc "ba" 1; iId = loc "i" 3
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
-- | @entry ... -> case prim ... of s2 -> 7@ (state-only sequencing).
seqMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
seqMod prim args reps entryArgs = mkMod body ["int"] entryArgs
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
    unit = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
    body = MCase scrut (b "s2" reps 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt unit) [] (MLit (NumberLit "int" "7"))]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> String -> String -> String -> Either String ProductionProgram -> IO ()
expectCall label owner meth desc res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 owner prog && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ " " ++ desc))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
addrArgs, baArgs :: [MstgBinder]
addrArgs = [b "src" ["addr"] 1, b "dst" ["addr"] 2, b "i" ["int"] 3]
baArgs = [b "ba" ["unlifted"] 1, b "i" ["int"] 3]
main :: IO ()
main = do
  -- (+) addr-to-addr: variable and literal lengths, both entries.
  let aaDesc = "(Ljava/lang/Object;Ljava/lang/Object;J)V"
  expectCall "copyAddrToAddr#-var" "ghcjvm/rts/AddrCopyOps" "copy" aaDesc
    (runMod (seqMod "copyAddrToAddr#"
      [MVarArg srcId, MVarArg dstId, MVarArg iId, MVarArg voidGlobal] [] addrArgs))
  expectCall "copyAddrToAddr#-lit" "ghcjvm/rts/AddrCopyOps" "copy" aaDesc
    (runMod (seqMod "copyAddrToAddr#"
      [MVarArg srcId, MVarArg dstId, intL "8", MVarArg voidGlobal] [] addrArgs))
  expectCall "copyNonOverlapping" "ghcjvm/rts/AddrCopyOps" "copyNonOverlapping" aaDesc
    (runMod (seqMod "copyAddrToAddrNonOverlapping#"
      [MVarArg srcId, MVarArg dstId, MVarArg iId, MVarArg voidGlobal] [] addrArgs))
  -- (+) ByteArrayAddrCopyOps rows: fromAddr and both toAddr spellings.
  expectCall "copyAddrToByteArray#" "ghcjvm/rts/ByteArrayAddrCopyOps" "fromAddr"
    "(Ljava/lang/Object;Ljava/lang/Object;JJ)V"
    (runMod (seqMod "copyAddrToByteArray#"
      [MVarArg srcId, MVarArg baId, intL "0", MVarArg iId, MVarArg voidGlobal] []
      [b "src" ["addr"] 1, b "ba" ["unlifted"] 1, b "i" ["int"] 3]))
  mapM_ (\p -> expectCall p "ghcjvm/rts/ByteArrayAddrCopyOps" "toAddr"
    "(Ljava/lang/Object;JLjava/lang/Object;J)V"
    (runMod (seqMod p
      [MVarArg baId, intL "0", MVarArg dstId, MVarArg iId, MVarArg voidGlobal] []
      [b "ba" ["unlifted"] 1, b "dst" ["addr"] 2, b "i" ["int"] 3])))
    ["copyByteArrayToAddr#", "copyMutableByteArrayToAddr#"]
  -- (+) typed ByteArrayOps.copy row (zero-length skip shape included).
  expectCall "copyMutableByteArrayNonOverlapping#" "ghcjvm/rts/ByteArrayOps" "copy"
    "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V"
    (runMod (seqMod "copyMutableByteArrayNonOverlapping#"
      [MVarArg baId, intL "0", MVarArg dstId, intL "0", intL "8", MVarArg voidGlobal] []
      [b "ba" ["unlifted"] 1, b "dst" ["unlifted"] 2]))
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "aa-arity-3" (runMod (seqMod "copyAddrToAddr#"
    [MVarArg srcId, MVarArg dstId, MVarArg iId] [] addrArgs)) "byte-transfer"
  expectLeft "aa-nonstate" (runMod (seqMod "copyAddrToAddr#"
    [MVarArg srcId, MVarArg dstId, MVarArg iId, MVarArg iId] [] addrArgs)) "arity/state"
  expectLeft "aa-result-reps" (runMod (seqMod "copyAddrToAddr#"
    [MVarArg srcId, MVarArg dstId, MVarArg iId, MVarArg voidGlobal] ["int"] addrArgs)) "result reps"
  expectLeft "aa-literal-src" (runMod (seqMod "copyAddrToAddr#"
    [intL "1", MVarArg dstId, MVarArg iId, MVarArg voidGlobal] [] addrArgs)) "must be a variable"
  expectLeft "aa-word-src" (runMod (seqMod "copyAddrToAddr#"
    [MVarArg srcId, MVarArg dstId, MVarArg iId, MVarArg voidGlobal] []
    [b "src" ["word"] 1, b "dst" ["addr"] 2, b "i" ["int"] 3])) "reference argument is a word"
  expectLeft "aa-ref-length" (runMod (seqMod "copyAddrToAddrNonOverlapping#"
    [MVarArg srcId, MVarArg dstId, MVarArg srcId, MVarArg voidGlobal] [] addrArgs)) "word argument is a reference"
  expectLeft "fromAddr-arity-4" (runMod (seqMod "copyAddrToByteArray#"
    [MVarArg srcId, MVarArg baId, intL "0", MVarArg voidGlobal] [] baArgs)) "byte-transfer"
  expectLeft "toAddr-nonstate" (runMod (seqMod "copyByteArrayToAddr#"
    [MVarArg baId, intL "0", MVarArg dstId, MVarArg iId, MVarArg iId] [] baArgs)) "arity/state"
  expectLeft "nonOverlap-arity-5" (runMod (seqMod "copyMutableByteArrayNonOverlapping#"
    [MVarArg baId, intL "0", MVarArg dstId, intL "0", MVarArg voidGlobal] [] baArgs)) "byte-transfer"
  expectLeft "outside-family" (runMod (seqMod "copyAddrToAddrX#"
    [MVarArg srcId, MVarArg dstId, MVarArg iId, MVarArg voidGlobal] [] addrArgs)) ""
  putStrLn "JvmProductionSlotBytecopyCheck: ok"
