-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for literal addresses in byte-transfer primops
-- (addrtransfer48, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @copyAddrToByteArray# nullAddr# dst 0 0@ in
--   @Data.Binary.Class.$fBinaryShortByteString3@ refused with
--   "byte-transfer primop copyAddrToByteArray# reference operand
--   must be a variable".
-- * Positive: a well-typed literal address in an @Addr#@ position
--   -- @nullAddr#@ via @Addr.nullAddr@, and a @StringLit@ payload
--   via its declared @$lit@ @addr@ slot -- emits the exact frozen
--   RTS copy call; variable addresses keep working.
-- * Negative: a numeric literal in an address position (no
--   generic object widening), a literal address in a ByteArray
--   position, a string payload with no planned slot, and rubbish
--   refuse fail-closed.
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
unitName = "main"; moduleName = "Addrtransfer48Check"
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
nullAddrL :: MstgArg
nullAddrL = MLitArg NullAddrLit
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
expectCall :: String -> [String] -> Either String ProductionProgram -> IO ()
expectCall label needles res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
addrArgs, baArgs :: [MstgBinder]
addrArgs = [b "src" ["addr"] 1, b "dst" ["addr"] 2, b "i" ["int"] 3]
baEntry :: [MstgBinder]
baEntry = [b "src" ["addr"] 1, b "ba" ["unlifted"] 1, b "i" ["int"] 3]
baArgs = [b "ba" ["unlifted"] 1, b "dst" ["addr"] 2, b "i" ["int"] 3]
fromAddrCall, toAddrCall, addrCopyCall, nullAddrCall :: [String]
fromAddrCall = ["ghcjvm/rts/ByteArrayAddrCopyOps", "fromAddr"
  , "(Ljava/lang/Object;Ljava/lang/Object;JJ)V"]
toAddrCall = ["ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr"
  , "(Ljava/lang/Object;JLjava/lang/Object;J)V"]
addrCopyCall = ["ghcjvm/rts/AddrCopyOps", "copy"
  , "(Ljava/lang/Object;Ljava/lang/Object;J)V"]
nullAddrCall = ["ghcjvm/rts/Addr", "nullAddr", "()Lghcjvm/rts/Addr;"]
main :: IO ()
main = do
  -- (R)+(+) regression shape: null-addr source, zero length.
  expectCall "fromAddr-null-src" (nullAddrCall ++ fromAddrCall)
    (runMod (seqMod "copyAddrToByteArray#"
      [nullAddrL, MVarArg baId, intL "0", intL "0", MVarArg voidGlobal] []
      baEntry))
  -- (+) variable source keeps working; literal in the other rows.
  expectCall "fromAddr-var-src" fromAddrCall
    (runMod (seqMod "copyAddrToByteArray#"
      [MVarArg srcId, MVarArg baId, intL "0", MVarArg iId, MVarArg voidGlobal] []
      baEntry))
  expectCall "addrCopy-null-src" (nullAddrCall ++ addrCopyCall)
    (runMod (seqMod "copyAddrToAddr#"
      [nullAddrL, MVarArg dstId, MVarArg iId, MVarArg voidGlobal] [] addrArgs))
  expectCall "toAddr-null-dst" (nullAddrCall ++ toAddrCall)
    (runMod (seqMod "copyByteArrayToAddr#"
      [MVarArg baId, intL "0", nullAddrL, MVarArg iId, MVarArg voidGlobal] []
      baArgs))
  -- (+) string literal address rides its declared $lit addr slot.
  expectCall "fromAddr-string-src"
    (fromAddrCall ++ ["ghcjvm/rts/Addr", "statics"])
    (runMod (seqMod "copyAddrToByteArray#"
      [MLitArg (StringLit "6869"), MVarArg baId, intL "0", intL "1"
      , MVarArg voidGlobal] [] baEntry))
  -- (-) no generic widening: numeric / rubbish in address positions.
  expectLeft "addr-num-src" (runMod (seqMod "copyAddrToAddr#"
    [intL "1", MVarArg dstId, MVarArg iId, MVarArg voidGlobal] [] addrArgs))
    "must be a variable"
  expectLeft "fromAddr-num-src" (runMod (seqMod "copyAddrToByteArray#"
    [intL "1", MVarArg baId, intL "0", intL "0", MVarArg voidGlobal] []
    baEntry)) "must be a variable"
  expectLeft "fromAddr-rubbish-src" (runMod (seqMod "copyAddrToByteArray#"
    [MLitArg (RubbishLit [MstgRep "addr"]), MVarArg baId, intL "0", intL "0"
    , MVarArg voidGlobal] [] baEntry)) "must be a variable"
  -- (-) literal addresses only in address positions.
  expectLeft "fromAddr-null-dst" (runMod (seqMod "copyAddrToByteArray#"
    [MVarArg srcId, nullAddrL, intL "0", intL "0", MVarArg voidGlobal] []
    baEntry)) "must be a variable"
  expectLeft "toAddr-string-src" (runMod (seqMod "copyMutableByteArrayToAddr#"
    [MLitArg (StringLit "6869"), intL "0", MVarArg dstId, intL "1"
    , MVarArg voidGlobal] [] baArgs)) "must be a variable"
  -- (-) string payload with no planned $lit addr slot.
  expectLeft "fromAddr-string-noslot" (runMod (seqMod "copyAddrToByteArray#"
    [MLitArg (StringLit "caps"), MVarArg baId, intL "0", intL "1"
    , MVarArg voidGlobal] [] baEntry)) "literal address"
  putStrLn "JvmProductionAddrtransfer48Check: ok"
