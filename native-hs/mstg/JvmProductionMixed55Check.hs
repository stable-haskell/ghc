-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for mixed-carrier @memcpy@ (slot mixed55, Goal
-- 0037) through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: the pinned @Data.Array.IO@ rows @$whPutArray@
--   (@addr@ dst, @unlifted@ src) and @$whGetArray@ (@unlifted@
--   dst, @addr@ src) refused as unsupported foreign calls.
-- * Positive: mixed pairs emit the checked
--   @ByteArrayAddrCopyOps.toAddr@ \/ @fromAddr@ calls and return a
--   pointer to the destination (the @addr@ dst as-is; the
--   byte-array dst via @mutableByteArrayContents@), in tail and
--   multi-scrutinee positions; the @unlifted@\/@unlifted@ and
--   @addr@\/@addr@ pairs keep their existing lanes.
-- * Negative: wrong convention\/safety\/function flag, arity,
--   state token, result reps, wrong known lanes, and
--   non-variable operands refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionMixed55Check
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
unitName = "main"; moduleName = "Mixed55Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
pId, qId, baId, ba2Id, nId, fId :: MstgIdent
pId = loc "p" 0; qId = loc "q" 1; baId = loc "ba" 2; ba2Id = loc "ba2" 6
nId = loc "n" 3; fId = loc "f" 7
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pB, qB, baB, ba2B, nB, liftedB :: MstgBinder
pB = b "p" ["addr"] 0; qB = b "q" ["addr"] 1; baB = b "ba" ["unlifted"] 2
ba2B = b "ba2" ["unlifted"] 6; nB = b "n" ["word64"] 3
liftedB = b "p" ["lifted"] 0
pA, qA, baA, ba2A, nA, rwA :: MstgArg
pA = MVarArg pId; qA = MVarArg qId; baA = MVarArg baId; ba2A = MVarArg ba2Id
nA = MVarArg nId; rwA = MVarArg rwId
op :: MstgOp
op = MForeignStatic "ccall" "unsafe" "memcpy" True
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
mkTail :: [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail args res entry =
  mkMod (MOp op args (map MstgRep res) Nothing) res entry
mkRef :: [MstgArg] -> [MstgBinder] -> MstgModule
mkRef args entry = mkMod body ["addr"] entry
  where
    scrut = MOp op args [MstgRep "addr"] Nothing
    body = MCase scrut (b "ds" ["addr"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [MstgBinder fId [MstgRep "addr"] Nothing] (MVar fId)]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> Either String ProductionProgram -> [String] -> IO ()
expectCall label res needles = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no call among " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
toAddrDesc, fromAddrDesc, copyDesc, moveDesc, contentsDesc :: String
toAddrDesc = "(Ljava/lang/Object;JLjava/lang/Object;J)V"
fromAddrDesc = "(Ljava/lang/Object;Ljava/lang/Object;JJ)V"
copyDesc = "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V"
moveDesc = "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"
contentsDesc = "(Lghcjvm/rts/ByteArray;)Lghcjvm/rts/Addr;"
main :: IO ()
main = do
  -- (+) regression: $whPutArray shape (addr dst, unlifted src).
  expectCall "put-tail" (runMod (mkTail [pA, baA, nA, rwA] ["addr"] [pB, baB, nB]))
    ["ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr", toAddrDesc]
  expectCall "put-multi" (runMod (mkRef [pA, baA, nA, rwA] [pB, baB, nB]))
    ["ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr", toAddrDesc]
  -- (+) regression: $whGetArray shape (unlifted dst, addr src);
  -- the result is the destination contents pointer, not the carrier.
  expectCall "get-tail" (runMod (mkTail [baA, pA, nA, rwA] ["addr"] [baB, pB, nB]))
    [ "ghcjvm/rts/ByteArrayAddrCopyOps", "fromAddr", fromAddrDesc
    , "mutableByteArrayContents", contentsDesc ]
  expectCall "get-multi" (runMod (mkRef [baA, pA, nA, rwA] [baB, pB, nB]))
    [ "ghcjvm/rts/ByteArrayAddrCopyOps", "fromAddr", fromAddrDesc
    , "mutableByteArrayContents", contentsDesc ]
  -- (+) preserved pairs: byte-array pair and address pair.
  expectCall "ba-ba" (runMod (mkTail [baA, ba2A, nA, rwA] ["addr"] [baB, ba2B, nB]))
    [ "ghcjvm/rts/ByteArrayOps", "copy", copyDesc
    , "mutableByteArrayContents", contentsDesc ]
  expectCall "addr-addr" (runMod (mkTail [pA, qA, nA, rwA] ["addr"] [pB, qB, nB]))
    ["ghcjvm/rts/MemMoveOps", "move", moveDesc]
  -- (-) wrong spelling is outside the family.
  expectLeft "capi" (runMod (mkMod (MOp (MForeignStatic "capi" "unsafe" "memcpy" True)
    [pA, baA, nA, rwA] [MstgRep "addr"] Nothing) ["addr"] [pB, baB, nB])) "unsupported foreign"
  expectLeft "safe" (runMod (mkMod (MOp (MForeignStatic "ccall" "safe" "memcpy" True)
    [baA, pA, nA, rwA] [MstgRep "addr"] Nothing) ["addr"] [baB, pB, nB])) "unsupported foreign"
  expectLeft "nonfunction" (runMod (mkMod (MOp (MForeignStatic "ccall" "unsafe" "memcpy" False)
    [pA, baA, nA, rwA] [MstgRep "addr"] Nothing) ["addr"] [pB, baB, nB])) "primop in reference position"
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "arity-3" (runMod (mkTail [pA, baA, nA] ["addr"] [pB, baB, nB]))
    "arity/state"
  expectLeft "bad-state" (runMod (mkTail [baA, pA, nA, baA] ["addr"] [baB, pB, nB]))
    "arity/state"
  expectLeft "wrong-reps" (runMod (mkTail [pA, baA, nA, rwA] ["lifted"] [pB, baB, nB]))
    "result reps"
  expectLeft "wrong-reps-get" (runMod (mkTail [baA, pA, nA, rwA] ["word64"] [baB, pB, nB]))
    "result reps"
  expectLeft "lifted-dst" (runMod (mkTail [pA, baA, nA, rwA] ["addr"] [liftedB, baB, nB]))
    "want unlifted"
  expectLeft "addr-literal-operand"
    (runMod (mkTail [MLitArg (NumberLit "word64" "1"), baA, nA, rwA] ["addr"]
      [baB, nB])) "must be a variable"
  expectLeft "ba-literal-operand"
    (runMod (mkTail [baA, MLitArg (NumberLit "word64" "1"), nA, rwA] ["addr"]
      [baB, nB])) "must be a variable"
  putStrLn "JvmProductionMixed55Check: ok"
