-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for array @memcpy@ over byte arrays (memcpy50,
-- Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @ccall unsafe "memcpy" dst src len void# -> [addr]@
--   in @Data.Array.Base.memcpy_freeze@ \\/ @memcpy_thaw@ (and the
--   inlined @freeze1@\\/@thaw2@\\/@unsafeReplace@\\/\\@unsafeAccum@
--   rows, 43 bindings in final47) refused with "unsupported
--   foreign call or signature (ccall, unsafe, memcpy, [addr])".
-- * Positive: byte-array pairs (both operands @unlifted@ carriers,
--   @word64@ length, erased state token) emit the production
--   @ByteArrayOps.copy@ entry at zero offsets and leave the
--   destination carrier for the @[addr]@ result.
-- * Negative: @addr@-lane pairs stay outside the family (the
--   ordinary address move, never the byte-array copy), and
--   wrong reps\\/arity\\/state\\/lane\\/literal operands refuse
--   fail-closed.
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
unitName = "main"; moduleName = "Memcpy50Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidGlobal, voidCon, unitTy :: MstgIdent
voidGlobal = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
voidCon = glob "ghc-internal" "GHC.Internal.Types" "d" "(##)"
unitTy = glob "ghc-internal" "GHC.Internal.Types" "t" "Unit#"
dstId, srcId, lenId, addrId :: MstgIdent
dstId = loc "dst" 1; srcId = loc "src" 2; lenId = loc "len" 3
addrId = loc "addr" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: MstgOp -> [MstgArg] -> [String] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps binderReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    altBs = [b "value" [rep] ix | (ix, rep) <- zip [10..] binderReps]
    body = MCase scrut (b "ds" binderReps 9)
      (MMultiAlt (fromIntegral (length binderReps)))
      [MstgAlt (MDataAlt voidCon) altBs (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
memcpyOp :: MstgOp
memcpyOp = MForeignStatic "ccall" "unsafe" "memcpy" True
baEntry, liftedSrcEntry :: [MstgBinder]
baEntry = [b "dst" ["unlifted"] 1, b "src" ["unlifted"] 2, b "len" ["word64"] 3]
liftedSrcEntry = [b "dst" ["unlifted"] 1, b "src" ["lifted"] 2, b "len" ["word64"] 3]
baArgs :: [MstgArg]
baArgs = [MVarArg dstId, MVarArg srcId, MVarArg lenId, MVarArg voidGlobal]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label moduled needles = case runMod moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label moduled needle = case runMod moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
copyCall :: [String]
copyCall = ["ghcjvm/rts/ByteArrayOps", "copy"
  , "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V"]
main :: IO ()
main = do
  -- (R)+(+) regression shape: memcpy_freeze (mutable dst, mutable
  -- src) and memcpy_thaw (mutable dst, frozen src) -- both operand
  -- pairs are @unlifted@ carriers; a word64 literal length rides
  -- the same lane as the variable form.
  expectCall "memcpy-freeze"
    (mkMod memcpyOp baArgs ["addr"] ["addr"] baEntry) copyCall
  expectCall "memcpy-thaw-litlen"
    (mkMod memcpyOp [MVarArg dstId, MVarArg srcId
      , MLitArg (NumberLit "word64" "5"), MVarArg voidGlobal]
      ["addr"] ["addr"] baEntry) copyCall
  -- The established address overload must still win.
  let addrPair = mkMod memcpyOp [MVarArg addrId, MVarArg srcId, MVarArg lenId
          , MVarArg voidGlobal] ["addr"] ["addr"]
          [b "addr" ["addr"] 4, b "src" ["addr"] 2, b "len" ["word64"] 3]
  expectCall "memcpy-addr-pair" addrPair ["ghcjvm/rts/MemMoveOps", "move"]
  case runMod addrPair of
    Right prog -> unless (not (hasUtf8 "ghcjvm/rts/ByteArrayOps" prog))
      (failCheck "address memcpy used a byte array")
    Left why -> failCheck why
  -- (-) non-@ccall unsafe@ spellings stay outside the family.
  expectLeft "memcpy-safe"
    (mkMod (MForeignStatic "ccall" "safe" "memcpy" True) baArgs
      ["addr"] ["addr"] baEntry) "unsupported foreign call"
  expectLeft "memcpy-notfn"
    (mkMod (MForeignStatic "ccall" "unsafe" "memcpy" False) baArgs
      ["addr"] ["addr"] baEntry) "unsupported multi scrutinee"
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "memcpy-reps"
    (mkMod memcpyOp baArgs [] [] baEntry) "result reps"
  expectLeft "memcpy-arity"
    (mkMod memcpyOp [MVarArg dstId, MVarArg srcId] ["addr"] ["addr"] baEntry)
    "arity/state"
  expectLeft "memcpy-state"
    (mkMod memcpyOp [MVarArg dstId, MVarArg srcId, MVarArg lenId
      , MVarArg dstId] ["addr"] ["addr"] baEntry) "arity/state"
  expectLeft "memcpy-litdst"
    (mkMod memcpyOp [MLitArg (NumberLit "word64" "1"), MVarArg srcId
      , MVarArg lenId, MVarArg voidGlobal] ["addr"] ["addr"] baEntry)
    "must be a variable"
  expectLeft "memcpy-liftedsrc"
    (mkMod memcpyOp baArgs ["addr"] ["addr"] liftedSrcEntry) "want unlifted"
  putStrLn "JvmProductionMemcpy50Check: ok"
