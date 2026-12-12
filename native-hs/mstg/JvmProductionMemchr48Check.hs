-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the @ccall unsafe memchr@ family (slot memchr48,
-- Goal 0037) through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: the exact pinned bytestring\/binary shape
--   @(addr, int32, word64, void#) -> addr@ was refused as an
--   unsupported foreign static, so @Data.ByteString@\/Char8,
--   @Data.Binary.Get.$wconsumeUntilNul@ and friends could not lower.
-- * Positive: pointer-valued memchr with variable and literal needles.
-- * Negative: reject mismatched labels, results and operands.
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
unitName = "main"; moduleName = "Memchr48Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, cId, nId, sId, rwId :: MstgIdent
pId = loc "p" 0; cId = loc "c" 5; nId = loc "n" 2; sId = loc "s" 4
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, cArg, nArg, sArg, rwArg :: MstgArg
pArg = MVarArg pId; cArg = MVarArg cId; nArg = MVarArg nId
sArg = MVarArg sId; rwArg = MVarArg rwId
pBind :: MstgBinder
pBind = b "p" ["addr"] 0
stdBinds :: [MstgBinder]
stdBinds = [pBind, b "c" ["int32"] 5, b "n" ["word64"] 2]
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFun = MForeignStatic conv safety label isFun
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body (Just resReps) Nothing)
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps entry =
  baseMod (MOp op args (map MstgRep resReps) Nothing) (map MstgRep resReps) entry
unsafe :: String -> Bool -> MstgOp
unsafe label isFun = fs "ccall" "unsafe" label isFun
memchr :: String -> MstgOp
memchr label = unsafe label True
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> String -> IO ()
expectCall label moduled owner meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 ("ghcjvm/rts/" ++ owner) prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
expectMemchr :: String -> MstgModule -> IO ()
expectMemchr label moduled = do
  expectCall label moduled "Addr" "memchr" "(Lghcjvm/rts/Addr;JJ)Lghcjvm/rts/Addr;"

main :: IO ()
main = do
  -- (+) regression/positive: exact pinned shapes.
  expectMemchr "memchr-var" (mkTail (memchr "memchr")
    [pArg, cArg, nArg, rwArg] ["addr"] stdBinds)
  expectMemchr "memchr-lit0" (mkTail (memchr "memchr")
    [pArg, MLitArg (NumberLit "int32" "0"), nArg, rwArg] ["addr"]
    [pBind, b "n" ["word64"] 2])
  expectMemchr "memchr-lit10-void" (mkTail (memchr "memchr")
    [pArg, MLitArg (NumberLit "int32" "10"), nArg, sArg] ["addr"]
    [pBind, b "n" ["word64"] 2, b "s" ["void"] 4])
  expectLeft "c_memchr" (mkTail (memchr "c_memchr")
    [pArg, cArg, nArg, rwArg] ["addr"] stdBinds)
  expectLeft "hs_bytestring_memchr" (mkTail (memchr "hs_bytestring_memchr")
    [pArg, cArg, nArg, rwArg] ["addr"] stdBinds)
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "memchr-arity" (mkTail (memchr "memchr")
    [pArg, cArg, nArg] ["addr"] stdBinds)
  expectLeft "memchr-wrong-result" (mkTail (memchr "memchr")
    [pArg, cArg, nArg, rwArg] ["int"] stdBinds)
  expectLeft "memchr-empty-result" (mkTail (memchr "memchr")
    [pArg, cArg, nArg, rwArg] [] stdBinds)
  expectLeft "memchr-needle-addr" (mkTail (memchr "memchr")
    [pArg, pArg, nArg, rwArg] ["addr"] stdBinds)
  expectLeft "memchr-length-addr" (mkTail (memchr "memchr")
    [pArg, cArg, pArg, rwArg] ["addr"] stdBinds)
  expectLeft "memchr-base-word" (mkTail (memchr "memchr")
    [nArg, cArg, nArg, rwArg] ["addr"] stdBinds)
  expectLeft "memchr-state-addr" (mkTail (memchr "memchr")
    [pArg, cArg, nArg, pArg] ["addr"] stdBinds)
  -- (-) outside-family spellings stay refused.
  expectLeft "memchr-safe" (mkTail (fs "ccall" "safe" "memchr" True)
    [pArg, cArg, nArg, rwArg] ["addr"] stdBinds)
  expectLeft "memchr-capi" (mkTail (fs "capi" "unsafe" "memchr" True)
    [pArg, cArg, nArg, rwArg] ["addr"] stdBinds)
  expectLeft "memchr-nonfunction" (mkTail (unsafe "memchr" False)
    [pArg, cArg, nArg, rwArg] ["addr"] stdBinds)
  putStrLn "JvmProductionMemchr48Check: ok"
