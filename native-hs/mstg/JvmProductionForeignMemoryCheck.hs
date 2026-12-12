-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the foreign-memory @MForeignStatic@ family
-- (slot foreignMemory, Goal 0037) through the public emitter only
-- ('lowerProductionArchive' on an entryless archive):
--
-- * Regression: exact pinned shapes such as @malloc (word64,
--   void#) -> addr@ and @__hsbase_MD5Update (addr, addr, int32,
--   void#) -> []@ were refused as unsupported foreign statics, so
--   the bootlib alloc\/copy\/Fingerprint bodies could not lower.
-- * Positive: each admitted label emits its synchronous RTS leg
--   (owner, method and descriptor present in the class bytes);
--   this includes @hs_free_stable_ptr@ via @StablePtrOps.free@.
-- * Negative: malformed state tokens, wrong signatures, wrong
--   safety (incl. the @hs_free_stable_ptr@ safe twin) and
--   non-function statics all refuse fail-closed with 'Left'.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionForeignMemoryCheck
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
unitName = "main"; moduleName = "ForeignMemoryCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, qId, nId, mId, sId, rwId :: MstgIdent
pId = loc "p" 0; qId = loc "q" 1; nId = loc "n" 2; mId = loc "m" 3
sId = loc "s" 4
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pB, qB, rwArg, pArg, qArg, nArg, mArg, sArg :: MstgArg
pB = MVarArg pId; qB = MVarArg qId; rwArg = MVarArg rwId
pArg = pB; qArg = qB; nArg = MVarArg nId; mArg = MVarArg mId; sArg = MVarArg sId
pBind, qBind :: MstgBinder
pBind = b "p" ["addr"] 0; qBind = b "q" ["addr"] 1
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
-- | Tail foreign call with a non-void result lane.
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps entry =
  baseMod (MOp op args (map MstgRep resReps) Nothing) (map MstgRep resReps) entry
-- | Void-result foreign call as a case scrutinee (pinned shape).
mkVoid :: MstgOp -> [MstgArg] -> [MstgBinder] -> MstgModule
mkVoid op args entry = baseMod body [MstgRep "int"] entry
  where
    scrut = MOp op args [] Nothing
    body = MCase scrut (b "ds" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt voidCon) [] (MLit (NumberLit "int" "41"))]
unsafe :: String -> Bool -> MstgOp
unsafe label isFun = fs "ccall" "unsafe" label isFun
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
main :: IO ()
main = do
  -- (+) regression/positive: one exact pinned shape per label.
  expectCall "malloc" (mkTail (unsafe "malloc" True) [nArg, rwArg] ["addr"]
      [b "n" ["word64"] 2]) "MallocOps" "malloc" "(J)Lghcjvm/rts/Addr;"
  expectCall "free" (mkVoid (unsafe "free" True) [pArg, rwArg] [pBind])
    "MallocOps" "free" "(Lghcjvm/rts/Addr;)V"
  expectCall "calloc" (mkTail (unsafe "calloc" True) [nArg, nArg, rwArg] ["addr"]
      [b "n" ["word64"] 2]) "MallocOps" "calloc" "(JJ)Lghcjvm/rts/Addr;"
  expectCall "realloc" (mkTail (unsafe "realloc" True) [pArg, nArg, rwArg] ["addr"]
      [pBind, b "n" ["word64"] 2]) "MallocOps" "realloc" "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"
  expectCall "freeHaskellFunctionPtr" (mkVoid (unsafe "freeHaskellFunctionPtr" True)
      [pArg, rwArg] [pBind]) "MallocOps" "freeHaskellFunPtr" "(Lghcjvm/rts/Addr;)V"
  expectCall "memcpy" (mkTail (unsafe "memcpy" True) [pArg, qArg, nArg, rwArg] ["addr"]
      [pBind, qBind, b "n" ["word64"] 2]) "MemMoveOps" "move"
      "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"
  expectCall "memmove" (mkTail (unsafe "memmove" True) [pArg, qArg, nArg, rwArg] ["addr"]
      [pBind, qBind, b "n" ["word64"] 2]) "MemMoveOps" "move"
      "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"
  expectCall "strlen" (mkTail (unsafe "strlen" True) [pArg, rwArg] ["int"] [pBind])
    "CStringOps" "strlen" "(Lghcjvm/rts/Addr;)J"
  expectCall "MD5Init" (mkVoid (unsafe "__hsbase_MD5Init" True) [pArg, rwArg] [pBind])
    "FingerprintMd5" "init" "(Lghcjvm/rts/Addr;)V"
  expectCall "MD5Update" (mkVoid (unsafe "__hsbase_MD5Update" True)
      [pArg, qArg, mArg, rwArg] [pBind, qBind, b "m" ["int32"] 3])
    "FingerprintMd5" "update" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;I)V"
  expectCall "MD5Final" (mkVoid (unsafe "__hsbase_MD5Final" True)
      [pArg, qArg, rwArg] [pBind, qBind])
    "FingerprintMd5" "finish" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)V"
  -- (+) a void formal state token takes the same void leg.
  expectCall "free-void-token" (mkVoid (unsafe "free" True) [pArg, sArg]
      [pBind, b "s" ["void"] 4]) "MallocOps" "free" "(Lghcjvm/rts/Addr;)V"
  -- (-) malformed state tokens refuse fail-closed.
  expectLeft "malloc-state-addr" (mkTail (unsafe "malloc" True) [nArg, pArg] ["addr"]
    [pBind, b "n" ["word64"] 2])
  expectLeft "free-state-addr" (mkVoid (unsafe "free" True) [pArg, pArg] [pBind])
  expectLeft "md5-missing-token" (mkVoid (unsafe "__hsbase_MD5Update" True)
    [pArg, qArg, mArg] [pBind, qBind, b "m" ["int32"] 3])
  -- (-) wrong signatures, safety and function flag refuse.
  expectLeft "malloc-wrong-result" (mkTail (unsafe "malloc" True) [nArg, rwArg] ["int"]
    [b "n" ["word64"] 2])
  expectLeft "strlen-wrong-result" (mkTail (unsafe "strlen" True) [pArg, rwArg] ["addr"]
    [pBind])
  expectLeft "calloc-arity" (mkTail (unsafe "calloc" True) [nArg, rwArg] ["addr"]
    [b "n" ["word64"] 2])
  expectLeft "memcpy-int32-length" (mkTail (unsafe "memcpy" True)
    [pArg, qArg, mArg, rwArg] ["addr"] [pBind, qBind, b "m" ["int32"] 3])
  expectLeft "safe-malloc" (mkTail (fs "ccall" "safe" "malloc" True) [nArg, rwArg]
    ["addr"] [b "n" ["word64"] 2])
  expectLeft "non-function-malloc" (mkTail (unsafe "malloc" False) [nArg, rwArg]
    ["addr"] [b "n" ["word64"] 2])
  -- (+) hs_free_stable_ptr: (addr, void#) -> [] via StablePtrOps.free.
  expectCall "hs_free_stable_ptr" (mkVoid (unsafe "hs_free_stable_ptr" True)
    [pArg, rwArg] [pBind]) "StablePtrOps" "free" "(Ljava/lang/Object;)V"
  -- (-) the safe hs_free_stable_ptr twin stays refused.
  expectLeft "hs-free-safe" (mkVoid (fs "ccall" "safe" "hs_free_stable_ptr" True)
    [pArg, rwArg] [pBind])
  putStrLn "JvmProductionForeignMemoryCheck: ok"
