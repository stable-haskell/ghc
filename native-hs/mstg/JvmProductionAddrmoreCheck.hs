-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for address-extra primops (slot addrmore, Goal
-- 0037) through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: @writeAddrOffAddr#@, @setAddrRange#@, @addr2Int#@,
--   @int2Addr#@ and the StablePtr memory cells refused as
--   unsupported primops.
-- * Positive: each emits its exact RTS entry (owner, method,
-- * Negative: arity, reps, literal\\/word carriers and bad state
--   tokens refuse fail-closed; non-memory StablePtr primops
--   (@makeStablePtr#@) stay outside the family.
--
-- Integration note: positives require the integrator-owned wiring
-- of 'lowerAddressExtra' at @MOp@ before @lowerAddrMath@ (tail and
-- multi). Not run this wave (source-only).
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
unitName = "main"; moduleName = "AddrmoreCheck"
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
aId, bId, iId, fId :: MstgIdent
aId = loc "a" 10; bId = loc "b" 11; iId = loc "i" 12; fId = loc "f" 13
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry args -> case prim args of MkSolo# altB -> body@.
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgBinder
      -> MstgExpr -> String -> MstgModule
mkMod prim resReps args entryArgs altB body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [altB] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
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
expectCall label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
stdArgs, arrArgs :: [MstgBinder]
stdArgs = [b "a" ["addr"] 10, b "b" ["addr"] 11, b "i" ["int"] 12]
arrArgs = [b "a" ["unlifted"] 10, b "i" ["int"] 12]
state2, pure2, store4, fill4 :: [MstgArg]
state2 = [MVarArg aId, MVarArg iId, MVarArg voidGlobal]
pure2 = [MVarArg aId, MVarArg iId]
store4 = [MVarArg aId, MVarArg iId, MVarArg bId, MVarArg voidGlobal]
fill4 = [MVarArg aId, MVarArg iId, MVarArg iId, MVarArg voidGlobal]
readMod :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
readMod prim args entryArgs =
  mkMod prim ["addr"] args entryArgs (b "f" ["addr"] 13) (MVar fId) "addr"
voidMod :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
voidMod prim args entryArgs =
  mkMod prim [] args entryArgs (b "st" ["void"] 13) (MVar bId) "addr"
main :: IO ()
main = do
  -- (+) pointer loads, stores and range fill.
  expectCall "readAddrOffAddr#" (readMod "readAddrOffAddr#" state2 stdArgs)
    ["ghcjvm/rts/Addr", "readAddrOff", "(J)Lghcjvm/rts/Addr;"]
  expectCall "indexAddrOffAddr#" (readMod "indexAddrOffAddr#" pure2 stdArgs)
    ["ghcjvm/rts/Addr", "readAddrOff", "(J)Lghcjvm/rts/Addr;"]
  expectCall "readWord8OffAddrAsAddr#" (readMod "readWord8OffAddrAsAddr#" state2 stdArgs)
    ["ghcjvm/rts/OffAddrPointerOps", "readAddrOffAt", "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"]
  expectCall "writeAddrOffAddr#" (voidMod "writeAddrOffAddr#" store4 stdArgs)
    ["ghcjvm/rts/OffAddrPointerOps", "writeAddrOff", "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V"]
  expectCall "writeWord8OffAddrAsAddr#" (voidMod "writeWord8OffAddrAsAddr#" store4 stdArgs)
    ["ghcjvm/rts/OffAddrPointerOps", "writeAddrOffAt", "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V"]
  expectCall "setAddrRange#" (voidMod "setAddrRange#" fill4 stdArgs)
    ["ghcjvm/rts/Addr", "setRange", "(JJ)V"]
  -- (+) Addr/Int coercions (Java bit-preserving token/pure entries).
  expectCall "addr2Int#"
    (mkMod "addr2Int#" ["int"] [MVarArg aId] stdArgs (b "f" ["int"] 13) (MVar fId) "int")
    ["ghcjvm/rts/Addr", "token"]
  expectCall "int2Addr#"
    (mkMod "int2Addr#" ["addr"] [MVarArg iId] stdArgs (b "f" ["addr"] 13) (MVar fId) "addr")
    ["ghcjvm/rts/Addr", "pure", "(J)Lghcjvm/rts/Addr;"]
  -- (+) StablePtr memory cells over Addr and byte-array carriers.
  expectCall "readStablePtrOffAddr#" (readMod "readStablePtrOffAddr#" state2 stdArgs)
    ["ghcjvm/rts/StablePtrCells", "readStablePtrOffAddr", "(Lghcjvm/rts/Addr;J)Ljava/lang/Object;"]
  expectCall "indexStablePtrOffAddr#" (readMod "indexStablePtrOffAddr#" pure2 stdArgs)
    ["ghcjvm/rts/StablePtrCells", "indexStablePtrOffAddr", "(Lghcjvm/rts/Addr;J)Ljava/lang/Object;"]
  expectCall "writeStablePtrOffAddr#" (voidMod "writeStablePtrOffAddr#" store4 stdArgs)
    ["ghcjvm/rts/StablePtrCells", "writeStablePtrOffAddr", "(Lghcjvm/rts/Addr;JLjava/lang/Object;)V"]
  expectCall "indexStablePtrArray#" (readMod "indexStablePtrArray#" pure2 arrArgs)
    ["ghcjvm/rts/StablePtrCells", "indexStablePtrArray", "(Ljava/lang/Object;J)Ljava/lang/Object;"]
  expectCall "writeWord8ArrayAsStablePtr#"
    (voidMod "writeWord8ArrayAsStablePtr#" store4
      [b "a" ["unlifted"] 10, b "b" ["addr"] 11, b "i" ["int"] 12])
    ["ghcjvm/rts/StablePtrCells", "writeWord8ArrayAsStablePtr", "(Ljava/lang/Object;JLjava/lang/Object;)V"]
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "read-arity-2" (runMod (readMod "readAddrOffAddr#" pure2 stdArgs))
    "addr load arity readAddrOffAddr#"
  expectLeft "write-result-reps" (runMod
    (mkMod "writeAddrOffAddr#" ["addr"] store4 stdArgs (b "f" ["addr"] 13) (MVar fId) "addr"))
    "address-extra primop writeAddrOffAddr# result reps"
  expectLeft "literal-carrier" (runMod (readMod "indexAddrOffAddr#" [intL "1", MVarArg iId] stdArgs))
    "must be a variable"
  expectLeft "bad-state-token" (runMod (voidMod "writeAddrOffAddr#"
    [MVarArg aId, MVarArg iId, MVarArg bId, MVarArg iId] stdArgs))
    "state argument is not the erased State# token"
  expectLeft "word-carrier" (runMod (voidMod "setAddrRange#" fill4
    [b "a" ["word"] 10, b "b" ["addr"] 11, b "i" ["int"] 12]))
    "reference argument is a word"
  expectLeft "addr2int-result-reps" (runMod
    (mkMod "addr2Int#" ["addr"] [MVarArg aId] stdArgs (b "f" ["addr"] 13) (MVar fId) "addr"))
    "address-extra primop addr2Int# result reps"
  -- (-) non-memory StablePtr primops stay outside the family.
  expectLeft "makeStablePtr-outside" (runMod (readMod "makeStablePtr#" [MVarArg bId] stdArgs)) ""
  putStrLn "JvmProductionAddrmoreCheck: ok"
