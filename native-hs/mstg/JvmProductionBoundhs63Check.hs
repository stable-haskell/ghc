-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned bound-thread calls (slot
-- boundhs63, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'): @forkOS_createThread@ over the real
-- RTS entry @ThreadOps.forkOSCreateThread(Fiber,Object)int@, and
-- @forkOS_entry@ as a terminal transfer into
-- @BoundEntryOps.enter(Fiber,Object)int@ (never the
-- @(ForkOsThread)Fiber@ bracket entry). The
-- @rtsSupportsBoundThreads@ answer is untouched.
--
-- * Regression: the exact pinned @GHC.Internal.Conc.Bound@ shapes
--   (@[addr,void#] -> [int32]@ and @[addr,void#] -> []@, ff48\/
--   final61 unsupported-foreign failures on @forkOS_entry@).
-- * Positive: @forkOS_createThread@ emits the real RTS call;
--   @forkOS_entry@ emits the real @BoundEntryOps.enter@ call.
-- * Negative: wrong convention\/safety\/function flag, wrong reps,
--   arity, state token, literal or wrong-lane carrier, and
--   out-of-family spellings all refuse.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionBoundhs63Check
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
unitName = "main"; moduleName = "Boundhs63Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
ptrId, sId :: MstgIdent
ptrId = loc "entryPtr" 0; sId = loc "s" 3
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
rwArg, sArg, ptrArg :: MstgArg
rwArg = MVarArg rwId; sArg = MVarArg sId; ptrArg = MVarArg ptrId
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
createOp, entryOp :: MstgOp
createOp = MForeignStatic "ccall" "safe" "forkOS_createThread" True
entryOp = MForeignStatic "ccall" "safe" "forkOS_entry" True
goodArgs :: [MstgArg]
goodArgs = [ptrArg, rwArg]
ptrEntry :: [MstgBinder]
ptrEntry = [b "entryPtr" ["addr"] 0]
liftedEntry :: [MstgBinder]
liftedEntry = [b "entryPtr" ["lifted"] 0]
createMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
createMod op args res entry = mkMod op args res ["int32"] entry
entryMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
entryMod op args res entry = mkMod op args res [] entry
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label moduled needles = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no expected RTS call"))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label moduled needle = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: pinned forkOS_createThread shape.
  expectCall "create" (createMod createOp goodArgs ["int32"] ptrEntry)
    [ "ghcjvm/rts/ThreadOps", "forkOSCreateThread"
    , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" ]
  -- (+) regression: pinned forkOS_entry shape emits the real
  -- terminal transfer into BoundEntryOps.enter (no result bank).
  expectCall "entry" (entryMod entryOp goodArgs [] ptrEntry)
    [ "ghcjvm/rts/BoundEntryOps", "enter"
    , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" ]
  -- (-) forkOS_createThread malformed shapes refuse.
  expectLeft "create-unsafe" (createMod
      (MForeignStatic "ccall" "unsafe" "forkOS_createThread" True)
      goodArgs ["int32"] ptrEntry) ""
  expectLeft "create-capi" (createMod
      (MForeignStatic "capi" "safe" "forkOS_createThread" True)
      goodArgs ["int32"] ptrEntry) ""
  expectLeft "create-nonfunction" (createMod
      (MForeignStatic "ccall" "safe" "forkOS_createThread" False)
      goodArgs ["int32"] ptrEntry) ""
  expectLeft "create-reps" (createMod createOp goodArgs [] ptrEntry) ""
  expectLeft "create-arity" (createMod createOp [ptrArg] ["int32"] ptrEntry) ""
  expectLeft "create-state" (createMod createOp [ptrArg, sArg]
      ["int32"] ptrEntry) ""
  expectLeft "create-swapped" (createMod createOp
      [rwArg, ptrArg] ["int32"] ptrEntry) ""
  expectLeft "create-lane" (createMod createOp goodArgs ["int32"] liftedEntry) ""
  -- (-) forkOS_entry malformed shapes refuse with their own reason.
  expectLeft "entry-unsafe" (entryMod
      (MForeignStatic "ccall" "unsafe" "forkOS_entry" True)
      goodArgs [] ptrEntry) "shape"
  expectLeft "entry-capi" (entryMod
      (MForeignStatic "capi" "safe" "forkOS_entry" True)
      goodArgs [] ptrEntry) "shape"
  expectLeft "entry-nonfunction" (entryMod
      (MForeignStatic "ccall" "safe" "forkOS_entry" False)
      goodArgs [] ptrEntry) "shape"
  expectLeft "entry-swapped" (entryMod entryOp
      [rwArg, ptrArg] [] ptrEntry) "state argument is not the erased"
  expectLeft "entry-reps" (entryMod entryOp goodArgs ["int32"] ptrEntry) "result reps"
  expectLeft "entry-arity" (entryMod entryOp [ptrArg] [] ptrEntry) "arity"
  expectLeft "entry-state" (entryMod entryOp [ptrArg, sArg] [] ptrEntry)
    "state argument is not the erased"
  expectLeft "entry-literal" (entryMod entryOp
      [MLitArg NullAddrLit, rwArg] [] ptrEntry) "must be a variable"
  expectLeft "entry-lane" (entryMod entryOp goodArgs [] liftedEntry) "carrier lane"
  -- (-) Out-of-family spellings refuse, emitting nothing.
  expectLeft "create-bogus" (createMod
      (MForeignStatic "ccall" "safe" "forkOS_createThreadBogus" True)
      goodArgs ["int32"] ptrEntry) ""
  expectLeft "entry-bogus" (entryMod
      (MForeignStatic "ccall" "safe" "forkOS_entryBogus" True)
      goodArgs [] ptrEntry) ""
  putStrLn "JvmProductionBoundhs63Check: ok"
