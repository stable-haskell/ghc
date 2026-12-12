-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the event-manager control-fd setters (slot
-- eventfd, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'): @setIOManagerControlFd@,
-- @setIOManagerWakeupFd@ and @setTimerManagerControlFd@ against the
-- hosted RTS @EventManagerStore@ record-only cells.
--
-- * Regression: @setIOManagerControlFd@ in
--   @GHC.Internal.Event.Thread.$wstartIOManagerThread@ refused as an
--   unsupported foreign call (probe28 FAILs 11\/70: real shape is
--   @[word32 cap, int32 fd, State#] -> []@, not the old 2-arg shape).
-- * Positive: @setIOManagerControlFd@ emits the per-capability
--   @EventManagerStore.setIOManagerControlFd(Fiber,int,int)@ leg for a
--   variable cap, a literal cap and the @-1@ reset fd; the other two
--   setters keep their @[int32, State#] -> []@ legs.
-- * Negative: wrong conv\/safety\/function-flag, non-empty result
--   reps, wrong arity (incl. the old 2-arg io shape), wrong cap lane,
--   wrong fd lane, a non-token state argument, a reference-lane
--   operand, and out-of-family spellings refuse fail-closed.
--
-- Integration note: positives need the integrator hookup of
-- 'lowerManagerControl' at the @MOp@ callsites (not run this wave).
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
unitName = "main"; moduleName = "ManagerControlEventfdCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
fdId, capId :: MstgIdent
fdId = loc "fd" 0
capId = loc "cap" 5
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
rwArg, fdArg, capArg :: MstgArg
rwArg = MVarArg rwId; fdArg = MVarArg fdId; capArg = MVarArg capId
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    altBs = [b "value" [rep] ix | (ix, rep) <- zip [10..] resReps]
    body = MCase scrut (b "ds" resReps 9)
      (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt voidCon) altBs (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
fdEntry, capFdEntry :: [MstgBinder]
fdEntry = [b "fd" ["int32"] 0]
capFdEntry = [b "cap" ["word32"] 5, b "fd" ["int32"] 0]
ctlOp :: String -> String -> String -> Bool -> MstgOp
ctlOp conv safety label isFn = MForeignStatic conv safety label isFn
unsafeStatic :: String -> MstgOp
unsafeStatic label = ctlOp "ccall" "unsafe" label True
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd)
    (prodClasses prog)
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
storeLeg :: String -> [String]
storeLeg label = ["ghcjvm/rts/EventManagerStore", label, "(I)V"]
ioCapLeg :: [String]
ioCapLeg = ["ghcjvm/rts/EventManagerStore", "setIOManagerControlFd"
  , "(Lghcjvm/rts/Fiber;II)V"]
main :: IO ()
main = do
  -- (+) regression/positive: per-capability io leg + the two plain legs.
  expectCall "io-control" (mkMod (unsafeStatic "setIOManagerControlFd")
      [capArg, fdArg, rwArg] [] capFdEntry) ioCapLeg
  expectCall "io-cap-lit" (mkMod (unsafeStatic "setIOManagerControlFd")
      [MLitArg (NumberLit "word32" "0"), fdArg, rwArg] [] capFdEntry) ioCapLeg
  expectCall "minus-one-reset" (mkMod (unsafeStatic "setIOManagerControlFd")
      [capArg, MLitArg (NumberLit "int32" "-1"), rwArg] [] capFdEntry) ioCapLeg
  expectCall "io-wakeup" (mkMod (unsafeStatic "setIOManagerWakeupFd")
      [fdArg, rwArg] [] fdEntry) (storeLeg "setIOManagerWakeupFd")
  expectCall "timer-control" (mkMod (unsafeStatic "setTimerManagerControlFd")
      [fdArg, rwArg] [] fdEntry) (storeLeg "setTimerManagerControlFd")
  -- (-) wrong safety, convention, and function flag.
  expectLeft "io-safe" (mkMod (ctlOp "ccall" "safe" "setIOManagerControlFd" True)
      [capArg, fdArg, rwArg] [] capFdEntry) "ccall unsafe static"
  expectLeft "wakeup-capi" (mkMod (ctlOp "capi" "unsafe" "setIOManagerWakeupFd" True)
      [fdArg, rwArg] [] fdEntry) "ccall unsafe static"
  expectLeft "timer-notfn" (mkMod (ctlOp "ccall" "unsafe" "setTimerManagerControlFd" False) [fdArg, rwArg] [] fdEntry) "ccall unsafe static"
  -- (-) wrong result reps, arity, and state argument.
  expectLeft "io-reps" (mkMod (unsafeStatic "setIOManagerControlFd")
      [capArg, fdArg, rwArg] ["int32"] capFdEntry) "result reps"
  expectLeft "io-arity2-legacy" (mkMod (unsafeStatic "setIOManagerControlFd")
      [fdArg, rwArg] [] capFdEntry) "arity"
  expectLeft "io-arity1" (mkMod (unsafeStatic "setIOManagerControlFd")
      [capArg] [] capFdEntry) "arity"
  expectLeft "io-arity4" (mkMod (unsafeStatic "setIOManagerControlFd")
      [capArg, fdArg, rwArg, rwArg] [] capFdEntry) "arity"
  expectLeft "wakeup-arity3" (mkMod (unsafeStatic "setIOManagerWakeupFd")
      [fdArg, rwArg, rwArg] [] fdEntry) "arity"
  expectLeft "timer-state" (mkMod (unsafeStatic "setTimerManagerControlFd")
      [fdArg, fdArg] [] fdEntry) "State#"
  expectLeft "io-state" (mkMod (unsafeStatic "setIOManagerControlFd")
      [capArg, fdArg, fdArg] [] capFdEntry) "State#"
  -- (-) wrong cap lane: int32 fd binder, swapped operands, ref, lit.
  expectLeft "io-cap-int32" (mkMod (unsafeStatic "setIOManagerControlFd")
      [fdArg, fdArg, rwArg] [] capFdEntry) "cap lane"
  expectLeft "io-swapped" (mkMod (unsafeStatic "setIOManagerControlFd")
      [fdArg, capArg, rwArg] [] capFdEntry) "cap lane"
  expectLeft "io-cap-lit" (mkMod (unsafeStatic "setIOManagerControlFd") [MLitArg (NumberLit "int32" "0"), fdArg, rwArg] [] capFdEntry) "cap literal lane"
  -- (-) wrong fd lane: word32 cap binder and word32 literal.
  expectLeft "io-fd-word32" (mkMod (unsafeStatic "setIOManagerControlFd")
      [capArg, capArg, rwArg] [] capFdEntry) "fd lane"
  expectLeft "io-fd-lit" (mkMod (unsafeStatic "setIOManagerControlFd") [capArg, MLitArg (NumberLit "word32" "3"), rwArg] [] capFdEntry) "fd literal lane"
  expectLeft "io-ref-cap" (mkMod (unsafeStatic "setIOManagerControlFd") [rwArg, fdArg, rwArg] [] capFdEntry) ""
  expectLeft "io-ref-fd" (mkMod (unsafeStatic "setIOManagerControlFd") [capArg, rwArg, rwArg] [] capFdEntry) ""
  -- (-) out-of-family label and primop spelling stay refused.
  expectLeft "other-label" (mkMod (unsafeStatic "setSocketControlFd")
      [fdArg, rwArg] [] fdEntry) ""
  expectLeft "io-primop" (mkMod (MPrimOp "setIOManagerControlFd")
      [fdArg, rwArg] [] fdEntry) ""
  putStrLn "JvmProductionManagerControlEventfdCheck: ok"
