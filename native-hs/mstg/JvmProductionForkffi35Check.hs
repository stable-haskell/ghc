-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for foreign C @fork@ (slot forkffi35, Goal
-- 0037), through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: @GHC.Internal.System.Posix.Internals.c_fork@
--   (@ccall unsafe static fork [void#] -> int32@) was refused as
--   an unsupported foreign call (pinned probe28 FAIL 115).
-- * Positive: the exact shape emits a terminal transfer to
--   @PosixPidOps.fork()I@ (packaged @-1@ + host @ENOSYS@ in
--   @DeviceErrno@, never a real fork or fake pid) in multi and
--   tail positions; the Haskell thread primitive @fork#@
--   still emits @ForkOps.fork@ unchanged.
-- * Negative: wrong conv\/safety\/function\/reps\/arity\/state
--   shapes for label @fork@ refuse fail-closed; other labels
--   stay refused.
--
-- The helper is wired into @primTransfer@ by the integrator,
-- including the strict result check at the @MOp@ callsites;
-- this check exercises the integrated public path.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionForkffi35Check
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
unitName = "main"; moduleName = "Forkffi35Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon, soloTy :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
soloTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing
actId :: MstgIdent
actId = loc "act" 1
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
stFormals :: [MstgBinder]
stFormals = [b "s" ["void"] 5]
forkOp :: String -> String -> String -> Bool -> MstgOp
forkOp = MForeignStatic
i32Reps :: [MstgRep]
i32Reps = [MstgRep "int32"]
-- | Pinned multi-scrutinee shape of @c_fork@: the call folded
-- into a @MkSolo#@ case whose body answers a literal.
multiMod :: MstgOp -> [MstgArg] -> [MstgRep] -> [MstgBinder] -> MstgModule
multiMod op args resReps formals = mkModScr formals entryRes body
  where
    entryRes = ["int"]
    dsRep = if null resReps then ["void"] else map repSpelling resReps
    body = MCase (MOp op args resReps Nothing) (b "ds" dsRep 9)
      (MMultiAlt 1) [MstgAlt (MDataAlt soloCon) [b "rc" dsRep 10] (MLit (NumberLit "int" "41"))]
tailMod :: MstgOp -> [MstgArg] -> [MstgRep] -> [MstgBinder] -> [String] -> MstgModule
tailMod op args resReps formals entryRes =
  mkModScr formals entryRes (MOp op args resReps Nothing)
mkModScr :: [MstgBinder] -> [String] -> MstgExpr -> MstgModule
mkModScr formals entryRes body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon soloCon soloTy 1 1 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
          (MClosure "reentrant" "dont-care" [] formals body
            (Just (map MstgRep entryRes)) Nothing)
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
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectRefuse :: String -> MstgModule -> String -> IO ()
expectRefuse label m needle = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
good :: MstgModule
good = multiMod (forkOp "ccall" "unsafe" "fork" True) [rwA] i32Reps stFormals
main :: IO ()
main = do
  -- (+) regression/positive: pinned multi shape, tail shape,
  -- and the distinct fork# thread primitive unchanged.
  expectCall "fork-multi" good
    ["ghcjvm/rts/PosixPidOps", "fork", "()I"]
  expectCall "fork-tail"
    (tailMod (forkOp "ccall" "unsafe" "fork" True) [rwA] i32Reps
      stFormals ["int32"])
    ["ghcjvm/rts/PosixPidOps", "fork", "()I"]
  expectCall "fork#tail"
    (tailMod (MPrimOp "fork#") [v actId, rwA]
      [MstgRep "void", MstgRep "unlifted"]
      [b "act" ["lifted"] 1, b "s" ["void"] 5] ["unlifted"])
    ["ghcjvm/rts/ForkOps", "fork"]
  -- (-) unsupported FFI conventions and malformed shapes refuse.
  expectRefuse "safe"
    (multiMod (forkOp "ccall" "safe" "fork" True) [rwA] i32Reps stFormals)
    "foreign-fork"
  expectRefuse "capi"
    (multiMod (forkOp "capi" "unsafe" "fork" True) [rwA] i32Reps stFormals)
    "foreign-fork"
  expectRefuse "not-function"
    (multiMod (forkOp "ccall" "unsafe" "fork" False) [rwA] i32Reps stFormals)
    "foreign-fork"
  expectRefuse "result-int64"
    (multiMod (forkOp "ccall" "unsafe" "fork" True) [rwA]
      [MstgRep "int64"] stFormals)
    "foreign-fork"
  expectRefuse "result-empty"
    (multiMod (forkOp "ccall" "unsafe" "fork" True) [rwA] [] stFormals) ""
  expectRefuse "arity-0"
    (multiMod (forkOp "ccall" "unsafe" "fork" True) [] i32Reps stFormals)
    "foreign-fork"
  expectRefuse "arity-2"
    (multiMod (forkOp "ccall" "unsafe" "fork" True) [rwA, rwA]
      i32Reps stFormals)
    "foreign-fork"
  expectRefuse "nontoken-state"
    (multiMod (forkOp "ccall" "unsafe" "fork" True) [v actId]
      i32Reps [b "act" ["lifted"] 1])
    "foreign-fork"
  -- (-) outside the family stays refused, never the fork leg.
  expectRefuse "outside-label"
    (multiMod (forkOp "ccall" "unsafe" "vfork" True) [rwA] i32Reps stFormals)
    ""
  putStrLn "JvmProductionForkffi35Check: ok"
