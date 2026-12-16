-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for @ccall unsafe "putchar"@ (cgrun015, slot
-- char247), through the public emitter only
-- ('lowerProductionArchive', entryless), see Note [putchar via
-- LibcStdioOps]:
--
-- * Regression: @CChar -> IO CInt@ was refused as
--   @unsupported foreign call or signature
--   ("ccall","unsafe","putchar",[int32])@.
-- * Positive: @int8@ variable, and @int8@ literals including the
--   negative boundaries (-1, -128) and 127, emit
--   @ghcjvm/rts/LibcStdioOps.putchar (J)I@ (the preexisting RTS
--   leg, which returns the full C @int@ including EOF).
-- * Negative: CInt\/CUChar operand lanes, unrecorded variable,
--   wrong-width and out-of-range literals, safe\/capi twins,
--   non-function shape, wrong result reps, missing\/word state
--   token, and extra operands all refuse fail-closed.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionPutchar247Check.hs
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
unitName = "main"; moduleName = "Putchar247Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, cId :: MstgIdent
sId = loc "s" 3; cId = loc "c" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFn = MForeignStatic conv safety label isFn
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt soloCon) (map (\r -> b "x" [r] 4) resReps) (MVar (loc "x" 4))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep "int32"]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
stBind :: MstgBinder
stBind = b "s" ["void"] 3
cBind :: String -> MstgBinder
cBind rep = b "c" [rep] 1
-- Exact shape: operand, erased state token, [int32] result.
mod1 :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder]
     -> MstgModule
mod1 conv safety isFn args resReps binds =
  mkMod (fs conv safety "putchar" isFn) args resReps binds
varMod :: [MstgBinder] -> MstgModule
varMod binds = mod1 "ccall" "unsafe" True
  [MVarArg cId, MVarArg sId] ["int32"] binds
litMod :: String -> String -> MstgModule
litMod typ raw = mod1 "ccall" "unsafe" True
  [MLitArg (NumberLit typ raw), MVarArg sId] ["int32"] [stBind]
main :: IO ()
main = do
  -- (+) int8 variable (CChar formal) and int8 literals, incl. negative.
  expectCall "putchar-var-int8"
    (varMod [cBind "int8", stBind])
    ["ghcjvm/rts/LibcStdioOps", "putchar", "(J)I"]
  expectCall "putchar-lit-65" (litMod "int8" "65")
    ["ghcjvm/rts/LibcStdioOps", "putchar", "(J)I"]
  expectCall "putchar-lit-neg1" (litMod "int8" "-1")
    ["ghcjvm/rts/LibcStdioOps", "putchar", "(J)I"]
  expectCall "putchar-lit-neg128" (litMod "int8" "-128")
    ["ghcjvm/rts/LibcStdioOps", "putchar", "(J)I"]
  expectCall "putchar-lit-127" (litMod "int8" "127")
    ["ghcjvm/rts/LibcStdioOps", "putchar", "(J)I"]
  -- (-) wrong operand widths and unproven lane.
  expectLeft "putchar-var-int32" (varMod [cBind "int32", stBind])
  expectLeft "putchar-var-word8" (varMod [cBind "word8", stBind])
  expectLeft "putchar-var-unrecorded" (mod1 "ccall" "unsafe" True
    [MVarArg (loc "z" 42), MVarArg sId] ["int32"] [stBind])
  expectLeft "putchar-lit-int32" (litMod "int32" "65")
  expectLeft "putchar-lit-word8" (litMod "word8" "65")
  expectLeft "putchar-lit-128" (litMod "int8" "128")
  expectLeft "putchar-lit-neg129" (litMod "int8" "-129")
  expectLeft "putchar-lit-leading-zero" (litMod "int8" "065")
  -- (-) wrong convention/safety/function shape and result reps.
  expectLeft "putchar-safe" (mod1 "ccall" "safe" True
    [MVarArg cId, MVarArg sId] ["int32"] [cBind "int8", stBind])
  expectLeft "putchar-capi" (mod1 "capi" "unsafe" True
    [MVarArg cId, MVarArg sId] ["int32"] [cBind "int8", stBind])
  expectLeft "putchar-nonfunction" (mod1 "ccall" "unsafe" False
    [MVarArg cId, MVarArg sId] ["int32"] [cBind "int8", stBind])
  expectLeft "putchar-result-int64" (mod1 "ccall" "unsafe" True
    [MVarArg cId, MVarArg sId] ["int64"] [cBind "int8", stBind])
  expectLeft "putchar-result-word32" (mod1 "ccall" "unsafe" True
    [MVarArg cId, MVarArg sId] ["word32"] [cBind "int8", stBind])
  expectLeft "putchar-result-void" (mod1 "ccall" "unsafe" True
    [MVarArg cId, MVarArg sId] [] [cBind "int8", stBind])
  -- (-) token and arity discipline.
  expectLeft "putchar-missing-token" (mod1 "ccall" "unsafe" True
    [MVarArg cId] ["int32"] [cBind "int8", stBind])
  expectLeft "putchar-word-token" (mod1 "ccall" "unsafe" True
    [MVarArg cId, MLitArg (NumberLit "word64" "0")] ["int32"]
    [cBind "int8", stBind])
  expectLeft "putchar-extra-arg" (mod1 "ccall" "unsafe" True
    [MVarArg cId, MVarArg cId, MVarArg sId] ["int32"] [cBind "int8", stBind])
  putStrLn "JvmProductionPutchar247Check: ok"
