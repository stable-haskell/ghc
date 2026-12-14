-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for Addr arithmetic/comparison primops (slot
-- addrmath, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @plusAddr#@ (442 pinned-corpus occurrences) and kin
--   refused as unsupported primops, since the word-lane closure
--   path cannot load an address operand.
-- * Positive: all nine primops emit their exact production
--   @ghcjvm.rts.Addr@ entry (owner, method and descriptor) in the
--   produced class bytes: @plus@, @minusCarrier@, @rem@, @eqCarrier@ for
--   eq\/ne, and the unsigned @lt@\/@le@\/@gt@\/@ge@ order row.
-- * Conversions @int2Addr#@ \/ @addr2Int#@ (via @lowerAddressExtra@:
--   @Addr.pure@ \/ the @token@ field) emit their exact entries.
-- * Negative: wrong arity, wrong physical result reps, a literal
--   address operand, a word-lane address operand and a
--   reference-lane modulus refuse fail-closed.
--
-- Integration note: positives require the integrator's @MOp@
-- wiring of 'lowerAddrMath' (tail, multi and single-word) in
-- JvmProductionLower. Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionAddrmathCheck.hs (not run this wave).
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
unitName = "main"; moduleName = "AddrmathCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
aId, bId, iId, fId :: MstgIdent
aId = loc "a" 1; bId = loc "b" 2; iId = loc "i" 4; fId = loc "f" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry args -> case prim args of MkSolo# f -> f@, at result rep @rep@.
mkMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim rep args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 3] (MVar fId)]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep rep]) Nothing)
addrArgs, addrIntArgs :: [MstgBinder]
addrArgs = [b "a" ["addr"] 1, b "b" ["addr"] 2]
addrIntArgs = [b "a" ["addr"] 1, b "i" ["int"] 4]
run :: String -> String -> [MstgArg] -> [MstgBinder]
    -> Either String ProductionProgram
run prim rep args entryArgs = case
    lowerProductionArchive [mkMod prim rep args entryArgs] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> String -> [String] -> [MstgArg] -> [MstgBinder] -> IO ()
expectCall prim rep needles args entryArgs =
  case run prim rep args entryArgs of
    Left why -> failCheck (prim ++ " refused: " ++ why)
    Right prog -> unless (all (`hasUtf8` prog) needles)
      (failCheck (prim ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: every family member, exact descriptors.
  expectCall "plusAddr#" "addr"
    ["ghcjvm/rts/Addr", "plus", "(J)Lghcjvm/rts/Addr;"]
    [MVarArg aId, MVarArg iId] addrIntArgs
  expectCall "plusAddr#" "addr"
    ["ghcjvm/rts/Addr", "plus", "(J)Lghcjvm/rts/Addr;"]
    [MVarArg aId, intL "8"] addrArgs
  expectCall "minusAddr#" "int"
    ["ghcjvm/rts/Addr", "minusCarrier",
     "(Ljava/lang/Object;Ljava/lang/Object;)J"]
    [MVarArg aId, MVarArg bId] addrArgs
  expectCall "remAddr#" "int"
    ["ghcjvm/rts/Addr", "rem", "(J)J"]
    [MVarArg aId, MVarArg iId] addrIntArgs
  expectCall "eqAddr#" "int"
    ["ghcjvm/rts/Addr", "eqCarrier", "(Ljava/lang/Object;Ljava/lang/Object;)Z"]
    [MVarArg aId, MVarArg bId] addrArgs
  expectCall "neAddr#" "int"
    ["ghcjvm/rts/Addr", "eqCarrier", "(Ljava/lang/Object;Ljava/lang/Object;)Z"]
    [MVarArg aId, MVarArg bId] addrArgs
  mapM_ (\(prim, meth) -> expectCall prim "int"
    ["ghcjvm/rts/Addr", meth, "(Lghcjvm/rts/Addr;)Z"]
    [MVarArg aId, MVarArg bId] addrArgs)
    [("ltAddr#", "lt"), ("leAddr#", "le"), ("gtAddr#", "gt"), ("geAddr#", "ge")]
  -- (-) malformed in-family shapes refuse before any Addr call.
  expectLeft "plus-arity-1" (run "plusAddr#" "addr" [MVarArg aId] addrArgs)
    "addr-math primop plusAddr# arity"
  expectLeft "plus-result-reps" (run "plusAddr#" "int"
    [MVarArg aId, MVarArg iId] addrIntArgs) "result reps"
  expectLeft "eq-literal-operand" (run "eqAddr#" "int"
    [intL "1", MVarArg bId] addrArgs) "must be a variable"
  expectLeft "minus-word-operand" (run "minusAddr#" "int"
    [MVarArg aId, MVarArg bId] [b "a" ["int"] 1, b "b" ["addr"] 2])
    "reference argument is a word"
  expectLeft "rem-ref-modulus" (run "remAddr#" "int"
    [MVarArg aId, MVarArg bId] addrArgs) "word argument is a reference"
  -- (+) conversions via lowerAddressExtra: pure(J)Addr / token field J.
  expectCall "int2Addr#" "addr"
    ["ghcjvm/rts/Addr", "pure", "(J)Lghcjvm/rts/Addr;"]
    [MVarArg iId] addrIntArgs
  expectCall "addr2Int#" "int"
    ["ghcjvm/rts/Addr", "token", "J"] [MVarArg aId] addrArgs
  -- (-) malformed twins for the same two conversions refuse.
  expectLeft "int2addr-reps" (run "int2Addr#" "int" [MVarArg iId] addrIntArgs)
    "result reps"
  expectLeft "addr2int-arity" (run "addr2Int#" "int"
    [MVarArg aId, MVarArg bId] addrArgs) "arity"
  expectLeft "addr2int-literal" (run "addr2Int#" "int" [intL "1"] addrArgs)
    "must be a variable"
  putStrLn "JvmProductionAddrmathCheck: ok"
