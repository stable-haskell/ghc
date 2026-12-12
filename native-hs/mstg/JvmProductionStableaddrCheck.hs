-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for pinned Addr literals in Addr arithmetic
-- (slot stableaddr, Goal 0037), through the public emitter only
-- Null address literals have a stable carrier. Native data labels need a separate ABI.
--
-- Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionStableaddrCheck.hs (not run this wave).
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
unitName = "main"; moduleName = "StableaddrCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
aId, bId, iId :: MstgIdent
aId = loc "a" 1; bId = loc "b" 2; iId = loc "i" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
nullLit, rtsFlagsLit :: MstgArg
nullLit = MLitArg NullAddrLit
rtsFlagsLit = MLitArg (LabelLit "RtsFlags" "data")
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
    fId = loc "f" 3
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
  -- Regression (+): pinned literal operands of probe16.
  expectCall "eqAddr#" "int"
    ["ghcjvm/rts/Addr", "nullAddr", "()Lghcjvm/rts/Addr;", "eqCarrier"]
    [MVarArg aId, nullLit] addrArgs
  expectCall "eqAddr#" "int"
    ["ghcjvm/rts/Addr", "nullAddr", "eqCarrier"]
    [nullLit, MVarArg aId] addrArgs
  expectLeft "unresolved-label" (run "plusAddr#" "addr" [rtsFlagsLit, intL "392"] addrIntArgs) "must be a variable"
  -- Positive: typed Addr formals and null in the other rows.
  expectCall "eqAddr#" "int"
    ["ghcjvm/rts/Addr", "eqCarrier", "(Ljava/lang/Object;Ljava/lang/Object;)Z"]
    [MVarArg aId, MVarArg bId] addrArgs
  expectCall "neAddr#" "int"
    ["nullAddr", "eqCarrier"] [MVarArg aId, nullLit] addrArgs
  expectCall "plusAddr#" "addr"
    ["ghcjvm/rts/Addr", "plus", "(J)Lghcjvm/rts/Addr;"]
    [MVarArg aId, MVarArg iId] addrIntArgs
  -- Negative: numeric words and unpinned labels are never Addr.
  expectLeft "eq-int-literal" (run "eqAddr#" "int"
    [intL "0", MVarArg bId] addrArgs) "must be a variable"
  expectLeft "plus-other-label" (run "plusAddr#" "addr"
    [MLitArg (LabelLit "notRtsFlags" "data"), intL "8"] addrIntArgs)
    "must be a variable"
  expectLeft "plus-rtsflags-function" (run "plusAddr#" "addr"
    [MLitArg (LabelLit "RtsFlags" "function"), intL "8"] addrIntArgs)
    "must be a variable"
  expectLeft "plus-string-literal" (run "plusAddr#" "addr"
    [MLitArg (StringLit "x"), intL "8"] addrIntArgs) "must be a variable"
  expectLeft "minus-word-formal" (run "minusAddr#" "int"
    [MVarArg aId, MVarArg bId] [b "a" ["int"] 1, b "b" ["addr"] 2])
    "reference argument is a word"
  putStrLn "JvmProductionStableaddrCheck: ok"
