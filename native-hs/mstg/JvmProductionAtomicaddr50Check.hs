-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for atomic Addr primops (slot atomicaddr50,
-- Goal 0037) through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: the @GHC.Internal.PrimopWrappers@ atomic Addr rows
--   refused as unsupported primops (final47 BIND failures).
-- * Positive: each emits its exact RTS entry (owner, method,
--   descriptor): nine @Addr@ word atomics, static
--   @AddrPointerAtomicOps.casAddr@, @NarrowAddrCasOps.casWord*@.
-- * Negative: wrong arity, wrong physical result reps, a
--   non-token state argument, a literal or word-lane carrier, a
--   word-lane pointer operand, and unknown operations refuse.
--   NAND always uses a scheduler frame and never an eager loop.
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
unitName = "main"; moduleName = "Atomicaddr50Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
aId, bId, eId, uId, sId, vId :: MstgIdent
aId = loc "a" 10; bId = loc "b" 11; eId = loc "e" 12
uId = loc "u" 13; sId = loc "s" 14; vId = loc "v" 15
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry args -> case prim args of MkSolo# x -> body@.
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
addrArg, ptrArg, wordArg, stArg :: MstgBinder
addrArg = b "a" ["addr"] 10; ptrArg = b "b" ["addr"] 11
wordArg = b "e" ["word"] 12; stArg = b "s" ["void"] 14
xId :: MstgIdent
xId = loc "x" 4
resMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
resMod prim reps args entryArgs =
  mkMod prim reps args entryArgs (b "x" reps 4) (MVar xId) (case reps of { r : _ -> r; [] -> "void" })
writeMod :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
writeMod prim args entryArgs =
  mkMod prim [] args entryArgs (b "st" ["void"] 4) (MVar vId) "int"
wordEntry, ptrEntry :: [MstgBinder]
wordEntry = [addrArg, wordArg, b "u" ["word"] 13, stArg, b "v" ["int"] 15]
ptrEntry  = [addrArg, ptrArg, b "u" ["addr"] 13, stArg, b "v" ["int"] 15]
casArgs, rmwArgs, readArgs, writeArgs, casPtrArgs :: [MstgArg]
casArgs = [MVarArg aId, MVarArg eId, MVarArg uId, MVarArg sId]
rmwArgs = [MVarArg aId, MVarArg eId, MVarArg sId]
readArgs = [MVarArg aId, MVarArg sId]
writeArgs = [MVarArg aId, MVarArg eId, MVarArg sId]
casPtrArgs = [MVarArg aId, MVarArg bId, MVarArg uId, MVarArg sId]
main :: IO ()
main = do
  -- (+) regression/positive: every family row, exact descriptor.
  expectCall "atomicReadWordAddr#" (resMod "atomicReadWordAddr#" ["word"]
    readArgs wordEntry) ["ghcjvm/rts/Addr", "atomicReadWord", "()J"]
  expectCall "atomicWriteWordAddr#" (writeMod "atomicWriteWordAddr#"
    writeArgs wordEntry) ["ghcjvm/rts/Addr", "atomicWriteWord", "(J)V"]
  expectCall "atomicCasWordAddr#" (resMod "atomicCasWordAddr#" ["word"]
    casArgs wordEntry) ["ghcjvm/rts/Addr", "casWord", "(JJ)J"]
  mapM_ (\(prim, meth) -> expectCall prim (resMod prim ["word"]
      rmwArgs wordEntry) ["ghcjvm/rts/Addr", meth, "(J)J"])
    [ ("atomicExchangeWordAddr#", "exchangeWord")
    , ("fetchAddWordAddr#", "fetchAddWord")
    , ("fetchSubWordAddr#", "fetchSubWord")
    , ("fetchAndWordAddr#", "fetchAndWord")
    , ("fetchOrWordAddr#", "fetchOrWord")
    , ("fetchXorWordAddr#", "fetchXorWord") ]
  expectCall "atomicCasAddrAddr#" (resMod "atomicCasAddrAddr#" ["addr"]
    casPtrArgs ptrEntry)
    ["ghcjvm/rts/AddrPointerAtomicOps", "casAddr"
    , "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;"]
  mapM_ (\(prim, meth, rep) -> expectCall prim (resMod prim [rep]
      casArgs [addrArg, b "e" [rep] 12, b "u" [rep] 13, stArg
              , b "v" ["int"] 15])
      ["ghcjvm/rts/NarrowAddrCasOps", meth, "(Lghcjvm/rts/Addr;JJ)J"])
    [ ("atomicCasWord8Addr#", "casWord8", "word8")
    , ("atomicCasWord16Addr#", "casWord16", "word16")
    , ("atomicCasWord32Addr#", "casWord32", "word32")
    , ("atomicCasWord64Addr#", "casWord64", "word64") ]
  -- (-) malformed in-family shapes refuse with the family named.
  expectLeft "cas-arity-3" (runMod (resMod "atomicCasWordAddr#" ["word"]
    rmwArgs wordEntry)) "addr-atomic primop atomicCasWordAddr# arity"
  expectLeft "cas-result-reps" (runMod (resMod "atomicCasWordAddr#" ["int"]
    casArgs wordEntry)) "result reps"
  expectLeft "read-arity-1" (runMod (resMod "atomicReadWordAddr#" ["word"]
    [MVarArg aId] wordEntry)) "arity"
  expectLeft "state-not-token" (runMod (resMod "atomicReadWordAddr#" ["word"]
    [MVarArg aId, MVarArg eId] wordEntry)) "State# token"
  expectLeft "literal-carrier" (runMod (resMod "fetchAddWordAddr#" ["word"]
    [intL "0", MVarArg eId, MVarArg sId] wordEntry)) "carrier must be a variable"
  expectLeft "word-carrier" (runMod (resMod "atomicReadWordAddr#" ["word"]
    readArgs [b "a" ["word"] 10, wordArg, b "u" ["word"] 13, stArg
    , b "v" ["int"] 15])) "reference argument is a word"
  expectLeft "ptr-word-operand" (runMod (resMod "atomicCasAddrAddr#" ["addr"]
    [MVarArg aId, MVarArg eId, MVarArg uId, MVarArg sId]
    [addrArg, b "e" ["word"] 12, b "u" ["addr"] 13, stArg
    , b "v" ["int"] 15])) "reference argument is a word"
  expectLeft "write-result-reps" (runMod (resMod "atomicWriteWordAddr#"
    ["word"] writeArgs wordEntry)) "result reps"
  expectCall "fetchnand-resumes" (resMod "fetchNandWordAddr#"
    ["word"] rmwArgs wordEntry) ["ghcjvm/rts/NandResume", "addrFrame"]
  expectLeft "unknown-atomic-operation" (runMod (resMod "fetchNandByteAddr#"
    ["word"] rmwArgs wordEntry)) "unsupported primop fetchNandByteAddr#"
  putStrLn "JvmProductionAtomicaddr50Check: ok"
