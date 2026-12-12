-- SPDX-License-Identifier: Apache-2.0
-- | Store null pointer sentinels as used by unix process argv arrays.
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
unitName = "main"; moduleName = "Addr56Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing; unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit" Nothing Nothing
addrId, intId, valId, xId :: MstgIdent
addrId = loc "a" 0; intId = loc "i" 1; valId = loc "v" 2; xId = loc "x" 3
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg; rwA = v rwId
lit0, nullA, strA :: MstgArg
lit0 = MLitArg (NumberLit "int" "0")
nullA = MLitArg NullAddrLit
strA = MLitArg (StringLit "00")
addrB, intB, valB, xB :: MstgBinder
addrB = b "a" ["addr"] 0; intB = b "i" ["int"] 1
valB = b "v" ["addr"] 2; xB = b "x" ["int"] 3
mkMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod prim args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    altBs = [b "value" [r] ix | (ix, r) <- zip [10..] resReps]
    body = MCase scrut (b "ds" resReps 9)
      (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt voidCon) altBs (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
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
  -- (+) variable carriers keep their exact Addr legs.
  expectCall "read-var"
    (mkMod "readIntOffAddr#" [v addrId, lit0, rwA] ["int"] [addrB])
    ["ghcjvm/rts/Addr", "readInt64Off", "(J)J"]
  expectCall "write-int-var"
    (mkMod "writeIntOffAddr#" [v addrId, v intId, v xId, rwA] [] [addrB, intB, xB])
    ["ghcjvm/rts/Addr", "writeInt64Off", "(JJ)V"]
  -- (+) writeAddrOffAddr#: variable and nullAddr# stored addresses.
  expectCall "write-addr-var"
    (mkMod "writeAddrOffAddr#" [v addrId, v intId, v valId, rwA] [] [addrB, intB, valB])
    ["ghcjvm/rts/OffAddrPointerOps", "writeAddrOff",
     "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V"]
  expectCall "write-addr-null"
    (mkMod "writeAddrOffAddr#" [v addrId, v intId, nullA, rwA] [] [addrB, intB])
    ["writeAddrOff", "nullAddr"]
  expectLeft "write-number-carrier"
    (mkMod "writeIntOffAddr#" [lit0, lit0, v xId, rwA] [] [xB]) "carrier must be a variable"
  -- (-) writeAddrOffAddr#: null carrier, non-address values, wrong
  -- reps, and the byte-offset twin's unchanged variable-only lane.
  expectLeft "addr-null-carrier"
    (mkMod "writeAddrOffAddr#" [nullA, v intId, v valId, rwA] [] [intB, valB]) "operand must be a variable"
  expectLeft "addr-number-value"
    (mkMod "writeAddrOffAddr#" [v addrId, v intId, lit0, rwA] [] [addrB, intB]) "stored address must be a variable or nullAddr#"
  expectLeft "addr-string-value"
    (mkMod "writeAddrOffAddr#" [v addrId, v intId, strA, rwA] [] [addrB, intB]) "stored address must be a variable or nullAddr#"
  expectLeft "addr-reps"
    (mkMod "writeAddrOffAddr#" [v addrId, v intId, nullA, rwA] ["addr"] [addrB, intB])
    "result reps"
  expectLeft "addr-twin-null"
    (mkMod "writeWord8OffAddrAsAddr#" [v addrId, v intId, nullA, rwA] [] [addrB, intB])
    "operand must be a variable"
  putStrLn "JvmProductionAddr56Check: ok"
