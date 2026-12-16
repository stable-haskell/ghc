-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the @plusAddr#@ byte-access fusion through the
-- public emitter only ('lowerProductionArchive'), pinned to the
-- actual addr-scan-copy MSTG shapes:
--
-- * Regression: @case plusAddr# a i of p -> case readWord8OffAddr# p 0
--   void# of [word8] binder (multi 1) MkSolo# [w]@ and the write twin
--   @writeWord8OffAddr# p 0 v void# of [] binder (multi 0) (##) []@
--   materialised one ephemeral @Addr.plus@ plus a continuation
--   return per byte. Before the fix the fused cases emit
--   @plus@\/(J)Addr; and no @readInt8OffPlus@\/@writeInt8OffPlus@.
--   The state token is the actual @void#@ variable; neither shape
--   carries a physical state lane or binder.
-- * Positive: both exact real shapes fuse onto the checked entries
--   @Addr.readInt8OffPlus(JJ)B@ \/ @Addr.writeInt8OffPlus(JJB)V@,
--   plus the same-signed @Int8@ twins. The unfused @plus@ and access
--   descriptors are absent.
-- * Negative: escaping\/shadowed\/wrong-rep binders, a wrong arm
--   constructor, wrong case-binder or declaration reps, the wider
--   invented @[word8, void]@\/@[void]@ binder shapes, an annotated
--   primop, an intervening tick, and a non-8-bit consumer decline to
--   the exact unfused emission; malformed plus reps, state tokens,
--   arities and a reference-lane delta refuse with the unfused
--   diagnostics.
--
-- Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionAddrFuseCheck.hs (not run this wave).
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
unitName = "main"; moduleName = "AddrFuseCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
scalarCon :: String -> MstgIdent
scalarCon n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" n Nothing Nothing
soloCon, unitCon :: MstgIdent
soloCon = scalarCon "MkSolo#"; unitCon = scalarCon "(##)"
voidTok :: MstgIdent
voidTok = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
aId, iId, vId, pId, wId :: MstgIdent
aId = loc "a" 1; iId = loc "i" 2; vId = loc "v" 3
pId = loc "p" 20; wId = loc "w" 22
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
lit0 :: MstgArg
lit0 = MLitArg (NumberLit "int" "0")
voidArg :: MstgArg
voidArg = v voidTok
stdArgs :: [MstgBinder]
stdArgs = [b "a" ["addr"] 1, b "i" ["int"] 2, b "v" ["int"] 3, b "s" ["void"] 4]
pBinder :: MstgBinder
pBinder = b "p" ["addr"] 20
plusDesc :: String
plusDesc = "(J)Lghcjvm/rts/Addr;"
mkMod :: MstgExpr -> [String] -> MstgModule
mkMod body res = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] stdArgs body
        (Just (map MstgRep res)) Nothing)
-- | Inner multi case with independently spelled decl reps, case-binder
-- reps, constructor and annotation, so negatives vary one facet at a time.
innerCase :: String -> [MstgArg] -> [String] -> [String] -> MstgBinder
          -> Integer -> MstgIdent -> [MstgBinder] -> MstgExpr
          -> Maybe MstgIdent -> MstgExpr
innerCase prim args reps _caseReps caseBinder arity con binders body annot =
  MCase (MOp (MPrimOp prim) args (map MstgRep reps) annot)
        caseBinder (MMultiAlt arity)
        [MstgAlt (MDataAlt con) binders body]
outerCase :: [String] -> MstgArg -> MstgBinder -> MstgExpr -> MstgExpr
outerCase plusReps delta outerBinder body =
  MCase (MOp (MPrimOp "plusAddr#") [v aId, delta] (map MstgRep plusReps) Nothing)
        outerBinder (MPrimAlt (MstgRep "addr"))
        [MstgAlt MDefaultAlt [] body]
readArgs, writeArgs :: MstgArg -> [MstgArg]
readArgs tok = [v pId, lit0, tok]
writeArgs tok = [v pId, lit0, v vId, tok]
lit7 :: MstgExpr
lit7 = MLit (NumberLit "int" "7")
-- | The exact pinned read shape (multi 1, MkSolo#, one binder).
readReal :: String -> MstgArg -> MstgModule
readReal prim tok = mkMod
  (outerCase ["addr"] (v iId) pBinder
    (innerCase prim (readArgs tok) [repOf prim] [repOf prim]
      (b "ds8" [repOf prim] 21) 1 soloCon [b "w" [repOf prim] 22]
      (MVar wId) Nothing))
  [repOf prim]
  where repOf n | "Int8" `isInfixOf` n = "int8"
                | otherwise = "word8"
-- | The exact pinned write shape (multi 0, (##), no binders).
writeReal :: String -> MstgArg -> MstgModule
writeReal prim tok = mkMod
  (outerCase ["addr"] (v iId) pBinder
    (innerCase prim (writeArgs tok) [] [] (b "s2" [] 21) 0 unitCon []
      lit7 Nothing))
  ["int"]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (\c -> fromIntegral (ord c) :: Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectFused :: String -> MstgModule -> String -> String -> String -> IO ()
expectFused label moduled meth desc absentDesc = case runMod moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog)
      ["ghcjvm/rts/Addr", meth, desc]
      && not (hasUtf8 absentDesc prog)
      && not (hasUtf8 plusDesc prog))
    (failCheck (label ++ " did not fuse onto Addr." ++ meth ++ " " ++ desc))
expectUnfused :: String -> MstgModule -> String -> IO ()
expectUnfused label moduled fusedMeth = case runMod moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 plusDesc prog
      && not (hasUtf8 fusedMeth prog))
    (failCheck (label ++ " neither fell back nor stayed unfused"))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label moduled needle = case runMod moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: both exact real shapes fuse, twins too.
  expectFused "readWord8-real" (readReal "readWord8OffAddr#" voidArg)
    "readInt8OffPlus" "(JJ)B" "(J)B"
  expectFused "readInt8-real" (readReal "readInt8OffAddr#" voidArg)
    "readInt8OffPlus" "(JJ)B" "(J)B"
  expectFused "writeWord8-real" (writeReal "writeWord8OffAddr#" voidArg)
    "writeInt8OffPlus" "(JJB)V" "(JB)V"
  expectFused "writeInt8-real" (writeReal "writeInt8OffAddr#" voidArg)
    "writeInt8OffPlus" "(JJB)V" "(JB)V"
  -- (-) escaping use of the plus binder: exact unfused fallback.
  expectUnfused "escaping-binder" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar pId) Nothing))
    ["addr"]) "readInt8OffPlus"
  -- (-) shadowed binder (inner binder reuses the plus binder identity).
  expectUnfused "shadowed-binder" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 soloCon [b "p" ["word8"] 20]
        (MVar pId) Nothing))
    ["word8"]) "readInt8OffPlus"
  -- (-) case binder collides with the arm binder.
  expectUnfused "case-binder-collision" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "w" ["word8"] 22) 1 soloCon [b "w" ["word8"] 22]
        lit7 Nothing))
    ["int"]) "readInt8OffPlus"
  -- (-) wrong outer binder reps.
  expectUnfused "binder-reps" (mkMod
    (outerCase ["addr"] (v iId) (b "p" ["int"] 20)
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar wId) Nothing))
    ["word8"]) "readInt8OffPlus"
  -- (-) wrong arm constructor for the read shape.
  expectUnfused "wrong-con" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 unitCon [b "w" ["word8"] 22]
        (MVar wId) Nothing))
    ["word8"]) "readInt8OffPlus"
  -- (-) wrong case-binder reps (decl and arm binders exact).
  expectUnfused "case-binder-reps" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] []
        (b "ds8" [] 21) 1 soloCon [b "w" ["word8"] 22] (MVar wId) Nothing))
    ["word8"]) "readInt8OffPlus"
  -- (-) void-carrying declaration reps are not the exact real shape.
  expectUnfused "decl-void-reps" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8", "void"]
        ["word8"] (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar wId) Nothing))
    ["word8"]) "readInt8OffPlus"
  -- (-) the wider invented binder shapes decline (tightened admission).
  expectUnfused "wide-read-binders" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 2 soloCon
        [b "w" ["word8"] 22, b "s2" ["void"] 23] (MVar wId) Nothing))
    ["word8"]) "readInt8OffPlus"
  expectUnfused "void-write-binder" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "writeWord8OffAddr#" (writeArgs voidArg) [] []
        (b "s2" [] 21) 1 soloCon [b "s3" ["void"] 23] lit7 Nothing))
    ["int"]) "writeInt8OffPlus"
  -- (-) annotated inner primop.
  expectUnfused "annotated-primop" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar wId) (Just soloCon)))
    ["word8"]) "readInt8OffPlus"
  -- (-) intervening annotation: no fusion across a tick.
  expectUnfused "tick-between" (mkMod
    (outerCase ["addr"] (v iId) pBinder (MTick "fuse"
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar wId) Nothing)))
    ["word8"]) "readInt8OffPlus"
  -- (-) non-8-bit consumer is not fusible here.
  expectUnfused "other-consumer" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readInt32OffAddr#" (readArgs voidArg) ["int32"] ["int32"]
        (b "ds8" ["int32"] 21) 1 soloCon [b "w" ["int32"] 22]
        (MVar wId) Nothing))
    ["int32"]) "readInt8OffPlus"
  -- (-) malformed shapes refuse with the unfused diagnostics.
  expectLeft "plus-reps" (mkMod
    (outerCase ["int"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar wId) Nothing))
    ["word8"]) "result reps"
  expectLeft "read-bad-token" (readReal "readWord8OffAddr#" (v iId))
    "addr load state token"
  expectLeft "read-arity" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" [v pId, lit0] ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar wId) Nothing))
    ["word8"]) "addr load arity"
  expectLeft "write-bad-token" (writeReal "writeWord8OffAddr#" (v iId))
    "state argument is not the erased State# token"
  expectLeft "delta-ref" (mkMod
    (outerCase ["addr"] (v aId) pBinder
      (innerCase "readWord8OffAddr#" (readArgs voidArg) ["word8"] ["word8"]
        (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar wId) Nothing))
    ["word8"]) "word argument is a reference"
  expectLeft "idx-ref" (mkMod
    (outerCase ["addr"] (v iId) pBinder
      (innerCase "readWord8OffAddr#" [v pId, v aId, voidArg] ["word8"]
        ["word8"] (b "ds8" ["word8"] 21) 1 soloCon [b "w" ["word8"] 22]
        (MVar wId) Nothing))
    ["word8"]) "word argument is a reference"
  putStrLn "JvmProductionAddrFuseCheck: ok"
