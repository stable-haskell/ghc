-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the fast decimal trial at the pinned
-- @GHC.Internal.Show@ @$w$cshowsPrec2@ worker (Note [Fast decimal
-- rendering at $w$cshowsPrec2] in 'JvmProductionLower'): the RTS
-- @BigNatOps.cshowsPrec2@ engine is dormant in production because
-- the worker's guest body runs the @Integer@\/@BigNat@ chains.
--
-- (R) regression: the exact pinned worker shape (identity
-- @ghc-internal:GHC.Internal.Show@v @$w$cshowsPrec2@, formals
-- @[int,lifted,lifted]@, lifted result, @IS@\/@IP@\/@IN@ body over
-- @$fShowInteger_integerToString'@, @:@\/@C#@ constructor rows)
-- emitted no @BigNatOps.cshowsPrec2@ call at all before the fix.
-- (+) positive: the pinned shape now emits the gate poll plus the
-- exact @(Fiber,J,Object,Object,Info,Info)Z@ call.
-- (-) negative: a wrong worker name, a wrong prec lane, a missing
-- @:@ constructor row, a wrong module, and a body without the
-- pinned fingerprint each decline the trial while the guest body
-- still lowers with no @BigNatOps@ reference.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionShow188Check.hs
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
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
ident :: String -> String -> String -> MstgIdent
ident u m n = MstgIdent (Just u) (Just m) "v" n Nothing Nothing
ctorId :: String -> String -> MstgIdent
ctorId m n = MstgIdent (Just "ghc-internal") (Just m) "d" n Nothing Nothing
tyId :: String -> String -> MstgIdent
tyId m n = MstgIdent (Just "ghc-internal") (Just m) "t" n Nothing Nothing
isC, ipC, inC, consC, charC :: MstgIdent
isC = ctorId "GHC.Internal.Bignum.Integer" "IS"
ipC = ctorId "GHC.Internal.Bignum.Integer" "IP"
inC = ctorId "GHC.Internal.Bignum.Integer" "IN"
consC = ctorId "GHC.Internal.Types" ":"
charC = ctorId "GHC.Internal.Types" "C#"
intTy :: MstgIdent
intTy = tyId "GHC.Internal.Bignum.Integer" "Integer"
itsName :: String
itsName = "$fShowInteger_integerToString'"
nId, rId, wildId, csId :: MstgIdent
nId = loc "ds" 1; rId = loc "r" 2
wildId = loc "wild" 3; csId = loc "cs" 11
dataCon :: MstgIdent -> MstgIdent -> Integer -> Integer -> [String] -> MstgDataCon
dataCon c t tag ar rs = MstgDataCon c t tag ar (FieldReps (map MstgRep rs))
intCons :: [MstgDataCon]
intCons =
  [ dataCon isC intTy 1 1 ["int"]
  , dataCon ipC intTy 2 1 ["unlifted"]
  , dataCon inC intTy 3 1 ["unlifted"] ]
consRow, charRow :: MstgDataCon
consRow = dataCon consC (tyId "GHC.Internal.Types" "[]") 2 2 ["lifted", "lifted"]
charRow = dataCon charC (tyId "GHC.Internal.Types" "Char") 1 1 ["word"]
-- | One worker module; the options flip exactly one gate clause.
mkMod :: String -> String -> String -> String -> Bool -> Bool -> MstgModule
mkMod unit modName workerName precRep withCons plainBody = MstgModule
  { mstgUnit = unit, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = intCons ++ [charRow] ++ [consRow | withCons]
  , mstgTyCons = [MstgTyCon intTy [(isC, 1), (ipC, 2), (inC, 3)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [workerBind, itsBind]] }
  where
    itsId = ident unit modName itsName
    itsBind = MstgBind (MstgBinder itsId [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        [b "m" ["lifted"] 10, b "cs" ["lifted"] 11] (MVar csId)
        (Just [MstgRep "lifted"]) Nothing)
    renderArg = if plainBody then MVar rId
                else MApp itsId [MVarArg wildId, MVarArg rId]
    body = MCase (MVar nId) (b "wild" ["lifted"] 3) (MAlgAlt intTy)
      [ MstgAlt (MDataAlt isC) [b "i" ["int"] 4] (MVar rId)
      , MstgAlt (MDataAlt ipC) [b "x" ["unlifted"] 5] renderArg
      , MstgAlt (MDataAlt inC) [b "y" ["unlifted"] 6] renderArg ]
    workerBind = MstgBind
      (MstgBinder (ident unit modName workerName) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        [b "ww" [precRep] 0, b "ds" ["lifted"] 1, b "r" ["lifted"] 2] body
        (Just [MstgRep "lifted"]) Nothing)
pinnedMod, plainMod, wordPrecMod, noConsMod, wrongNameMod, wrongModMod
  :: MstgModule
pinnedMod = mkMod "ghc-internal" "GHC.Internal.Show" "$w$cshowsPrec2"
  "int" True False
plainMod = mkMod "ghc-internal" "GHC.Internal.Show" "$w$cshowsPrec2"
  "int" True True
wordPrecMod = mkMod "ghc-internal" "GHC.Internal.Show" "$w$cshowsPrec2"
  "word" True False
noConsMod = mkMod "ghc-internal" "GHC.Internal.Show" "$w$cshowsPrec2"
  "int" False False
wrongNameMod = mkMod "ghc-internal" "GHC.Internal.Show" "$w$cshowsPrec9"
  "int" True False
wrongModMod = mkMod "ghc-internal" "Other.Show" "$w$cshowsPrec2"
  "int" True False
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram (mstgName m) classes)
hasUtf8 :: String -> ProductionProgram -> Bool
-- Match a full CONSTANT_Utf8 entry. The worker name contains the
-- helper name as a substring even when no helper was emitted.
hasUtf8 needle prog = any (isInfixOf entry . BS.unpack . snd) (prodClasses prog)
  where
    bytes = map (fromIntegral . ord :: Char -> Word8) needle
    entry = [1, fromIntegral (length bytes `div` 256), fromIntegral (length bytes `mod` 256)]
            ++ bytes

failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectFast :: String -> MstgModule -> IO ()
expectFast label m = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) fastNeedles)
    (failCheck (label ++ " emitted no cshowsPrec2 trial"))
expectGuest :: String -> MstgModule -> IO ()
expectGuest label m = case runMod m of
  Left why -> failCheck (label ++ " refused instead of guest fallback: " ++ why)
  Right prog -> unless (not (any (`hasUtf8` prog) fastNeedles))
    (failCheck (label ++ " unexpectedly emitted the cshowsPrec2 trial"))
fastNeedles :: [String]
fastNeedles =
  [ "ghcjvm/rts/BigNatOps", "cshowsPrec2"
  , "(Lghcjvm/rts/Fiber;JLjava/lang/Object;Ljava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;)Z"
  , "pureRecMustBail" ]
main :: IO ()
main = do
  -- (R)/(+): exact pinned worker emits the fast decimal trial.
  expectFast "cshowsPrec2-pinned" pinnedMod
  -- (-): each single-clause deviation declines to the guest body.
  expectGuest "cshowsPrec2-plain-body" plainMod
  expectGuest "cshowsPrec2-word-prec" wordPrecMod
  expectGuest "cshowsPrec2-missing-cons" noConsMod
  expectGuest "cshowsPrec2-wrong-name" wrongNameMod
  expectGuest "cshowsPrec2-wrong-module" wrongModMod
  putStrLn "JvmProductionShow188Check: ok"
