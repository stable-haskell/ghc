-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for production word-literal bit patterns (slot
-- heaplit). Oracle: @Admission.decimalLiteral@ bounds + canonical
-- spelling, @Codegen.literal@ signed @parseLong@ and unsigned
-- @parseUnsignedLong@ (see Note [Word Literal Bit Patterns (heaplit)]).
-- (R) out-of-range/non-canonical spellings previously wrapped or
-- masked into a wrong pattern and were emitted; (+) in-range signed,
-- unsigned and narrow extremes emit the exact @long@ constant bits;
-- (-) out-of-range, negative-unsigned, non-canonical and unknown-type
-- spellings fail closed. Public APIs only. Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionWordlitHeaplitCheck.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionModule, lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "main"; moduleName = "WordlitHeaplitCheck"
topEntry :: String
topEntry = "entry"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just moduleName) "v" name Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)

xId :: MstgIdent
xId = loc "x" 1

argB :: String -> [String] -> Integer -> MstgBinder
argB name reps ord = MstgBinder (loc name ord) (map MstgRep reps) Nothing

fun :: [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun args res body = MstgBind (MstgBinder (top topEntry) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)

mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }

closure :: MstgExpr -> [MstgBinder] -> [String] -> Either String ProductionProgram
closure body args res = do
  (classes, _) <- lowerProductionArchive [mkMod [fun args res body]]
  pure (ProductionProgram moduleName classes)

kernel :: MstgLit -> Either String ProductionProgram
kernel lit = lowerProductionModule
  (mkMod [MstgBind (MstgBinder (top topEntry) [MstgRep "lifted"] (Just False)) (MThunk (MLit lit))])
  topEntry

num :: String -> String -> MstgLit
num = NumberLit

lit0, lit1 :: MstgExpr
lit0 = MLit (num "int" "0"); lit1 = MLit (num "int" "1")

wc :: MstgExpr -> [MstgAlt] -> MstgExpr
wc scrut alts = MCase scrut (argB "s" ["word"] 7) (MPrimAlt (MstgRep "word")) alts

varCase :: MstgLit -> MstgExpr
varCase lit = wc (MVar xId) [MstgAlt (MLitAlt lit) [] lit1, MstgAlt MDefaultAlt [] lit0]

primScrut :: MstgLit -> MstgExpr
primScrut lit = wc (MOp (MPrimOp "plusWord#") [MLitArg lit, MVarArg xId] [MstgRep "word"] Nothing)
  [MstgAlt (MLitAlt (num "word" "1")) [] lit1, MstgAlt MDefaultAlt [] lit0]

xWord :: [MstgBinder]
xWord = [argB "x" ["word"] 1]

allBytes :: Either String ProductionProgram -> Either String BS.ByteString
allBytes outcome = fmap (BS.concat . map snd . prodClasses) outcome

hasLongBytes :: [Word8] -> Either String ProductionProgram -> Bool
hasLongBytes needle outcome = case allBytes outcome of
  Right bytes -> needle `isInfixOf` BS.unpack bytes
  Left _ -> False

isRight :: Either String a -> Bool
isRight (Right _) = True; isRight (Left _) = False

bad :: String -> Either String a -> Bool
bad needle (Left why) = needle `isInfixOf` why
bad _ (Right _) = False

wMaxBits, sMinBits :: [Word8]
wMaxBits = replicate 8 255
sMinBits = 128 : replicate 7 0

checks :: [(String, Bool)]
checks =
  [ -- (R) kernel longLit wrapped out-of-range magnitudes to a pattern.
    ("R-kernel-word64-over", bad "non-integer literal" (kernel (num "word64" "18446744073709551616")))
  , ("R-kernel-word-neg", bad "non-integer literal" (kernel (num "word" "-1")))
    -- (R) case arms masked/sign-extended narrow out-of-range values.
  , ("R-arm-word8-256", bad "bad case literal" (closure (varCase (num "word8" "256")) xWord ["int"]))
  , ("R-arm-int8-128", bad "bad case literal" (closure (varCase (num "int8" "128")) xWord ["int"]))
    -- (R) word primop arguments pushed any readable integer, typed or not.
  , ("R-arg-word64-over", bad "bad numeric literal" (closure (primScrut (num "word64" "18446744073709551616")) xWord ["int"]))
  , ("R-arg-double", bad "bad numeric literal" (closure (primScrut (num "double" "1")) xWord ["int"]))
    -- (R) tail-position word literal took the same unchecked parse.
  , ("R-tail-word64-over", bad "bad numeric literal" (closure (MLit (num "word64" "18446744073709551616")) xWord ["word64"]))
    -- (+) exact 64-bit patterns in emitted constants.
  , ("+kernel-word64-max", hasLongBytes wMaxBits (kernel (num "word64" "18446744073709551615")))
  , ("+kernel-int64-min", hasLongBytes sMinBits (kernel (num "int64" "-9223372036854775808")))
  , ("+tail-word-max", hasLongBytes wMaxBits (closure (MLit (num "word" "18446744073709551615")) xWord ["word"]))
  , ("+arg-word64-max", isRight (closure (primScrut (num "word64" "18446744073709551615")) xWord ["int"]))
    -- (+) narrow extremes are already canonical signed/unsigned values.
  , ("+arm-int8-min", isRight (closure (varCase (num "int8" "-128")) xWord ["int"]))
  , ("+arm-int8-max", isRight (closure (varCase (num "int8" "127")) xWord ["int"]))
  , ("+arm-word8-max", isRight (closure (varCase (num "word8" "255")) xWord ["int"]))
  , ("+arm-int32-min", isRight (closure (varCase (num "int32" "-2147483648")) xWord ["int"]))
  , ("+arm-word32-max", isRight (closure (varCase (num "word32" "4294967295")) xWord ["int"]))
  , ("+arm-int64-max", isRight (closure (varCase (num "int64" "9223372036854775807")) xWord ["int"]))
    -- (-) signed/unsigned range refusals per exact type width.
  , ("-arm-int16-under", bad "bad case literal" (closure (varCase (num "int16" "-32769")) xWord ["int"]))
  , ("-arm-word32-over", bad "bad case literal" (closure (varCase (num "word32" "4294967296")) xWord ["int"]))
  , ("-arm-int8-200", bad "bad case literal" (closure (varCase (num "int8" "200")) xWord ["int"]))
  , ("-kernel-int-over", bad "non-integer literal" (kernel (num "int" "9223372036854775808")))
    -- (-) non-canonical spellings Java refuses (reads accepted them).
  , ("-arm-leading-zero", bad "bad case literal" (closure (varCase (num "int" "007")) xWord ["int"]))
  , ("-arm-plus", bad "bad case literal" (closure (varCase (num "int" "+5")) xWord ["int"]))
  , ("-arm-hex", bad "bad case literal" (closure (varCase (num "int" "0x10")) xWord ["int"]))
  , ("-kernel-hash", bad "non-integer literal" (kernel (num "int" "5#")))
  , ("-kernel-empty", bad "non-integer literal" (kernel (num "word" "")))
  , ("-arm-neg-zero", bad "bad case literal" (closure (varCase (num "int" "-0")) xWord ["int"]))
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn "JvmProductionWordlitHeaplitCheck: ok"
