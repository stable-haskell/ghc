-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for literal-tail and word-straight literal shapes
-- in 'JvmProductionLower' (slot litword, Goal 0037), through the
-- public emitter only: 'lowerProductionArchive' over one-bind
-- closures. No helper exports are used.
--
-- Evidence (pinned corpus @demo-bootlib\/docs@, probe22):
-- (R) six @literal shape@ failures -- @FloatBits@\/@DoubleBits@
-- literals in tail position (@$w$catan1@, @$w$catan2@,
-- @$llLift7@\/13) and a @StringLit@ case scrutinee
-- (@$fShowInteger3@); thirteen @word expression shape@ failures
-- -- FP-bit literals and tick\/let-wrapped word thunks behind
-- @LWExpr@ variables (@$wrationalToDouble@, @$w$sfromRat''@,
-- @$w$cmod@\/@$w$cdiv@, @integerTestBit#@ and kin).
-- (+) FP bits ride the word lane verbatim (binary32
-- zero-extended, binary64 signed through @signed64Fp@),
-- @NullAddrLit@ tails deliver @Addr.nullAddr@, single word-rep
-- rubbish tails deliver lane zero, and tick\/non-recursive-let
-- word thunks recompute through the straight lane.
-- (-) uppercase\/short FP spellings, FP bits on the reference
-- lane, null-addr on the word lane, label\/string literals with
-- no planned @$lit@ addr slot, non-word rubbish, and
-- case-bodied word thunks all fail closed.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLitwordCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"
modName = "LitwordCheck"

top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing

local :: String -> Int -> MstgIdent
local n ord = MstgIdent Nothing Nothing "v" n Nothing (Just (toInteger ord))

xId, yId, zId :: MstgIdent
xId = local "x" 0; yId = local "y" 0; zId = local "z" 0

binder :: MstgIdent -> String -> MstgBinder
binder i rep = MstgBinder i [MstgRep rep] Nothing

-- | One-bind entry closure: one unused int formal, declared result.
mkMod :: [String] -> MstgExpr -> MstgModule
mkMod resReps body = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind
      (MstgBinder (top "v" "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [binder xId "int"] body
        (Just (map MstgRep resReps)) Nothing)

run :: [String] -> MstgExpr -> Either String ProductionProgram
run resReps body = case lowerProductionArchive [mkMod resReps body] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)

bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))

has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False

isR, isL :: Either String ProductionProgram -> Bool
isR (Right _) = True; isR (Left _) = False
isL (Left _) = True; isL (Right _) = False

-- | Nullary word thunk bind with declared result reps.
wordThunk :: MstgIdent -> String -> MstgExpr -> MstgBind
wordThunk i rep body = MstgBind (binder i rep)
  (MClosure "reentrant" "dont-care" [] [] body (Just [MstgRep rep]) Nothing)

-- | Entry tail is the word-thunk variable (the @LWExpr@ lane).
viaThunk :: String -> MstgExpr -> MstgExpr
viaThunk rep body = MLetNoEscape False [wordThunk yId rep body] (MVar yId)

checks :: [(String, Bool)]
checks =
  [ -- (+) literal tails on the word lane, FP bits verbatim.
    ("+float-tail", isR (run ["float"] (MLit (FloatBits "3f800000"))))
  , ("+float-negzero-tail", isR (run ["float"] (MLit (FloatBits "80000000"))))
  , ("+double-tail", isR (run ["double"] (MLit (DoubleBits "3ff0000000000000"))))
  , ("+double-tail-bytes", has "\63\240"
      (run ["double"] (MLit (DoubleBits "3ff0000000000000"))))
  , ("+double-neg-tail", isR (run ["double"] (MLit (DoubleBits "bff0000000000000"))))
    -- (+) null-addr tail on the reference lane.
  , ("+nulladdr-tail", isR (run ["addr"] (MLit NullAddrLit)))
  , ("+nulladdr-tail-call", has "nullAddr" (run ["addr"] (MLit NullAddrLit)))
    -- (+) single word-rep rubbish tail: lane zero.
  , ("+rubbish-tail", isR (run ["int"] (MLit (RubbishLit [MstgRep "int"]))))
    -- (+) word-straight (@LWExpr@) FP literals behind var tails.
  , ("+word-floatlit", isR (run ["float"]
      (viaThunk "float" (MLit (FloatBits "40490fdb")))))
  , ("+word-doublelit", isR (run ["double"]
      (viaThunk "double" (MLit (DoubleBits "400921fb54442d18")))))
    -- (+) tick-wrapped and let-wrapped word thunks recompute.
  , ("+word-tick", isR (run ["float"]
      (viaThunk "float" (MTick "t" (MLit (FloatBits "3f800000"))))))
  , ("+word-let-chain", isR (run ["float"]
      (viaThunk "float" (MLetNoEscape False
        [wordThunk zId "float" (MLit (FloatBits "3f800000"))] (MVar zId)))))
    -- (-) FP spellings fail closed in tail position.
  , ("-float-uppercase-tail", isL (run ["float"] (MLit (FloatBits "3F800000"))))
  , ("-float-short-tail", isL (run ["float"] (MLit (FloatBits "3f80000"))))
  , ("-double-uppercase-tail", isL (run ["double"] (MLit (DoubleBits "3FF0000000000000"))))
  , ("-double-short-tail", isL (run ["double"] (MLit (DoubleBits "3ff000000000000"))))
    -- (-) FP bits never ride the reference lane; null-addr never word.
  , ("-floatbits-ref-tail", isL (run ["lifted"] (MLit (FloatBits "3f800000"))))
  , ("-nulladdr-word-tail", isL (run ["int"] (MLit NullAddrLit)))
    -- (-) no native address is constructed for label\/string tails.
  , ("-label-tail", isL (run ["addr"] (MLit (LabelLit "free" "function"))))
  , ("-bad-string-hex", isL (run ["addr"] (MLit (StringLit "0x"))))
  , ("+string-tail-slot", isR (run ["addr"] (MLit (StringLit "00"))))
    -- (-) rubbish outside the single word-rep row fails closed.
  , ("-rubbish-lifted-tail", isL (run ["int"] (MLit (RubbishLit [MstgRep "lifted"]))))
  , ("-rubbish-two-tail", isL (run ["int"] (MLit (RubbishLit (map MstgRep ["int", "int"])))))
    -- (-) word-straight refusals: bad FP spelling, string lit, case body.
  , ("-word-float-uppercase", isL (run ["float"]
      (viaThunk "float" (MLit (FloatBits "3F800000")))))
  , ("-word-stringlit", isL (run ["int"]
      (viaThunk "int" (MLit (StringLit "00")))))
  , ("-word-case-body", isL (run ["int"]
      (viaThunk "int" (MCase (MVar xId) (binder zId "int")
        (MPrimAlt (MstgRep "int"))
        [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))]))))
  ]

main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn "JvmProductionLitwordCheck: ok"
