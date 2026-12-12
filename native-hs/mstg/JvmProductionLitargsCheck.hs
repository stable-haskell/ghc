-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for word\/reference lane literal arguments in
-- 'JvmProductionLower' (slot litargs, Goal 0037), through the
-- public emitter only: 'lowerProductionArchive' over a one-bind
-- closure whose body is one constructor application. No helper
-- exports are used.
--
-- Evidence (pinned corpus @demo-bootlib\/docs@, probe16):
-- (R) eight @non-numeric word argument@ failures -- @FloatBits@
-- \/ @DoubleBits@ arguments to @float@\/@double@ formals
-- (@GHC.Internal.Float.$w$cenumFrom1@, @bignat_encode_double@)
-- and single word-rep @RubbishLit@ constructor fields
-- (@$wstep@ @EventManager@) refused on the word lane; eight
-- @non-numeric reference argument@ failures -- @NullAddrLit@ in
-- @addr@ constructor fields (@ForeignPtr@ in @empty1@,
-- @KEvent@ in @KQueue.new5@) refused on the reference lane.
-- (+) each shape now emits on its lane: FP bits verbatim (the
-- @1.0@ double pattern as class constant bytes), word rubbish
-- as the lane zero, null-addr through the pinned
-- @Addr.nullAddr@ RTS call named in the class bytes.
-- (-) non-canonical or short FP bits, wrong-width fields,
-- zero\/multi\/reference rubbish, a label or string literal in
-- an @addr@ field, and a null-address on the word lane all fail
-- closed: no native address is constructed, no placeholder is
-- emitted for a reference shape.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLitargsCheck.hs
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
modName = "LitargsCheck"

top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing

mkF, mkD, mkW, mkA, mkU :: MstgIdent
mkF = top "d" "MkF"; mkD = top "d" "MkD"; mkW = top "d" "MkW"
mkA = top "d" "MkA"; mkU = top "d" "MkU"

con :: MstgIdent -> String -> Integer -> String -> MstgDataCon
con c t tag rep = MstgDataCon c (top "t" t) tag 1 (FieldReps [MstgRep rep])

cons :: [MstgDataCon]
cons = [ con mkF "TF" 1 "float", con mkD "TD" 2 "double"
       , con mkW "TW" 3 "int", con mkA "TA" 4 "addr"
       , con mkU "TU" 5 "unlifted" ]

mkMod :: MstgIdent -> MstgArg -> MstgModule
mkMod c arg = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind
      (MstgBinder (top "v" "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [MstgBinder (MstgIdent Nothing Nothing "v" "i" Nothing (Just 1)) [MstgRep "int"] Nothing] (MCon c [arg])
        (Just [MstgRep "lifted"]) Nothing)

run :: MstgIdent -> MstgArg -> Either String ProductionProgram
run c arg = case lowerProductionArchive [mkMod c arg] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)

bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))

has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False

lit :: MstgLit -> MstgArg
lit = MLitArg

checks :: [(String, Bool)]
checks =
  [ -- (R)\/(+) word lane: FP bit literals verbatim.
    ("+float-1.0", isR (run mkF (lit (FloatBits "3f800000"))))
  , ("+float-0.0", isR (run mkF (lit (FloatBits "00000000"))))
  , ("+double-1.0", isR (run mkD (lit (DoubleBits "3ff0000000000000"))))
  , ("+double-0.0", isR (run mkD (lit (DoubleBits "0000000000000000"))))
  , ("+double-nan", isR (run mkD (lit (DoubleBits "7ff8000000000000"))))
    -- (+) the 1.0 double pattern is the emitted long constant.
  , ("+double-1.0-bytes", has "\63\240" (run mkD (lit (DoubleBits "3ff0000000000000"))))
    -- (R)\/(+) word lane: single int\/word-rep rubbish, lane zero.
  , ("+rubbish-int", isR (run mkW (lit (RubbishLit (map MstgRep ["int"])))))
  , ("+rubbish-int32", isR (run mkW (lit (RubbishLit (map MstgRep ["int32"])))))
  , ("+rubbish-word64", isR (run mkW (lit (RubbishLit (map MstgRep ["word64"])))))
    -- (R)\/(+) reference lane: null-addr through Addr.nullAddr.
  , ("+nulladdr", isR (run mkA (lit NullAddrLit)))
  , ("+nulladdr-call", has "nullAddr" (run mkA (lit NullAddrLit)))
    -- (-) FP spellings fail closed on the word lane.
  , ("-float-uppercase", isL (run mkF (lit (FloatBits "3F800000"))))
  , ("-float-short", isL (run mkF (lit (FloatBits "3f80000"))))
  , ("-double-uppercase", isL (run mkD (lit (DoubleBits "3FF0000000000000"))))
  , ("-double-short", isL (run mkD (lit (DoubleBits "3ff000000000000"))))
  , ("-double-in-float-field", isL (run mkF (lit (DoubleBits "3ff0000000000000"))))
  , ("-float-in-double-field", isL (run mkD (lit (FloatBits "3f800000"))))
    -- (-) rubbish outside the single word-rep row fails closed.
  , ("-rubbish-empty", isL (run mkW (lit (RubbishLit (map MstgRep [])))))
  , ("-rubbish-two-reps", isL (run mkW (lit (RubbishLit (map MstgRep ["int", "int"])))))
  , ("-rubbish-lifted-word", isL (run mkW (lit (RubbishLit (map MstgRep ["lifted"])))))
  , ("-rubbish-float-word", isL (run mkW (lit (RubbishLit (map MstgRep ["float"])))))
  , ("+rubbish-unlifted-ref", isR (run mkU (lit (RubbishLit (map MstgRep ["unlifted"])))))
  , ("+rubbish-lifted-ref", isR (run mkU (lit (RubbishLit (map MstgRep ["lifted"])))))
    -- (-) reference lane: no constructed native addresses.
  , ("-rubbish-mixed-ref", isL (run mkU (lit (RubbishLit (map MstgRep ["lifted", "word"])))))
  , ("-invalid-label", isL (run mkA (lit (LabelLit "free" "data"))))
  , ("+label-addr", has "finalizerFreeAddress" (run mkA (lit (LabelLit "free" "function"))))
  , ("-string-addr", isL (run mkA (lit (StringLit "00"))))
  , ("-nulladdr-word", isL (run mkW (lit NullAddrLit)))
  , ("-floatbits-addr", isL (run mkA (lit (FloatBits "3f800000"))))
  ]
  where
    isR (Right _) = True
    isR (Left _) = False
    isL (Left _) = True
    isL (Right _) = False

main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn "JvmProductionLitargsCheck: ok"
