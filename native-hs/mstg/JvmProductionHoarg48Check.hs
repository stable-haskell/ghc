-- SPDX-License-Identifier: Apache-2.0
-- | Triad for higher-order lane inference of unshadowed declared
-- function objects in 'JvmProductionLower' (slot hoarg48; pinned
-- corpus failures in @Control.Applicative@, @Data.Bifoldable@,
-- @Data.Bifunctor@, @Data.Bitraversable@ and @Data.Semigroup@:
-- "higher-order argument lane unknown for unbound variable
-- breakpoint", "... $fApplicativeP_$cpure"). Both names are arity-1
-- @ghc-internal@ functions arriving only as import rows (no linked
-- sibling top in the referencing module), and 'lowerRArg' already
-- materializes them as PAPs via 'resolveCallee'; 'hoLaneOfArg'
-- recognised only lexical locations, statics slots and linked
-- tops.
--
-- * Regression (+): @f chr@ (pinned boot import, arity 1) and
--   @f breakpoint@ (sibling-module top) emit the @applyRef@ PIC over
--   @Pap.ofFunction@; @f x <fn>@ emits @apply2WR@.
-- * Positive (+): an own-module top function object likewise;
--   a word parameter shadowing the import identity stays word
--   (@apply1W@), never widened to the import PAP.
-- * Negative (-): an undeclared same-module name and a declared
--   nullary top (no @Pap.ofFunction@ arity) refuse fail-closed.
--
-- FP-bit literal lanes (NoFib job-1943: @fem@, @gamteb@, @simple@,
-- @sphere@ all blocked on "higher-order argument lane unknown for
-- literal FloatBits\/DoubleBits ..." in worker wrappers):
-- * Regression (R): @FloatBits "00000000"@ (@fem@ forwarding) and
--   @DoubleBits@ @4059000000000000@ (@gamteb@), @0000000000000000@
--   (@simple@), @3ff0000000000000@ (@sphere@) as sole HO arguments
--   emit @apply1W@ (the proven word-lane bits push of 'lowerWArg').
-- * Positive (+): @FloatBits "3f800000"@ (@1.0f@) and a two-argument
--   word+FP application (@apply2WW@) likewise.
-- * Negative (-): non-canonical (uppercase) or wrong-width FP bits
--   refuse fail-closed; unrelated ambiguous literals (@StringLit@,
--   float-rep @RubbishLit@) keep the lane-unknown refusal.
module Main (main) where

import Data.Word (Word8)
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionLink (..), ProductionProgram (..), lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "Hoarg48Check"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
glob :: String -> String -> String -> String -> MstgIdent
glob u md ns n = MstgIdent (Just u) (Just md) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
xId, fId, scrId :: MstgIdent
xId = loc "x" 1; fId = loc "f" 2; scrId = loc "scr" 4
chrId, bpId :: MstgIdent
chrId = glob unitName "GHC.Internal.Char" "v" "chr"
bpId = glob unitName "GHC.Internal.Base" "v" "breakpoint"
mkF :: MstgIdent
mkF = top "d" "MkF"
fnBind :: MstgBind
fnBind = fun "fn" [binder (loc "fx" 6) ["int"], binder (loc "fr" 7) ["lifted"]]
  ["int"] (MVar (loc "fx" 6))
ownBind, nullBind :: MstgBind
ownBind = fun "targetFn" [binder (loc "ta" 21) ["lifted"]] ["lifted"]
  (MVar (loc "ta" 21))
nullBind = fun "nullaryTop" [] ["int"] (MLit (NumberLit "int" "7"))
-- | @case MkF fn of MkF f -> body@ (f: LRJava, entry param: LWParam).
withF :: MstgExpr -> MstgExpr
withF body = MCase (MCon mkF [MVarArg (top "v" "fn")]) (binder scrId ["lifted"])
  MPolyAlt [MstgAlt (MDataAlt mkF) [binder fId ["lifted"]] body]
mkMod :: MstgIdent -> MstgExpr -> MstgModule
mkMod paramId entryBody = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon mkF (top "t" "F") 1 1 (FieldReps [MstgRep "lifted"]) ]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False
      [ fnBind, ownBind, nullBind
      , fun "entry" [binder paramId ["int"]] ["int"] entryBody ]] }
bpBind :: MstgBind
bpBind = MstgBind (binder bpId [])
  (MClosure "reentrant" "dont-care" []
    [binder (loc "ba" 31) ["lifted"]] (MVar (loc "ba" 31))
    (Just [MstgRep "lifted"]) Nothing)
otherMod :: MstgModule
otherMod = MstgModule
  { mstgUnit = unitName, mstgName = "GHC.Internal.Base", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bpBind]] }
entryName :: String
entryName = modName ++ ".entry"
run :: [MstgModule] -> MstgExpr -> Either String ProductionProgram
run mods _body = case lowerProductionProgram mods entryName of
  Left why -> Left why
  Right link -> Right (plProgram link)
run1, run2 :: MstgExpr -> Either String ProductionProgram
run1 body = run [mkMod xId body] body
run2 body = run [mkMod xId body, otherMod] body
runShadow :: Either String ProductionProgram
runShadow = run [mkMod chrId (withF (app [MVarArg chrId]))] (withF (app [MVarArg chrId]))
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
app :: [MstgArg] -> MstgExpr
app = MApp fId
xA, chrA, bpA, ownA, nullA, ghostA :: MstgArg
xA = MVarArg xId
chrA = MVarArg chrId; bpA = MVarArg bpId
ownA = MVarArg (top "v" "targetFn")
nullA = MVarArg (top "v" "nullaryTop")
ghostA = MVarArg (top "v" "ghostFn")
-- FP-bit literal actuals (job-1943 regression values verbatim)
fl0A, fl1A, dbl0A, dbl100A, dbl1A, badFlA, badDblA, strA, rubA :: MstgArg
fl0A = MLitArg (FloatBits "00000000")
fl1A = MLitArg (FloatBits "3f800000")
dbl0A = MLitArg (DoubleBits "0000000000000000")
dbl100A = MLitArg (DoubleBits "4059000000000000")
dbl1A = MLitArg (DoubleBits "3ff0000000000000")
badFlA = MLitArg (FloatBits "3F800000")
badDblA = MLitArg (DoubleBits "00000000")
strA = MLitArg (StringLit "00")
rubA = MLitArg (RubbishLit [MstgRep "float"])
laneNeedle :: String
laneNeedle = "higher-order argument lane unknown"
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
-- | Exact dynamic outcome for a sole-ref apply to the unknown @f@:
-- one class carries the @applyRef@ PIC site (bootstrap handle, site
-- name/descriptor, @BootstrapMethods@ entry and the @invokedynamic@
-- opcode past its header) and no class retains static @apply1R@.
picClass :: (String, BS.ByteString) -> Bool
picClass (_, bs) =
  let s = map (toEnum . fromIntegral) (BS.unpack bs)
  in all (`isInfixOf` s)
       [ "bootstrapRef", "applyRef", "ghcjvm/rts/ApplyBootstrap"
       , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
       , "BootstrapMethods" ]
       && indyOpcode (drop 8 (BS.unpack bs))
dynPic :: Either String ProductionProgram -> Bool
dynPic (Right prog) =
  any picClass (prodClasses prog)
    && not ("apply1R" `isInfixOf` bytesOf prog)
dynPic (Left _) = False
-- | JVMS @invokedynamic@ (@0xBA@, pool index, two zero bytes),
-- scanned past the 8-byte class header (magic contains @0xBA@).
indyOpcode :: [Word8] -> Bool
indyOpcode (186 : _ : _ : 0 : 0 : _) = True
indyOpcode (_ : rest) = indyOpcode rest
indyOpcode [] = False
refusedLane :: Either String ProductionProgram -> Bool
refusedLane (Left why) = laneNeedle `isInfixOf` why
refusedLane (Right _) = False
refusedWith :: String -> Either String ProductionProgram -> Bool
refusedWith needle (Left why) = needle `isInfixOf` why
refusedWith _ (Right _) = False
checks :: [(String, Bool)]
checks =
  [ -- (R) import function object: pinned-boot chr as HO argument
    ("R-import-apply1R", dynPic (run1 (withF (app [chrA]))))
  , ("R-import-pap", has "ofFunction" (run1 (withF (app [chrA]))))
  , ("R-import-apply2WR", has "apply2WR" (run1 (withF (app [xA, chrA]))))
    -- (R) sibling-module top function object (breakpoint shape)
  , ("R-sibling-apply1R", dynPic (run2 (withF (app [bpA]))))
    -- (+) own-module top function object
  , ("+own-apply1R", dynPic (run1 (withF (app [ownA]))))
  , ("+own-apply2WR", has "apply2WR" (run1 (withF (app [xA, ownA]))))
    -- (+) word shadow of the import identity stays on the word lane
  , ("+shadow-word", has "apply1W" runShadow)
    -- (-) unknowns and nullary widening refuse fail-closed
  , ("-undeclared", refusedLane (run1 (withF (app [ghostA]))))
  , ("-nullary-top", refusedLane (run1 (withF (app [nullA]))))
    -- (R) job-1943 FP-bit regressions: fem/gamteb/simple/sphere values
  , ("R-fem-floatbits0", has "apply1W" (run1 (withF (app [fl0A]))))
  , ("R-gamteb-double100", has "apply1W" (run1 (withF (app [dbl100A]))))
  , ("R-simple-double0", has "apply1W" (run1 (withF (app [dbl0A]))))
  , ("R-sphere-double1", has "apply1W" (run1 (withF (app [dbl1A]))))
    -- (+) other canonical FP bits and word+FP composition
  , ("+float1-apply1W", has "apply1W" (run1 (withF (app [fl1A]))))
  , ("+word-double-apply2WW", has "apply2WW" (run1 (withF (app [xA, dbl1A]))))
  , ("+double-word-apply2WW", has "apply2WW" (run1 (withF (app [dbl1A, xA]))))
    -- (-) bad FP spellings refuse; ambiguous literals stay lane-unknown
  , ("-floatbits-upper", refusedWith "bad FloatBits" (run1 (withF (app [badFlA]))))
  , ("-doublebits-short", refusedWith "bad DoubleBits" (run1 (withF (app [badDblA]))))
  , ("-stringlit-ho", refusedLane (run1 (withF (app [strA]))))
  , ("-rubbish-float-ho", refusedLane (run1 (withF (app [rubA]))))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionHoarg48Check ok=" ++ show (length checks))
