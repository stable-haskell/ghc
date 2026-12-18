-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for private branch widening in the closure-tier
-- class assembler (slot longjump, Goal 0037), through the public
-- emitter only ('lowerProductionArchive'):
--
-- * R (regression): short branches whose target span exceeds the
--   signed 16-bit offset range were refused ("branch out of range
--   to wcn<N>", the IO.Encoding.UTF8 shape). A word-case arm whose
--   body (2200 inline constructor arms) spans >32767 bytes forces
--   the conditional widening; a 2200-constructor @tagToEnum#@
--   forces the @goto_w@ widening of its join branches.
-- * R-size (regression): a self-backedge method sized so the
--   pre-loop bounce fits @code_length@ but the loop expansion
--   does not (knob 'boundaryPadArms' below; each padding arm adds
--   a fixed byte count, tune by single arms using the refusal's
--   reported size) was accepted before the same-block backedge
--   and refused after it.  It now lowers with the loop arm
--   disabled (no bounded-tail grant reference at all).
-- * + (positive): small word cases and a small @tagToEnum#@ still
--   lower with their ordinary short branches; the small form of
--   the R-size shape keeps the loop arm (grant reference present).
-- * - (negative, size): the R-size shape padded far past the limit
--   still refuses with the assembler's @code_length@ u2 refusal.
-- * - (negative): an out-of-range word-case literal and a
--   non-dense @tagToEnum#@ tycon still refuse fail-closed.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLongjumpCheck.hs.
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "main"
moduleName = "LongjumpCheck"

top :: String -> String -> MstgIdent
top ns name = MstgIdent (Just unitName) (Just moduleName) ns name Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc name o = MstgIdent Nothing Nothing "v" name Nothing (Just o)

binder :: String -> [String] -> Integer -> MstgBinder
binder name reps o = MstgBinder (loc name o) (map MstgRep reps) Nothing

tyT :: MstgIdent
tyT = top "t" "T"

conId :: Integer -> MstgIdent
conId i = top "d" ("C" ++ show i)

xId :: MstgIdent
xId = loc "x" 1

intLit :: String -> MstgExpr
intLit raw = MLit (NumberLit "int" raw)

mkMod :: [MstgDataCon] -> [MstgTyCon] -> [MstgBinder] -> MstgExpr -> [String] -> MstgModule
mkMod cons tycons args body res = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = tycons, mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "v" "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)

nullaryCons :: [Integer] -> [MstgDataCon]
nullaryCons tags = [MstgDataCon (conId i) tyT i 0 (FieldReps []) | i <- tags]

lowers :: MstgModule -> Bool
lowers m = case lowerProductionArchive [m] of
  Right _ -> True; Left _ -> False

hasText :: String -> MstgModule -> Bool
hasText needle m = case lowerProductionArchive [m] of
  Right (_, jar) -> map ord needle `isInfixOf` map fromIntegral (BS.unpack jar)
  Left _ -> False

-- R-conditional: word-case arm body is an inline 2200-arm
-- constructor dispatch (scrutinee a nullary-con literal stays in
-- the same method), so the arm's CIfNe spans >32767 bytes.
refArms :: Integer -> [MstgAlt]
refArms n = [MstgAlt (MDataAlt (conId i)) [] (intLit "3") | i <- [1 .. n]]
  ++ [MstgAlt MDefaultAlt [] (intLit "0")]

bigCaseBody :: Integer -> MstgExpr
bigCaseBody n = MCase (MCon (conId 1) []) (binder "s" ["lifted"] 7) (MAlgAlt tyT) (refArms n)

wordCase :: MstgLit -> MstgExpr -> MstgExpr -> MstgExpr
wordCase lit armBody defBody = MCase (MVar xId) (binder "s" ["word"] 7)
  (MPrimAlt (MstgRep "word"))
  [MstgAlt (MLitAlt lit) [] armBody, MstgAlt MDefaultAlt [] defBody]

bigCondMod :: Integer -> MstgModule
bigCondMod n = mkMod (nullaryCons [1 .. n]) []
  [binder "x" ["word"] 1]
  (wordCase (NumberLit "int" "1") (bigCaseBody n) (intLit "0")) ["int"]

smallCondMod :: MstgModule
smallCondMod = mkMod [] [] [binder "x" ["word"] 1]
  (wordCase (NumberLit "int" "1") (intLit "1") (intLit "0")) ["int"]

badLitMod :: MstgModule
badLitMod = mkMod [] [] [binder "x" ["word"] 1]
  (wordCase (NumberLit "word" "99999999999999999999999999") (intLit "1") (intLit "0")) ["int"]

tagEnumMod :: [Integer] -> [(MstgIdent, Integer)] -> MstgModule
tagEnumMod tags pairs = mkMod (nullaryCons tags) [MstgTyCon tyT pairs]
  [binder "x" ["int"] 1]
  (MOp (MPrimOp "tagToEnum#") [MVarArg xId] [MstgRep "lifted"] (Just tyT)) ["lifted"]

bigGotoMod :: MstgModule
bigGotoMod = tagEnumMod [1 .. 2200] [(conId i, i) | i <- [1 .. 2200]]

smallGotoMod :: MstgModule
smallGotoMod = tagEnumMod [1, 2] [(conId 1, 1), (conId 2, 2)]

badGotoMod :: MstgModule
badGotoMod = tagEnumMod [1, 2] [(conId 1, 1), (conId 2, 3)]

-- Self-backedge size shape: a word+ref top ('entry', the name
-- 'mkMod' binds) whose word-case default arm is the saturated
-- self-call and whose lit arm is the 'bigCaseBody' padding above
-- (inline constructor dispatch, fixed bytes per arm).
entryId :: MstgIdent
entryId = top "v" "entry"

aSelfId, rSelfId :: MstgIdent
aSelfId = loc "a" 6
rSelfId = loc "r" 8

selfMod :: Integer -> MstgModule
selfMod n = mkMod (nullaryCons [1 .. n]) [] selfArgs selfBody ["int"]
  where
    selfArgs = [binder "a" ["int"] 6, binder "r" ["lifted"] 8, binder "x" ["word"] 1]
    selfBody = MCase (MVar xId) (binder "s" ["word"] 7) (MPrimAlt (MstgRep "word"))
      [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (bigCaseBody n)
      , MstgAlt MDefaultAlt []
          (MApp entryId [MVarArg aSelfId, MVarArg rSelfId, MVarArg xId]) ]

-- First padding-arm count (measured at 65554 bytes) at
-- which the bounce form fits the 65535 code_length limit and the
-- loop form does not. The assembler's
-- refusal reports the exact laid-out size.  2200 overflows only
-- branch spans; 4200 overflows code_length even with no loop.
boundaryPadArms :: Integer
boundaryPadArms = 3443

smallSelfMod, boundarySelfMod, oversizedSelfMod :: MstgModule
smallSelfMod = selfMod 3
boundarySelfMod = selfMod boundaryPadArms
oversizedSelfMod = selfMod (boundaryPadArms + 2000)

checks :: [(String, Bool)]
checks =
  [ ("R-conditional-wide", lowers (bigCondMod 2200))
  , ("-method-limit", either (isInfixOf "code_length: u2 limit exceeded") (const False)
      (lowerProductionArchive [bigCondMod 4200]))
  , ("R-backedge-size-fallback",
      lowers boundarySelfMod && not (hasText "tryEnterBoundedTail" boundarySelfMod))
  , ("+-small-backedge-keeps-loop-arm",
      lowers smallSelfMod && hasText "tryEnterBoundedTail" smallSelfMod)
  , ("--oversized-backedge-still-refused",
      either (isInfixOf "code_length: u2 limit exceeded") (const False)
        (lowerProductionArchive [oversizedSelfMod]))
  , ("R-goto-wide", lowers bigGotoMod)
  , ("+-small-word-case", lowers smallCondMod)
  , ("+-small-tagToEnum", hasText "tagToEnumOutOfRange" smallGotoMod)
  , ("--bad-word-literal", not (lowers badLitMod))
  , ("--tagToEnum-nondense", not (lowers badGotoMod))
  ]

main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionLongjumpCheck: " ++ show (length checks) ++ " checks passed")
