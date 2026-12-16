-- SPDX-License-Identifier: Apache-2.0
-- | Emission triad for the recursive 'localPap' lane optimisation
-- in 'JvmProductionLower' (slot papreps): in the recursive arm
-- only, zero word\\/ref lanes ride the shared
-- @Con.EMPTY_WORDS@\\/@Con.EMPTY_REFS@ singletons instead of fresh
-- zero-length arrays, and a physical capture prefix of at most
-- eight lanes rides @Pap.canonicalReps(mask, len)@ (bit @i@ set
-- iff lane @i@ is a reference) instead of a fresh @byte[len]@.
-- Fallback past eight lanes is the previous fresh-array emission,
-- byte for byte. @Pap.seal@ is only a release fence and no RTS
-- reader mutates @argReps@, so sharing canonical reps and empty
-- lanes cannot be observed or corrupted after construction; the
-- knot fill of a non-empty refs lane still completes before
-- @seal@, and an empty refs lane has no fill to publish.
--
-- * (R) regression: the zero-word knot shape (a recursive
--   function capturing only its recursive thunk sibling) emitted
--   a fresh @long[0]@ and a fresh reps array.
-- * (+) zero-ref (words only), mixed four-lane @W R W R@
--   (mask 10, len 4, asserted at the emitted @bipush 10; iconst_4; invokestatic@ sequence), and
--   the nine-lane overflow shape (exact fresh-array fallback)
--   all lower; the knot shapes still emit
--   @unsafeSharingEnv@ + @seal@.
-- * (-) an unknown capture still refuses fail-closed.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionLowerPaprepsCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (chr)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
u :: String
u = "tu"
m :: String
m = "Papreps"
top :: String -> String -> String -> MstgIdent
top mm ns n = MstgIdent (Just u) (Just mm) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
mkT, gI, fI, scrI, aI :: MstgIdent
mkT = top m "d" "MkT"
gI = loc "g" 7; fI = loc "f" 6; scrI = loc "scr" 4; aI = loc "a" 10
wrapW :: MstgExpr -> MstgIdent -> Integer -> MstgExpr
wrapW acc w i = MCase (MVar w) (binder (loc "dw" (80 + i)) ["int"])
  (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] acc]
wrapR :: MstgExpr -> MstgIdent -> Integer -> MstgExpr
wrapR acc r i = MCase (MVar r) (binder (loc "dsx" i) ["lifted"])
  MPolyAlt [MstgAlt MDefaultAlt [] acc]
plusW :: MstgIdent -> MstgIdent -> MstgExpr
plusW a b = MOp (MPrimOp "+#") [MVarArg a, MVarArg b] [MstgRep "int"] Nothing
mkMod :: [MstgBinder] -> MstgIdent -> MstgBind -> MstgBind -> MstgModule
mkMod args tI thunk g = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon mkT (top m "t" "T") 1 2
      (FieldReps [MstgRep "word", MstgRep "lifted"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False
      [MstgBind (binder (top m "v" "entry") ["int"])
        (MClosure "reentrant" "" [] args
          (MLet True [thunk, g]
            (MCase (MVar tI) (binder scrI ["lifted"]) MPolyAlt
              [MstgAlt (MDataAlt mkT) [binder fI ["word"], binder gI ["lifted"]]
                 (MVar fI)]))
          (Just [MstgRep "int"]) Nothing)]]
  }
thunkB :: MstgIdent -> MstgIdent -> MstgBind
thunkB tI wI = MstgBind (binder tI ["lifted"])
  (MClosure "updatable" "" [gI] []
    (MCon mkT [MVarArg wI, MVarArg gI]) (Just [MstgRep "lifted"]) Nothing)
gB :: [MstgIdent] -> MstgExpr -> [String] -> MstgBind
gB free body res = MstgBind (binder gI ["lifted"])
  (MClosure "reentrant" "" free [binder aI ["lifted"]]
    body (Just (map MstgRep res)) Nothing)
awI, brI, cwI, drI, ewI, frI, gwI, hrI, iwI :: MstgIdent
awI = loc "aw" 1; brI = loc "br" 2; cwI = loc "cw" 3; drI = loc "dr" 4
ewI = loc "ew" 5; frI = loc "fr" 6; gwI = loc "gw" 7; hrI = loc "hr" 8
iwI = loc "iw" 9
xI, pI, vI, uI :: MstgIdent
xI = loc "x" 1; pI = loc "p" 5; vI = loc "v" 8; uI = loc "u" 99
knotM, zeroRefM, mixedM, overM, unkM :: MstgModule
knotM = mkMod [binder xI ["int"], binder pI ["lifted"]] vI
  (thunkB vI xI) (gB [vI] (MVar vI) ["lifted"])
zeroRefM = mkMod [binder awI ["int"], binder cwI ["int"]] vI
  (thunkB vI awI) (gB [awI, cwI] (plusW awI cwI) ["int"])
mixedM = mkMod [binder awI ["int"], binder brI ["lifted"], binder cwI ["int"]]
  drI (thunkB drI awI)
  (gB [awI, brI, cwI, drI]
    (wrapR (wrapW (wrapW (MVar drI) cwI 1) awI 0) brI 2) ["lifted"])
overM = mkMod [binder awI ["int"], binder brI ["lifted"], binder cwI ["int"]
    , binder drI ["lifted"], binder ewI ["int"], binder frI ["lifted"]
    , binder gwI ["int"], binder iwI ["lifted"]]
  hrI (thunkB hrI awI)
  (gB [awI, brI, cwI, drI, ewI, frI, gwI, hrI, iwI]
    (wrapR (wrapW (wrapR (wrapW (wrapR (wrapW (wrapR (wrapW (MVar hrI) gwI 3)
      iwI 4) ewI 2) frI 3) cwI 1) drI 2) awI 0) brI 1) ["lifted"])
unkM = mkMod [binder awI ["int"]] vI
  (thunkB vI awI) (gB [awI, uI] (plusW uI awI) ["int"])
run :: MstgModule -> Either String String
run mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _jar) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack) (map snd classes))
has :: String -> Either String String -> Bool
has frag (Right bytes) = frag `isInfixOf` bytes
has _ (Left _) = False
lacks :: String -> Either String String -> Bool
lacks frag (Right bytes) = not (frag `isInfixOf` bytes)
lacks _ (Left _) = False
refusedWith :: String -> Either String String -> Bool
refusedWith frag (Left why) = frag `isInfixOf` why
refusedWith _ (Right _) = False
detail :: Either String String -> String
detail (Left why) = "actual refusal: " ++ why
detail (Right _) = "actual: lowered"
checks :: [(String, Bool, String)]
checks =
  let rKnot = run knotM; rZero = run zeroRefM; rMix = run mixedM
      rOver = run overM; rUnk = run unkM
      mixedCall = map chr [0x10, 10, 0x07, 0xb8]
  in
  [ ("R-knot-canonical", has "canonicalReps" rKnot, detail rKnot)
  , ("R-knot-empty-words", has "EMPTY_WORDS" rKnot, detail rKnot)
  , ("R-knot-unsafe-sharing", has "unsafeSharingEnv" rKnot, detail rKnot)
  , ("R-knot-seal", has "seal" rKnot, detail rKnot)
  , ("+zero-ref-empty-refs", has "EMPTY_REFS" rZero, detail rZero)
  , ("+zero-ref-canonical", has "canonicalReps" rZero, detail rZero)
  , ("+zero-ref-no-empty-words", lacks "EMPTY_WORDS" rZero, detail rZero)
  , ("+mixed-mask10-len4", has mixedCall rMix, detail rMix)
  , ("+mixed-canonical", has "canonicalReps" rMix, detail rMix)
  , ("+mixed-no-empty-lanes"
      , lacks "EMPTY_WORDS" rMix && lacks "EMPTY_REFS" rMix, detail rMix)
  , ("+overflow-lowers-fallback"
      , lacks "canonicalReps" rOver && has "unsafeSharingEnv" rOver
        && lacks "EMPTY_WORDS" rOver && lacks "EMPTY_REFS" rOver
      , detail rOver)
  , ("-unknown-capture"
      , refusedWith "captures unknown" rUnk, detail rUnk)
  ]
main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionLowerPaprepsCheck ok=" ++ show (length checks))
