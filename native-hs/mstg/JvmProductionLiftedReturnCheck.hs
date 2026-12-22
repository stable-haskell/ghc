-- SPDX-License-Identifier: Apache-2.0
-- | Triad for Note [One return frame for lifted scrutinees] in
-- 'JvmProductionLower' (the 'DemandLifted' optimization),
-- through the public emitter only ('lowerProductionArchive'):
--
-- (R) regression: an application scrutinee nested under a lifted
-- case, with a live word field (and the outer reference) used after
-- the nested case -- the 'JvmProductionLowerLocsavesCheck' shape.
-- Pre-fix this installed two return frames (@caseR@ Resume plus a
-- WHNF @caseA@) and re-entered even a ready constructor.  The check
-- parses every emitted class method and requires: no @.caseR@
-- continuation info name anywhere, and a @caseA@-style method whose
-- code is exactly the DemandLifted guard -- @instanceof Con;
-- ifne L; aload_1; getfield Fiber.r; iconst_0; aaload;
-- instanceof Pap; ifne L; iconst_1; ireturn; L:@ (ENTER=1; the
-- reload reads @r[0]@ afresh before Pap, and @L@ is 20 bytes
-- after the Con @instanceof@, both branches to it).
-- On the pre-fix emitter @.caseR@ is present and no method carries
-- that Con\/Pap pattern, so (R) fails first.
--
-- (+) the same one-frame guard (no @.caseR@, Con\/Pap+ENTER pattern
-- present) for: a default-only nested lifted case; a data arm with
-- a default arm; two chained application-scrutinee lifted cases
-- (pattern occurs at least twice, one per frame); and a default
-- case whose lifted binder is returned as the lifted result.
--
-- (-) fail-closed / no-inappropriate-entering controls:
--   * a word-valued nested scrutinee (literal arm) inside a lifted
--     reference case refuses with the pinned needle;
--   * a non-lifted (@[int]@) case binder keeps the old two-frame
--     path (@.caseR@ present, Thunk\/WHNF guard present, no
--     Con\/Pap lifted guard) -- the gate is exactly @["lifted"]@;
--   * an @[unlifted]@ poly binder takes the ready-carrier
--     @unliftedCase@ route (no Con\/Pap guard, which would ENTER a
--     legitimate non-Con\/Pap carrier such as a byte array);
--   * the raw @getStackClosurezh@ case binds raw through
--     @stackClosureCase@ with no @caseR@\/@caseA@ and no lifted
--     guard (entering it would force its own update frame).
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLiftedReturnCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName :: String
unitName = "tu"

top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just unitName) (Just m) ns n Nothing Nothing

binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = MstgBinder (top m ns n) (map MstgRep reps) Nothing

fun :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun m name args body resReps = MstgBind (binder m "v" name [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep resReps)) Nothing)

mkMod :: String -> [MstgBind] -> MstgModule
mkMod m binds = MstgModule
  { mstgUnit = unitName, mstgName = m
  , mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top m "d" "MkT") (top m "t" "T") 1 1
                      (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }

-- | @mk x = MkT x@ (word field) and @g x = x@, in module @m@.
helpers :: String -> [MstgBind]
helpers m =
  [ fun m "mk" [binder m "v" "x" ["int"]]
      (MCon (top m "d" "MkT") [MVarArg (top m "v" "x")]) ["lifted"]
  , fun m "g" [binder m "v" "x" ["int"]] (MVar (top m "v" "x")) ["int"] ]

-- | Outer lifted case on @box@ extracting the live word field @f@.
outerCase :: String -> MstgExpr -> MstgExpr
outerCase m armBody = MCase (MVar (top m "v" "box"))
  (binder m "v" "scr" ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt (top m "d" "MkT")) [binder m "v" "f" ["word"]] armBody]

addFF :: String -> String -> String -> MstgExpr
addFF m a b = MOp (MPrimOp "+#")
  [MVarArg (top m "v" a), MVarArg (top m "v" b)] [MstgRep "int"] Nothing

entryArgs :: String -> [MstgBinder]
entryArgs m = [binder m "v" "box" ["lifted"], binder m "v" "y" ["int"]]

appMk :: String -> MstgExpr
appMk m = MApp (top m "v" "mk") [MVarArg (top m "v" "y")]

-- (R) Nested application scrutinee, data arm, live word field @f@.
regMod :: MstgModule
regMod = mkMod "LiftRetR" (helpers "LiftRetR" ++
  [ fun "LiftRetR" "outerR" (entryArgs "LiftRetR")
      (outerCase "LiftRetR" nested) ["int"] ])
  where
    nested = MCase (appMk "LiftRetR") (binder "LiftRetR" "v" "scr2" ["lifted"])
      MPolyAlt [MstgAlt (MDataAlt (top "LiftRetR" "d" "MkT"))
                    [binder "LiftRetR" "v" "f2" ["word"]] (addFF "LiftRetR" "f" "f2")]

-- (+) Default-only nested lifted case; live word field @f@ survives.
defMod :: MstgModule
defMod = mkMod "LiftRetPD" (helpers "LiftRetPD" ++
  [ fun "LiftRetPD" "outerD" (entryArgs "LiftRetPD")
      (outerCase "LiftRetPD" nested) ["int"] ])
  where
    nested = MCase (appMk "LiftRetPD") (binder "LiftRetPD" "v" "scr2" ["lifted"])
      MPolyAlt [MstgAlt MDefaultAlt [] (MVar (top "LiftRetPD" "v" "f"))]

-- (+) Data arm plus a default arm under the nested lifted case.
dataMod :: MstgModule
dataMod = mkMod "LiftRetPData" (helpers "LiftRetPData" ++
  [ fun "LiftRetPData" "outerData" (entryArgs "LiftRetPData")
      (outerCase "LiftRetPData" nested) ["int"] ])
  where
    nested = MCase (appMk "LiftRetPData")
      (binder "LiftRetPData" "v" "scr2" ["lifted"]) MPolyAlt
      [ MstgAlt (MDataAlt (top "LiftRetPData" "d" "MkT"))
          [binder "LiftRetPData" "v" "f2" ["word"]] (addFF "LiftRetPData" "f" "f2")
      , MstgAlt MDefaultAlt [] (MVar (top "LiftRetPData" "v" "f")) ]

-- (+) Two chained application-scrutinee lifted cases (two frames).
chainMod :: MstgModule
chainMod = mkMod "LiftRetPChain" (helpers "LiftRetPChain" ++
  [ fun "LiftRetPChain" "outerC" (entryArgs "LiftRetPChain")
      (outerCase "LiftRetPChain" mid) ["int"] ])
  where
    m = "LiftRetPChain"
    inner = MCase (appMk m) (binder m "v" "scr3" ["lifted"]) MPolyAlt
      [MstgAlt (MDataAlt (top m "d" "MkT")) [binder m "v" "f3" ["word"]]
        (addFF m "f2" "f3")]
    mid = MCase (appMk m) (binder m "v" "scr2" ["lifted"]) MPolyAlt
      [MstgAlt (MDataAlt (top m "d" "MkT")) [binder m "v" "f2" ["word"]] inner]

-- (+) Default case returning the lifted binder itself as the result.
liftBinderMod :: MstgModule
liftBinderMod = mkMod "LiftRetPLift" (helpers "LiftRetPLift" ++
  [ fun "LiftRetPLift" "retL"
      [binder "LiftRetPLift" "v" "y" ["int"], binder "LiftRetPLift" "v" "h" ["lifted"]]
      body ["lifted"] ])
  where
    m = "LiftRetPLift"
    body = MCase (MApp (top m "v" "h") [MVarArg (top m "v" "y")])
      (binder m "v" "scrL" ["lifted"]) MPolyAlt
      [MstgAlt MDefaultAlt [] (MVar (top m "v" "scrL"))]

-- (-) Malformed: word-valued nested scrutinee in a reference case.
wordMod :: MstgModule
wordMod = mkMod "LiftRetNWord" (helpers "LiftRetNWord" ++
  [ fun "LiftRetNWord" "entryN"
      [binder "LiftRetNWord" "v" "x" ["int"], binder "LiftRetNWord" "v" "a" ["lifted"]]
      body ["int"] ])
  where
    m = "LiftRetNWord"
    inner = MCase (MApp (top m "v" "g") [MVarArg (top m "v" "x")])
      (binder m "v" "wscr" ["int"]) (MPrimAlt (MstgRep "int"))
      [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1"))
      , MstgAlt MDefaultAlt [] (MVar (top m "v" "wscr")) ]
    body = MCase inner (binder m "v" "scr" ["lifted"]) MPolyAlt
      [MstgAlt MDefaultAlt [] (MVar (top m "v" "x"))]

-- (-) Non-lifted binder: must keep the two-frame WHNF path.
intBinderMod :: MstgModule
intBinderMod = mkMod "LiftRetNInt" (helpers "LiftRetNInt" ++
  [ fun "LiftRetNInt" "entryI"
      [binder "LiftRetNInt" "v" "x" ["int"], binder "LiftRetNInt" "v" "h" ["lifted"]]
      body ["int"] ])
  where
    m = "LiftRetNInt"
    body = MCase (MApp (top m "v" "h") [MVarArg (top m "v" "x")])
      (binder m "v" "scrI" ["int"]) MPolyAlt
      [MstgAlt MDefaultAlt [] (MVar (top m "v" "x"))]

-- (-) Unlifted binder: ready-carrier route, no Con\/Pap guard.
unliftMod :: MstgModule
unliftMod = mkMod "LiftRetNUnlift" (helpers "LiftRetNUnlift" ++
  [ fun "LiftRetNUnlift" "entryU"
      [binder "LiftRetNUnlift" "v" "x" ["int"], binder "LiftRetNUnlift" "v" "h" ["lifted"]]
      body ["int"] ])
  where
    m = "LiftRetNUnlift"
    body = MCase (MApp (top m "v" "h") [MVarArg (top m "v" "x")])
      (binder m "v" "bn" ["unlifted"]) MPolyAlt
      [MstgAlt MDefaultAlt [] (MVar (top m "v" "x"))]

-- (-) Raw stack-closure case: bind raw, never enter.
rawMod :: MstgModule
rawMod = mkMod "LiftRetNRaw"
  [ fun "LiftRetNRaw" "entryRaw"
      [binder "LiftRetNRaw" "v" "snap" ["unlifted"], binder "LiftRetNRaw" "v" "off" ["word"]]
      body ["lifted"] ]
  where
    m = "LiftRetNRaw"
    scrut = MOp (MPrimCall "getStackClosurezh" "ghc-internal")
      [MVarArg (top m "v" "snap"), MVarArg (top m "v" "off")]
      [MstgRep "lifted"] Nothing
    body = MCase scrut (binder m "v" "c" ["lifted"]) MPolyAlt
      [MstgAlt MDefaultAlt [] (MVar (top m "v" "c"))]

-- Minimal class decoder (mirrors JvmProductionRetcont46Check):
-- constant pool plus every method's Code array, bounds checked.
type Bytes = [Int]
data Cp = CpUtf String | CpClass Int | CpOther deriving (Eq, Show)
rdU2 :: Bytes -> Maybe (Int, Bytes)
rdU2 (a : b : r) = Just (a * 256 + b, r); rdU2 _ = Nothing
rdU4 :: Bytes -> Maybe (Int, Bytes)
rdU4 (a : b : c : d : r) = Just (((a * 256 + b) * 256 + c) * 256 + d, r)
rdU4 _ = Nothing
skipB :: Int -> Bytes -> Maybe Bytes
skipB n bs = if length bs >= n then Just (drop n bs) else Nothing
cpEntry :: Bytes -> Maybe (Cp, Int, Bytes)
cpEntry (tag : r) = case tag of
  1 -> do (n, r1) <- rdU2 r; _ <- skipB n r1
          pure (CpUtf (map toEnum (take n r1)), 1, drop n r1)
  3 -> other <$> skipB 4 r
  4 -> other <$> skipB 4 r
  5 -> two <$> skipB 8 r
  6 -> two <$> skipB 8 r
  7 -> do (i, r1) <- rdU2 r; pure (CpClass i, 1, r1)
  9 -> skip2 <$> skipB 4 r
  10 -> skip2 <$> skipB 4 r
  11 -> skip2 <$> skipB 4 r
  12 -> skip2 <$> skipB 4 r
  15 -> other <$> skipB 3 r
  17 -> skip2 <$> skipB 4 r
  18 -> skip2 <$> skipB 4 r
  _ | tag `elem` [8, 16, 19, 20] -> other <$> skipB 2 r
    | otherwise -> Nothing
  where other bs = (CpOther, 1, bs); two bs = (CpOther, 2, bs)
        skip2 bs = (CpOther, 1, bs)
cpEntry [] = Nothing
parseCp :: Int -> Bytes -> Maybe (Map.Map Int Cp, Bytes)
parseCp count = go 1 Map.empty
  where
    go i acc bs
      | i >= count = Just (acc, bs)
      | otherwise = do (e, slots, r) <- cpEntry bs
                       go (i + slots) (Map.insert i e acc) r
cpUtf :: Map.Map Int Cp -> Int -> String
cpUtf cp i = case Map.lookup i cp of Just (CpUtf s) -> s; _ -> ""
classNameAt :: Map.Map Int Cp -> Int -> String
classNameAt cp i = case Map.lookup i cp of
  Just (CpClass ni) -> cpUtf cp ni; _ -> ""
skipAttrs :: Bytes -> Maybe Bytes
skipAttrs bs = do (n, r) <- rdU2 bs; goA n r
  where goA 0 r = Just r
        goA k r = do (_, r1) <- rdU2 r; (len, r2) <- rdU4 r1
                     r3 <- skipB len r2; goA (k - 1) r3
skipMembers :: Bytes -> Maybe Bytes
skipMembers bs = do (n, r) <- rdU2 bs; goM n r
  where goM 0 r = Just r
        goM k r = do r1 <- skipB 6 r; r2 <- skipAttrs r1; goM (k - 1) r2
methodCodes :: Map.Map Int Cp -> Bytes -> Maybe [Bytes]
methodCodes cp bs = do (n, r) <- rdU2 bs; go n r []
  where
    go 0 _ acc = Just acc
    go k r acc = do
      (_, r1) <- rdU2 r; (ni, r2) <- rdU2 r1
      let _nm = cpUtf cp ni
      (codes, r3) <- goAttrs (drop 2 r2)
      go (k - 1) r3 (codes ++ acc)
    goAttrs bs2 = do (na, r3) <- rdU2 bs2; goA na r3
      where goA 0 r = Just ([], r)
            goA m r = do (ai, r1) <- rdU2 r; (len, r2) <- rdU4 r1
                         rest <- skipB len r2
                         got <- if cpUtf cp ai == "Code"
                                  then codeOf len (take len r2) else pure []
                         (more, r4) <- goA (m - 1) rest
                         pure (got ++ more, r4)
    codeOf alen abody
      | alen < 10 = Nothing
      | otherwise = do (_, r1) <- rdU2 abody; (_, r2) <- rdU2 r1
                       (clen, r3) <- rdU4 r2
                       if clen + 10 <= alen then Just [take clen r3] else Nothing
-- | Methods with their constant pool, for instanceof resolution.
decodeClass :: Bytes -> Maybe (Map.Map Int Cp, [Bytes])
decodeClass bs = do
  (cpCount, _) <- rdU2 (drop 8 bs)
  if take 4 bs /= [0xCA, 0xFE, 0xBA, 0xBE] || cpCount < 1 then Nothing else do
    (cp, r1) <- parseCp cpCount (drop 10 bs)
    r2 <- skipB 6 r1; (ic, r3) <- rdU2 r2; r4 <- skipB (2 * ic) r3
    r5 <- skipMembers r4
    codes <- methodCodes cp r5
    pure (cp, codes)

byteAt :: Bytes -> Int -> Maybe Int
byteAt bs i = if i < 0 then Nothing else go i bs
  where go _ [] = Nothing
        go 0 (x : _) = Just x
        go k (_ : xs) = go (k - 1) xs
s16At :: Bytes -> Int -> Maybe Int
s16At bs i = do a <- byteAt bs i; b <- byteAt bs (i + 1)
                let v = a * 256 + b
                pure (if v >= 32768 then v - 65536 else v)
u2At :: Bytes -> Int -> Maybe Int
u2At bs i = do a <- byteAt bs i; b <- byteAt bs (i + 1); pure (a * 256 + b)
isInstanceOf :: Map.Map Int Cp -> Bytes -> Int -> String -> Bool
isInstanceOf cp code i owner =
  byteAt code i == Just 0xC1
    && maybe False (== owner) (classNameAt cp <$> u2At code (i + 1))
-- | Branch target of the @if*@ at opcode offset @op@: JVM targets
-- are relative to the opcode itself, not to its 2-byte operand.
branchTo :: Bytes -> Int -> Maybe Int
branchTo code op = (op +) <$> s16At code (op + 1)
-- | The 'DemandLifted' guard at offset @i@ (the Con @instanceof@):
-- @instanceof Con; ifne L; aload_1; getfield Fiber.r; iconst_0;
-- aaload; instanceof Pap; ifne L; iconst_1; ireturn; L:@ with
-- @L = i+20@ for both branches (second @ifne@ at @i+15@).
liftedGuardAt :: Map.Map Int Cp -> Bytes -> Int -> Bool
liftedGuardAt cp code i =
     isInstanceOf cp code i "ghcjvm/rts/Con"
  && byteAt code (i + 3) == Just 0x9A
  && branchTo code (i + 3) == Just (i + 20)
  && byteAt code (i + 6) == Just 0x2B
  && byteAt code (i + 7) == Just 0xB4
  && byteAt code (i + 10) == Just 0x03
  && byteAt code (i + 11) == Just 0x32
  && isInstanceOf cp code (i + 12) "ghcjvm/rts/Pap"
  && byteAt code (i + 15) == Just 0x9A
  && branchTo code (i + 15) == Just (i + 20)
  && byteAt code (i + 18) == Just 0x04
  && byteAt code (i + 19) == Just 0xAC
-- | The 'DemandWHNF' guard at offset @i@:
-- @instanceof Thunk; ifeq L; iconst_1; ireturn; L:@ with @L = i+8@.
whnfGuardAt :: Map.Map Int Cp -> Bytes -> Int -> Bool
whnfGuardAt cp code i =
     isInstanceOf cp code i "ghcjvm/rts/Thunk"
  && byteAt code (i + 3) == Just 0x99
  && branchTo code (i + 3) == Just (i + 8)
  && byteAt code (i + 6) == Just 0x04
  && byteAt code (i + 7) == Just 0xAC

run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram (mstgName moduled) classes)
allBytes :: Either String ProductionProgram -> Bytes
allBytes (Right prog) =
  concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
allBytes (Left _) = []
guardCount :: (Map.Map Int Cp -> Bytes -> Int -> Bool)
           -> Either String ProductionProgram -> Int
guardCount pat (Right prog) = sum
  [ length [i | i <- [0 .. length code - 1], pat cp code i]
  | (_, raw) <- prodClasses prog
  , Just (cp, codes) <- [decodeClass (map fromIntegral (BS.unpack raw))]
  , code <- codes ]
guardCount _ (Left _) = 0
hasStr :: String -> Either String ProductionProgram -> Bool
hasStr needle r = map (fromEnum) needle `isInfixOf` allBytes r
liftedGuards, whnfGuards :: Either String ProductionProgram -> Int
liftedGuards = guardCount liftedGuardAt
whnfGuards = guardCount whnfGuardAt
leftWith :: String -> Either String ProductionProgram -> Bool
leftWith needle (Left why) = needle `isInfixOf` why
leftWith _ (Right _) = False
oneFrame :: Either String ProductionProgram -> Bool
oneFrame r = guardCount liftedGuardAt r >= 1
  && not (hasStr ".caseR" r) && hasStr ".caseA" r

checks :: [(String, Bool)]
checks =
  [ ("R-one-frame-guarded-no-caseR", oneFrame (run regMod))
  , ("R-caseA-info-present", hasStr ".caseA" (run regMod))
  , ("+default-one-frame", oneFrame (run defMod))
  , ("+data-one-frame", oneFrame (run dataMod))
  , ("+chained-two-guards",
      guardCount liftedGuardAt (run chainMod) >= 2
        && not (hasStr ".caseR" (run chainMod)))
  , ("+lifted-binder-one-frame", oneFrame (run liftBinderMod))
  , ("-word-nested-scrutinee-refused",
      leftWith "word-valued nested scrutinee" (run wordMod))
  , ("-int-binder-keeps-caseR-whnf",
      hasStr ".caseR" (run intBinderMod)
        && whnfGuards (run intBinderMod) >= 1
        && liftedGuards (run intBinderMod) == 0)
  , ("-unlifted-ready-route-no-lifted-guard",
      hasStr "unliftedCase" (run unliftMod)
        && not (hasStr ".caseR" (run unliftMod))
        && liftedGuards (run unliftMod) == 0)
  , ("-raw-stack-closure-binds-raw",
      hasStr "stackClosureCase" (run rawMod)
        && not (hasStr ".caseR" (run rawMod))
        && not (hasStr ".caseA" (run rawMod))
        && liftedGuards (run rawMod) == 0)
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionLiftedReturnCheck ok=" ++ show (length checks))
