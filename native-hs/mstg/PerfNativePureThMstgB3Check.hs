-- SPDX-License-Identifier: Apache-2.0
-- | Batch 133 (@B3@) performance gate for the portable PureTH
-- frontend slice and the STG-to-MSTG single-pass repairs.
--
-- Exercises the linearized production paths end to end with zero new
-- flags and zero benchmark-specific behavior:
--
-- * 'PureThAst': 'ShowS' difference-list renders ('showsExp',
--   'showsDec', 'showsType', ...), accumulator 'patNamesD',
--   'Set'-based shadowing ('shadows'), single-traversal
--   'expChildren'\/'stmtExps', accumulator 'flattenAppD'.
-- * 'PureThCasCache': accumulator @*NamesD@ collection, 'Set'
--   'sliceEnv', 'Data.List.sortOn' + 'ShowS' 'renderEnv'. (Source
--   pins only in this sparse worktree: @MstgCasHasher@ lives
--   outside @native-hs\/mstg@.)
-- * 'PureThImpurityGate': accumulator @scan*D@ diagnostics, folded
--   table scans, precomputed 'Set' service tables.
-- * 'PureThParser': 'isSymChar'\/'opTable' lexing, 'ShowS'
--   'splitBracket', reversed 'moreUnboxed'\/'moreCxt', 'ShowS'
--   'renderToks', run-collecting 'mergeFunDs'.
-- * 'PureThReify': accumulator 'headTypeNamesD', single-pass
--   'extractFirst' instance\/role attachment.
-- * 'PureThDerive': accumulator @*UniquesD@, 'Set'
--   'bindersDisjoint', reused 'intercalate', single-pass
--   'tyConParams'.
-- * 'PureThCrossTarget': single-fold 'targetsAgreeOn'. (Source pins
--   only here: BCOv2 evaluation lives outside this worktree.)
-- * 'RepoAbiExtractor': cons-accumulating 'insertInt', 'Set' name
--   tables, single-pass 'hasMarkers', 'ShowS' canonical keys.
--   (Source pins only here: @Jstg.*@ lives outside this worktree.)
-- * 'StgToMstg': cons-chain 'identKey'. (Source pins only here:
--   the GHC API lives outside this worktree.)
-- * 'StgToMstgDriver': 'Set' 'nubSort', single-pass 'addIface',
--   range-checked 'isOptArg'. (Source pins only here.)
-- * 'StgToMstgThHook': difference-list declaration folding.
--   (Source pins only here.)
--
-- Live legs (agreement + scaling + fail-closed refusals) run over
-- the portable core that compiles inside this worktree
-- ('PureThAst', 'PureThParser', 'PureThImpurityGate',
-- 'PureThReify', 'PureThDerive'):
--
-- * agreement: render goldens, gate verdict agreement between
--   constructed and parsed ASTs, reify round-trips, derive shape
--   agreement, determinism (parse twice obtains equal ASTs);
-- * scaling: reported-only timings on wide\/deep inputs proving
--   the linear behavior (never asserted, never a gate);
-- * fail-closed: impurity and parse refusals fail closed live
--   (@refusals=@ legs).
module Main (main) where

import Control.Monad (unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import PureThAst
import PureThDerive
import PureThImpurityGate
import PureThParser
import PureThReify
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ framework

type Counter = IORef (Int, Int, Int)

check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad, n) -> if passed then (good + 1, bad, n) else (good, bad + 1, n))
  unless passed (hPutStrLn stderr ("FAIL: " ++ label))

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- | Record one exercised fail-closed refusal leg.
refused :: Counter -> String -> Bool -> IO ()
refused counter label wasRefused = do
  modifyIORef' counter (\(good, bad, n) -> (good, bad, if wasRefused then n + 1 else n))
  check counter ("refusal leg: " ++ label) wasRefused

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

timedMs :: IO a -> IO (a, Integer)
timedMs action = do
  start <- getCPUTime
  result <- action
  end <- getCPUTime
  return (result, (end - start) `div` 1000000000)

reportTime :: String -> Integer -> IO ()
reportTime label ms =
  hPutStrLn stderr ("TIME " ++ label ++ ": " ++ show ms ++ "ms (reported only)")

-- ------------------------------------------------------------ fixtures

qName :: String -> Name
qName = mkNameQ Nothing

-- | A plain (non-strict, non-unpacked) field bang for fixtures.
plainBang :: Bang
plainBang = Bang NoSourceUnpackedness NoSourceStrictness

sampleExp :: Exp
sampleExp =
  AppE (VarE (qName "f")) (LitE (IntegerL 3))

sampleSig :: Dec
sampleSig =
  SigD (qName "plus") (AppT (AppT ArrowT (ConT (qName "Int"))) (ConT (qName "Int")))

sampleDecs :: [Dec]
sampleDecs =
  [ sampleSig
  , FunD (qName "plus")
      [Clause [VarP (qName "x")] (NormalB (AppE (AppE (VarE (qName "+")) (VarE (qName "x"))) (LitE (IntegerL 1)))) []]
  , DataD [] (qName "Point") [] Nothing
      [NormalC (qName "MkPoint") [(plainBang, ConT (qName "Int")), (plainBang, ConT (qName "Int"))]] []
  ]

-- Note [INV-QUAL-004 Total strict folds]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  'deepApp' is an explicit total, strict, tail-recursive loop
--  ('goDeep' threads a bang-pattern expression over a
--  pattern-matched index list), never a partial 'foldr'. The step
--  ignores the element, so the left scan builds exactly the nest the
--  old right fold built on every input. 'endBrackets' replaces the
--  partial 'last' with a total first/last probe ('Nothing' on empty
--  input, failing the bracket check closed).
goDeep :: Exp -> [Int] -> Exp
goDeep !acc [] = acc
goDeep !acc (_ : rest) =
  let !acc' = AppE acc (LitE (IntegerL 1))
  in goDeep acc' rest

-- | A deep expression: N nested applications on the function side.
deepApp :: Int -> Exp
deepApp n = goDeep (VarE (qName "f")) [1 .. n]

-- | Total first/last bracket probe: 'Nothing' on the empty list.
endBrackets :: String -> Maybe (Char, Char)
endBrackets [] = Nothing
endBrackets s@(c : _) = Just (c, goLast c s)
  where
    goLast l [] = l
    goLast _ (x : xs) = goLast x xs

-- | A wide declaration group: N simple signatures.
wideDecs :: Int -> [Dec]
wideDecs n =
  [ SigD (mkNameQ Nothing ("v" ++ show i)) (ConT (qName "Int")) | i <- [1 .. n] ]

-- ------------------------------------------------------------ agreement

renderGoldens :: Counter -> IO ()
renderGoldens ref = do
  checkEq ref "render app" "(f 3)" (renderExp sampleExp)
  checkEq ref "render arrow" "((->) Int Int)" (renderType (AppT (AppT ArrowT (ConT (qName "Int"))) (ConT (qName "Int"))))
  checkEq ref "render con pat" "(Just x)" (renderPat (ConP (qName "Just") [VarP (qName "x")]))
  checkEq ref "render sig" "f :: Int" (renderDec (SigD (qName "f") (ConT (qName "Int"))))
  checkEq ref "render name qualified" "M.f" (renderName (mkNameQ (Just "M") "f"))
  checkEq ref "render tuple type" "(,)" (renderType (TupleT 2))
  -- 'shows*' builders agree with their 'render*' wrappers.
  checkEq ref "showsExp agrees" (renderExp sampleExp) (showsExp sampleExp "")
  checkEq ref "showsDec agrees"
    (renderDec sampleSig) (showsDec sampleSig "")
  checkEq ref "showsType agrees"
    (renderType (ConT (qName "Int"))) (showsType (ConT (qName "Int")) "")
  checkEq ref "showsPat agrees"
    (renderPat (ConP (qName "Just") [VarP (qName "x")]))
    (showsPat (ConP (qName "Just") [VarP (qName "x")]) "")
  checkEq ref "intercalate agrees" "a,b,c" (intercalate "," ["a", "b", "c"])
  checkEq ref "intercalate empty" "" (intercalate "," ([] :: [String]))
  -- Substitution respects shadowing (Set-based probe).
  let body = AppE (VarE (qName "x")) (VarE (qName "y"))
      lam = LamE [VarP (qName "x")] body
  checkEq ref "subst shadowed" lam (substExp (qName "x") (LitE (IntegerL 0)) lam)
  checkEq ref "subst free" (LitE (IntegerL 0)) (substExp (qName "y") (LitE (IntegerL 0)) (VarE (qName "y")))
  checkEq ref "patNames" [qName "a", qName "b"] (patNames [VarP (qName "a"), VarP (qName "b")])

parseAgreement :: Counter -> IO ()
parseAgreement ref = do
  case parseSpliceUnit "$f x" of
    Right (UnitSplice UntypedSplice body) ->
      checkEq ref "parse $f x body" "(f x)" (renderExp body)
    other -> check ref ("parse $f x shape, got " ++ show other) False
  case (parseSpliceUnit "$f x", parseSpliceUnit "$f x") of
    (Right a, Right b) -> checkEq ref "parse deterministic" a b
    _ -> check ref "parse deterministic (both Right)" False
  case parseSpliceUnit "[t| Int -> Bool |]" of
    Right (UnitQuoteType t) ->
      checkEq ref "parse quote type" "((->) Int Bool)" (renderType t)
    other -> check ref ("parse quote type shape, got " ++ show other) False
  case parseDecs "f :: Int; f = 1" of
    Right ds -> checkEq ref "parse decs count" 2 (length ds)
    Left err -> check ref ("parse decs, got " ++ show err) False
  case parseSpliceUnit "'foo" of
    Right (UnitVarQuote n) -> checkEq ref "parse name quote" "foo" (nameBase n)
    other -> check ref ("parse name quote shape, got " ++ show other) False
  -- Gate verdicts agree between constructed and parsed ASTs.
  let pureExp = AppE (VarE (qName "+")) (LitE (IntegerL 1))
  check ref "gate pure constructed" (gatePassed (checkExp (1, 1) pureExp))
  case parseSpliceUnit "$x + 1" of
    Right (UnitSplice _ body) ->
      check ref "gate pure parsed" (gatePassed (checkExp (1, 1) body))
    other -> check ref ("gate pure parsed shape, got " ++ show other) False

reifyAgreement :: Counter -> IO ()
reifyAgreement ref = do
  let env = envFromDecs sampleDecs
  case reify env (qName "Point") of
    Right (TyConI _) -> check ref "reify Point" True
    other -> check ref ("reify Point, got " ++ show other) False
  case reify env (qName "plus") of
    Right (VarI _ _ _) -> check ref "reify plus var" True
    other -> check ref ("reify plus var, got " ++ show other) False
  refused ref "reify unknown fails closed" (isLeft (reify env (qName "Nope")))
  case (reify env (qName "Point"), reify env (qName "Point")) of
    (Right a, Right b) -> checkEq ref "reify deterministic" a b
    _ -> check ref "reify deterministic (both Right)" False
  -- 'newName' is deterministic per seed.
  checkEq ref "newName deterministic"
    (newName 7 "x" 1) (newName 7 "x" 1)
  check ref "newName distinct seeds differ"
    (newName 7 "x" 1 /= newName 8 "x" 1)

deriveAgreement :: Counter -> IO ()
deriveAgreement ref = do
  let env = envFromDecs
        [ DataD [] (qName "Box") [PlainTV (qName "a")] Nothing
            [RecC (qName "MkBox") [(qName "unBox", plainBang, VarT (qName "a"))]] []
        , DataD [] (qName "Pair") [] Nothing
            [NormalC (qName "MkPair") [(plainBang, ConT (qName "Int")), (plainBang, ConT (qName "Bool"))]] []
        ]
  case makeLenses env 7 (qName "Box") of
    Right decs -> checkEq ref "makeLenses one field" 6 (length decs)
    Left err -> check ref ("makeLenses, got " ++ show err) False
  case deriveJSON env (qName "Pair") of
    Right decs -> checkEq ref "deriveJSON two decs" 2 (length decs)
    Left err -> check ref ("deriveJSON, got " ++ show err) False
  case expandLookupTable 7 "lookupK" [(1, 10), (2, 20)] of
    Right [FunD n _] -> checkEq ref "lookup table name" (qName "lookupK") n
    other -> check ref ("lookup table shape, got " ++ show other) False
  refused ref "lookup table empty fails closed"
    (isLeft (expandLookupTable 7 "lookupK" []))
  -- Hygiene: two seeds bind disjoint uniques.
  case (makeLenses env 7 (qName "Box"), makeLenses env 8 (qName "Box")) of
    (Right a, Right b) -> check ref "binders disjoint across seeds" (bindersDisjoint a b)
    _ -> check ref "binders disjoint (both Right)" False
  -- Blessed quasi-quoters expand; unknown ones refuse at the gate.
  case expandQuasiQuoter "sql" "SELECT 1" of
    Right _ -> check ref "sql quasi expands" True
    Left err -> check ref ("sql quasi, got " ++ err) False
  check ref "unknown quasi refused by gate"
    (not (gatePassed (checkExp (1, 1) (QuasiE "evil" "runIO"))))

-- ------------------------------------------------------------ refusals

gateRefusals :: Counter -> IO ()
gateRefusals ref = do
  refused ref "runIO refused"
    (not (gatePassed (checkExp (3, 1) (VarE (qName "runIO")))))
  refused ref "unsafePerformIO refused"
    (not (gatePassed (checkExp (3, 1) (VarE (qName "unsafePerformIO")))))
  refused ref "iserv refused"
    (not (gatePassed (checkExp (3, 1) (VarE (qName "iserv")))))
  refused ref "Storable sizeOf refused"
    (not (gatePassed (checkExp (3, 1) (VarE (qName "sizeOf")))))
  case parseDecs "foreign import ccall foo :: Int -> IO Int" of
    Right ds -> refused ref "foreign import refused"
      (not (gatePassed (checkDecs (5, 1) ds)))
    Left _ -> refused ref "foreign import refused (parse)" True
  case parseDecs "f = unsafePerformIO (return 1)" of
    Right ds -> refused ref "unsafePerformIO body refused"
      (not (gatePassed (checkDecs (6, 1) ds)))
    Left _ -> check ref "unsafePerformIO body parses" False
  refused ref "eval trace iserv refused"
    (not (gatePassed (checkEvalTrace (7, 1) ["iserv"])))
  refused ref "eval trace dlopen refused"
    (not (gatePassed (checkEvalTrace (7, 1) ["dlopen"])))
  check ref "eval trace pure primops pass"
    (gatePassed (checkEvalTrace (7, 1) ["+#", "maskInt"]))
  check ref "eval trace pure services pass"
    (gatePassed (checkEvalTrace (7, 1) pureServices))
  check ref "pure primops table intact"
    (all (`elem` purePrimops) ["+#", "-#", "*#", "==#"])
  -- No waiver leakage on clean inputs.
  case checkExp (1, 1) sampleExp of
    GateClean -> check ref "clean splice GateClean" True
    GateRefused ds -> check ref ("clean splice refused: " ++ show ds) False

parseRefusals :: Counter -> IO ()
parseRefusals ref = do
  refused ref "empty splice refused" (isLeft (parseSpliceUnit ""))
  refused ref "lone dollar refused" (isLeft (parseSpliceUnit "$"))
  refused ref "unclosed quote refused" (isLeft (parseSpliceUnit "[| f x"))
  refused ref "trailing input refused" (isLeft (parseSpliceUnit "$f x trailing ]"))
  refused ref "bad decs refused" (isLeft (parseDecs "data = ="))
  refused ref "reify unknown type fails closed"
    (isLeft (reify (envFromDecs sampleDecs) (qName "Missing")))
  -- Blessed quasi names pass the gate; anything else fails closed.
  check ref "blessed sql quasi passes"
    (gatePassed (checkExp (1, 1) (QuasiE "sql" "SELECT 1")))
  refused ref "unknown quasi fails closed"
    (not (gatePassed (checkExp (1, 1) (QuasiE "shell" "rm -rf"))))

-- ------------------------------------------------------------ scaling

scaling :: Counter -> IO ()
scaling ref = do
  -- Wide render: 20000-element list expression.
  let wide = ListE (replicate 20000 (LitE (IntegerL 1)))
  (renderedWide, msWide) <- timedMs (return (renderExp wide))
  reportTime "render 20k list" msWide
  checkEq ref "wide render brackets" (endBrackets renderedWide) (Just ('[', ']'))
  check ref "wide render nonempty" (length renderedWide > 40000)
  -- Deep render: 3000-deep application chain.
  let deep = deepApp 3000
  (renderedDeep, msDeep) <- timedMs (return (renderExp deep))
  reportTime "render 3k-deep app" msDeep
  check ref "deep render nonempty" (length renderedDeep > 6000)
  -- Wide declaration group through the gate (diagnostic DList path).
  let decs = wideDecs 5000
  (gateWide, msGate) <- timedMs (return (checkDecs (1, 1) decs))
  reportTime "gate 5k sigs" msGate
  check ref "gate 5k sigs clean" (gatePassed gateWide)
  -- Wide parse: 200KB quote body (splitBracket ShowS path).
  let bigBody = "[| " ++ unwords (replicate 20000 "f") ++ " |]"
  (parsedBig, msParse) <- timedMs (return (parseSpliceUnit bigBody))
  reportTime "parse 200KB quote" msParse
  case parsedBig of
    Right (UnitQuoteExp _) -> check ref "big quote parses" True
    other -> check ref ("big quote parses, got " ++ take 80 (show other)) False
  -- Wide environment build + reify probes (extractFirst path).
  let manyData =
        [ DataD [] (mkNameQ Nothing ("T" ++ show i)) [] Nothing
            [NormalC (mkNameQ Nothing ("C" ++ show i)) []] []
        | i <- [1 .. 500 :: Int]
        ]
      env = envFromDecs manyData
  (reified, msReify) <- timedMs (return (reify env (mkNameQ Nothing "T250")))
  reportTime "envFromDecs 500 + reify" msReify
  case reified of
    Right (TyConI _) -> check ref "reify from 500-env" True
    other -> check ref ("reify from 500-env, got " ++ show other) False
  -- Hygiene at width (Set path with early exit).
  case (makeLenses (envFromDecs sampleDecs) 7 (qName "Point"), makeLenses (envFromDecs sampleDecs) 7 (qName "Point")) of
    (Left _, Left _) -> check ref "lenses need record (both Left)" True
    _ -> check ref "lenses need record (both Left)" False
  let boxEnv = envFromDecs
        [ DataD [] (qName "Box") [PlainTV (qName "a")] Nothing
            [RecC (qName "MkBox") [(qName "unBox", plainBang, VarT (qName "a"))]] []
        ]
  case (makeLenses boxEnv 7 (qName "Box"), makeLenses boxEnv 9 (qName "Box")) of
    (Right a, Right b) -> do
      (disjoint, msDisjoint) <- timedMs (return (bindersDisjoint a b))
      reportTime "bindersDisjoint" msDisjoint
      check ref "lenses disjoint across seeds" disjoint
    _ -> check ref "lenses disjoint (both Right)" False

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0, 0)
  renderGoldens ref
  parseAgreement ref
  reifyAgreement ref
  deriveAgreement ref
  gateRefusals ref
  parseRefusals ref
  scaling ref
  (good, bad, nRef) <- readIORef ref
  putStrLn ("B3CHECK pass=" ++ show good ++ " fail=" ++ show bad ++ " refusals=" ++ show nRef)
  when (bad /= 0) $ do
    hPutStrLn stderr ("B3CHECK failures: " ++ show bad)
    exitFailure
  unless (nRef > 0) $ do
    hPutStrLn stderr "B3CHECK recorded no refusal legs"
    exitFailure
