-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Captured production scheduling regression over the admitted
-- scheduling @Main@ capture.
--
-- This check drives the REAL production entry point
-- ('produceEnvelopeNative') over the ORIGINAL captured @Main.jstg.json@
-- with the REAL document/source hashes: never invented request metadata
-- and never a synthetic miniature. The capture path is a required
-- argument, so there is no fake acceptance from mini cases.
--
-- Current status (post-fix): the production envelope ACCEPTS the capture.
-- The intended mechanism is pinned below: the general reentrant-@AstCase@
-- clause of 'caseShape' refuses the three-formal @child1@ spine on its
-- arity guard, so evaluation falls through to the @_ -> schedSeqShape@
-- alternative, which accepts @child1@. The trailing production gate
-- therefore asserts @Right@ with the admitted hashes. No runtime PASS is
-- claimed anywhere in this file.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, nub, sort)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod
  , InfoKind (..)
  , MethodInfo (..)
  , SpineMethodScope (..)
  , fmBinding
  , fmCode
  , fmDescriptor
  , fmInfos
  , fmMaxLocals
  , fmName
  , fmOwner
  , incomingSlot
  )
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleEnvelope (Envelope (..), encodeEnvelope, produceEnvelopeNative, refusalMessage)
import ModuleProduce
  ( assembleConstructors
  , assembleImports
  , assembleLiterals
  , assembleStatics
  , refImportSites
  , refValueStatics
  , skeletonPlacement
  , topBindings
  )
import ModuleRaiseTail (raiseTailShape)
import ModuleRefCaseLower
  ( caseGlobalRefs
  , caseMethodInfos
  , casePrivateInfos
  , caseResumeLayout
  , caseShape
  , caseSpineScopes
  , lowerRefCaseMethods
  )
import ModuleRequest (CaseResume (..), ModuleBinding (..), ModuleRequest (..), RefBodyAlt (..))
import ModuleSchedSeq
  ( SchedScrut (..)
  , SchedSite (..)
  , SchedTail (..)
  , schedSeqLayout
  , schedSeqRefs
  , schedSeqShape
  , schedSeqSites
  , schedSeqTail
  )
import StaticImportSource (sourceStaticImports, staticImportRows)
import System.Environment (getArgs)

-- | Admitted capture hashes: document SHA256 of @Main.jstg.json@ and
-- Haskell source SHA256 of the scheduling fixture.
capturedDocHash :: String
capturedDocHash = "d2fb105264434ef3252d049b61977eda4969f9e4a79c626db1d242ec909ebbce"

capturedSrcHash :: String
capturedSrcHash = "d999d42779ced194011265eeb89af07b65811714e78fb9bd8f0f28af0755e7a1"

-- | Admitted capture location (usage text only; the actual path travels
-- as the required argument).
admittedCapture :: FilePath
admittedCapture = "/private/tmp/jvm-ghc-0029-admitted/shell-tmp/production-scheduling-frontend-capture-1/jstg/Main.jstg.json"

-- | Scheduling fixture source: read for IO preservation only, never edited.
fixtureSourcePath :: FilePath
fixtureSourcePath = "tests/e2e/fixtures/source-to-jar-demo/scheduling/Main.hs"

child1Identity, main1Identity, mainIdentity, main2Identity :: LM.Identity
child1Identity = LM.Identity "binding" "main" "Main" "child1" "v" Nothing Nothing
main1Identity = LM.Identity "binding" "main" "Main" "main1" "v" Nothing Nothing
mainIdentity = LM.Identity "binding" "main" "Main" "main" "v" Nothing Nothing
main2Identity = LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing

hPutStrIdentity, stdoutIdentity, child2Identity, trueIdentity, unitIdentity :: LM.Identity
hPutStrIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing
stdoutIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing
child2Identity = LM.Identity "binding" "main" "Main" "child2" "v" Nothing Nothing
trueIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing
unitIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Tuple" "()" "v" Nothing Nothing

main :: IO ()
main = do
  argv <- getArgs
  capturePath <- case argv of
    [path] -> pure path
    _ -> fail ("usage: ModuleSchedulingCapturedCheck <captured-scheduling-Main.jstg.json> (admitted capture: "
      ++ admittedCapture ++ ")")
  checkCaptured capturePath

-- | The scheduling fixture keeps its exact IO program: every print
-- boundary stays MVar-gated with the four markers in order. This check
-- reads the fixture only; the file itself is never edited here.
checkFixtureIo :: IO ()
checkFixtureIo = do
  text <- readFile fixtureSourcePath
  mapM_ (assertMarker text)
    [ "module Main"
    , "putStrLn \"sched:start\""
    , "putStrLn \"sched:child\""
    , "putStrLn \"sched:parent\""
    , "putStrLn \"sched:done\""
    , "forkIO (child printed done)"
    , "newEmptyMVar"
    , "takeMVar printed"
    , "takeMVar done"
    , "putMVar printed ()"
    , "putMVar done ()"
    ]
  putStrLn "scheduling-captured: fixture Main.hs IO markers preserved"
  where
    assertMarker text marker =
      assert ("fixture preserves " ++ show marker) (marker `isInfixOf` text)

-- | A source local: no unit and no module, so it can never masquerade
-- as a global callee.
isLocal :: AstIdent -> Bool
isLocal v = identUnit v == Nothing && identModule v == Nothing

-- | Full binding identity for globals; mirrors the spine @schedKey@
-- rule so diagnostics agree with admission by construction.
globalKey :: AstIdent -> Maybe LM.Identity
globalKey (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n)
  , maybe True (\x -> x >= 0 && x <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
globalKey _ = Nothing

-- | The unique single-bind source row for a global identity.
sourceRow :: AstDoc -> LM.Identity -> Maybe (AstBinder, AstRhs)
sourceRow doc ident = case
  [ (b, rhs)
  | AstBindGroup _ binds <- astItems doc
  , length binds == 1
  , AstBind b rhs <- binds
  , globalKey (binderIdent b) == Just ident
  ] of
  [(b, rhs)] -> Just (b, rhs)
  _ -> Nothing

-- | The validated closure parts of a source binding: update tag,
-- formals, result representations and body.
findClosure :: AstDoc -> LM.Identity -> Either String (String, [AstBinder], Maybe [AstRep], AstExpr)
findClosure doc ident = case sourceRow doc ident of
  Just (_, AstClosure { closureUpdate = u, closureArgs = args, closureBody = bd, closureTypeReps = reps }) ->
    Right (u, args, reps, bd)
  Just _ -> Left ("captured binding is not a source closure: " ++ LM.prettyIdentity ident)
  Nothing -> Left ("captured binding is missing or ambiguous: " ++ LM.prettyIdentity ident)

-- | Captured source diagnostic selector: every binder in a closure
-- scope (case binders, alternative binders and sat-let action binders,
-- recursively). Capture planning must never re-derive this scope.
bodyBinders :: AstExpr -> [AstIdent]
bodyBinders e = case e of
  AstCase scrut b _ alts ->
    bodyBinders scrut ++ [binderIdent b]
      ++ concat [map binderIdent bs ++ bodyBinders r | AstAlt _ bs r <- alts]
  AstLet _ binds body ->
    concatMap bindScope binds ++ bodyBinders body
  AstLetNoEscape _ binds body ->
    concatMap bindScope binds ++ bodyBinders body
  AstTick _ inner -> bodyBinders inner
  _ -> []
  where
    bindScope (AstBind b rhs) = binderIdent b : rhsBinders rhs
    rhsBinders rhs = case rhs of
      AstClosure { closureBody = bd } -> bodyBinders bd
      _ -> []

-- | The lexical scope of a captured binding: formals plus 'bodyBinders'.
capturedScope :: AstDoc -> LM.Identity -> Either String [AstIdent]
capturedScope doc ident = do
  (_, formals, _, body) <- findClosure doc ident
  pure (nub (map binderIdent formals ++ bodyBinders body))

-- | Captured source diagnostic selector: same-spelling local groups
-- with ordinal-distinct members (for example the @eta^0@/@eta^1@
-- formals of the @child@ wrapper). Private action rows are keyed by
-- exact local identity, so ordinal-distinct spell-alikes must never
-- merge.
ordinalDistinctGroups :: AstDoc -> [(String, [Integer])]
ordinalDistinctGroups doc =
  [(name, sort (nub (ordsOf name))) | name <- names, length (nub (ordsOf name)) > 1]
  where
    locals = filter isLocal allBinders
    allBinders = concat
      [ binderIdent b : bindersOf rhs
      | AstBindGroup _ binds <- astItems doc
      , AstBind b rhs <- binds
      ]
    bindersOf rhs = case rhs of
      AstClosure { closureArgs = args, closureBody = bd } ->
        map binderIdent args ++ bodyBinders bd
      _ -> []
    names = nub (map identName locals)
    ordsOf name = [o | v <- locals, identName v == name, Just o <- [identOrdinal v]]

-- | Use-site idents across a body, mirroring the 'caseGlobalRefs'
-- traversal (ticks included: a use the collector misses is a use the
-- statics derivation misses).
bodyUseIdents :: AstExpr -> [AstIdent]
bodyUseIdents e = case e of
  AstApp f args -> f : [v | AstVar v <- args]
  AstCon _ args _ -> [v | AstVar v <- args]
  AstOp _ args _ _ -> [v | AstVar v <- args]
  AstCase scrut _ _ alts -> bodyUseIdents scrut ++ concat [bodyUseIdents r | AstAlt _ _ r <- alts]
  AstLet _ binds body -> concatMap bindUses binds ++ bodyUseIdents body
  AstLetNoEscape _ binds body -> concatMap bindUses binds ++ bodyUseIdents body
  AstTick _ inner -> bodyUseIdents inner
  _ -> []
  where
    bindUses (AstBind _ rhs) = case rhs of
      AstClosure { closureBody = bd } -> bodyUseIdents bd
      _ -> []

-- | The document binding inventory in source order.
docInventory :: AstDoc -> [LM.Identity]
docInventory doc =
  [ ident
  | AstBindGroup _ binds <- astItems doc
  , AstBind b _ <- binds
  , Just ident <- [globalKey (binderIdent b)]
  ]

-- | The source-derived body alternative for a captured spine binding:
-- placement facts re-derived from the document, mirroring the
-- lowerer's own entry-metadata contract (reentrant closures are
-- @Function@, erased formals spell @"void"@).
buildCapturedAlt :: AstDoc -> LM.Identity -> Integer -> [(Int, Int, Int)] -> Either String RefBodyAlt
buildCapturedAlt doc ident base layout = do
  (update, formals, reps, body) <- findClosure doc ident
  unless (update == "reentrant") (Left ("captured spine entry is not reentrant: " ++ LM.prettyIdentity ident))
  pure RefCaseBodyAlt
    { rbaIdent = ident
    , rbaLabel = base
    , rbaKind = Function
    , rbaArity = length formals
    , rbaInfoIndex = fromInteger base
    , rbaRefs = caseGlobalRefs body
    , rbaCaptures = []
    , rbaArgSpells = [case binderReps b of [] -> "void"; _ -> "lifted" | b <- formals]
    , rbaResultReps = map repSpelling (maybe [] id reps)
    , rbaResumes =
        [CaseResume label incoming saved | (label, (incoming, saved, _)) <- zip [base + 1 ..] layout]
    }

-- | The @caf@ static lifecycle, mirroring the spine loader's own
-- source rule (updatable @caf@ closure with no free variables).
cafLifecycle :: AstRhs -> Maybe String
cafLifecycle rhs = case rhs of
  AstClosure { closureUpdate = u, closureCcs = c, closureFree = f, closureArgs = a, closureDeadEnd = d }
    | u == "updatable", c == "caf", null f, null a, d == Nothing -> Just "caf"
  _ -> Nothing

-- | One statics row plus its binding row (when the use site has no
-- unique lifted external declaration), mirroring the spine loader's
-- lifecycle rules exactly: a use the loader accepts must find its
-- slot and kind here, and a kind the loader rejects fails loudly
-- instead of emitting a forged row.
staticRowFor :: AstDoc -> [AstIdent] -> LM.Identity -> Either String (Maybe ModuleBinding, LM.StaticEntry)
staticRowFor doc uses k = do
  v <- case [w | w <- uses, globalKey w == Just k] of
    (first : _) -> Right first
    [] -> Left ("captured ref has no use site: " ++ LM.prettyIdentity k)
  let declared = case [() | AstExternal i _ _ _ (Just [AstRep "lifted"]) dead <- astExternals doc, i == v, dead /= Just True] of
        [_] -> True
        _ -> False
  kind <- case sourceRow doc k of
    Just (_, rhs) | Just caf <- cafLifecycle rhs -> Right caf
    Just (_, AstClosure{}) -> Left ("captured global source value has no supported static lifecycle: " ++
      LM.prettyIdentity k)
    Just (_, AstConRhs _ _ _ _) -> Right "static"
    Nothing -> case [(arity, lf) | AstExternal i arity lf _ (Just [AstRep "lifted"]) dead <- astExternals doc,
        i == v, dead /= Just True, identOrdinal i == Nothing] of
      [(0, "thunk")] -> Right "caf"
      [(0, "constructor")] -> Right "static"
      [(0, "con-worker")] -> Right "static"
      [_] -> Right "closure"
      _ -> Left ("captured global static lacks unique lifted external proof: " ++ LM.prettyIdentity k)
  let binding
        | declared = Nothing
        | otherwise = Just ModuleBinding
            { mbId = k
            , mbKind = if kind == "caf" then LM.KindCaf else LM.KindStatic
            , mbLabel = Nothing
            , mbArity = Nothing
            , mbArgReps = Nothing
            , mbResultReps = Nothing
            , mbBytes = Nothing
            , mbRefusal = Nothing
            , mbRefs = []
            , mbBody = Nothing
            , mbInfo = Nothing
            }
  Right (binding, LM.StaticEntry k kind)

-- | The lowering request for a captured spine binding: real hashes,
-- membership rows for sibling values, and the SAME actual production
-- module tables the envelope was assembled with. Child-only statics
-- shift every static slot and an empty import table drops import slots,
-- so lowered code can never equal the envelope without the full
-- ordered tables. The tables come from the production assemblers,
-- never invented rows; bindings stay the captured sibling rows.
buildCapturedRequest :: AstDoc -> LM.Identity -> Either String ModuleRequest
buildCapturedRequest doc ident = do
  (_, _, _, body) <- findClosure doc ident
  let refs = caseGlobalRefs body
      uses = bodyUseIdents body
  rows <- mapM (staticRowFor doc uses) refs
  tops <- topBindings doc
  ctors <- assembleConstructors doc
  (_, skels, _, extDecl) <- skeletonPlacement tops doc
  refCalls <- refImportSites doc tops extDecl
  imports <- assembleImports doc extDecl skels refCalls
  staticImports <- sourceStaticImports doc
  (statics, staticDefs) <- assembleStatics doc tops imports ctors
  refValues <- refValueStatics doc tops
  let refVals = refValues ++ [row | row <- staticImportRows staticImports, row `notElem` refValues]
      staticsPlus = statics ++ refVals
  lits <- assembleLiterals tops
  pure ModuleRequest
    { mrUnit = astUnit doc
    , mrModule = astModule doc
    , mrDocHash = capturedDocHash
    , mrSrcHash = capturedSrcHash
    , mrBlockEntries = []
    , mrProgramEntry = Nothing
    , mrImports = imports
    , mrStatics = staticsPlus
    , mrStaticDefs = staticDefs
    , mrConstructors = ctors
    , mrLiterals = lits
    , mrBindings = [b | Just b <- map fst rows]
    , mrInventory = []
    , mrRefusedBindings = []
    , mrRefusedRefs = []
    , mrBodyAlts = []
    }

checkCaptured :: FilePath -> IO ()
checkCaptured capturePath = do
  raw <- readFile capturePath
  value <- right "captured scheduling JSON" (parseJson raw)
  doc <- right "captured scheduling JSTG" (readAstDoc value)
  checkFixtureIo
  childSites <- right "captured child1 sites" (schedSeqSites doc child1Identity)
  assert "captured child1 has five sites" (length childSites == 5)
  childLayout <- right "captured child1 layout" (schedSeqLayout doc child1Identity)
  assert "captured child1 layout matches the admitted shape"
    (childLayout == [(1, 2, 0), (1, 1, 0), (0, 1, 0), (1, 0, 0), (0, 0, 0)])
  childTail <- right "captured child1 tail" (schedSeqTail doc child1Identity)
  assert "captured child1 closes by void return" (childTail == TailCon)
  childRefs <- right "captured child1 refs" (schedSeqRefs doc child1Identity)
  assert "captured child1 refs cover the print call and worker globals"
    (length childRefs == 5
      && all (`elem` childRefs)
        [hPutStrIdentity, stdoutIdentity, child2Identity, trueIdentity, unitIdentity])
  mainSites <- right "captured main1 sites" (schedSeqSites doc main1Identity)
  assert "captured main1 has eight parent sites" (length mainSites == 8)
  assert "captured main1 binds its fork action by sat let"
    (any (\site -> case schedScrut site of ScrutLetSat{} -> True; _ -> False) mainSites)
  mainTail <- right "captured main1 tail" (schedSeqTail doc main1Identity)
  assert "captured main1 closes by tail call"
    (case mainTail of TailCall{} -> True; _ -> False)
  assert "captured wrappers stay outside the spine family"
    (not (schedSeqShape doc mainIdentity))
  putStrLn "scheduling-captured: captured AST spine and liveness passed"
  (update, formals, _, body) <- right "captured child1 source closure" (findClosure doc child1Identity)
  assert "captured child1 entry is reentrant" (update == "reentrant")
  assert "captured child1 takes three formals" (length formals == 3)
  assert "captured child1 body opens a case"
    (case body of AstCase{} -> True; _ -> False)
  assert "scheduling spine admits captured child1" (schedSeqShape doc child1Identity)
  assert "general case probe admits captured child1 via the spine fallthrough"
    (caseShape doc child1Identity)
  putStrLn "scheduling-captured: post-fix mechanism pinned (caseShape True via schedSeqShape fallthrough)"
  scope <- right "captured child1 scope" (capturedScope doc child1Identity)
  assert "captured child1 scope binds printed, done and void"
    (all (`elem` map identName scope) ["printed", "done", "void"])
  assert "captured child1 scope is all source locals" (all isLocal scope)
  let groups = ordinalDistinctGroups doc
  assert "captured source distinguishes same-spelling ordinals" (not (null groups))
  assert "captured child wrapper keeps eta^0 and eta^1 distinct" (("eta", [0, 1]) `elem` groups)
  putStrLn "scheduling-captured: scope and ordinal-distinct selectors passed"
  let inventory = docInventory doc
  assert "captured source inventory is unique" (nub inventory == inventory)
  assert "captured source inventory covers the scheduling bindings"
    (all (`elem` inventory) [child1Identity, child2Identity, main1Identity, main2Identity])
  infos <- right "captured child1 method infos" (caseMethodInfos doc child1Identity)
  layout <- right "captured child1 resume layout" (caseResumeLayout doc child1Identity)
  assert "captured child1 resume layout matches the spine layout" (layout == childLayout)
  privs <- right "captured child1 private infos" (casePrivateInfos doc child1Identity)
  entry <- case infos of
    (first : _) -> pure first
    [] -> fail "captured child1 has no entry info"
  let base = toInteger (miIndex entry)
      n = length layout
  assert "captured child1 entry names its source label"
    (miName entry == "b" ++ show base && miKind entry == Function)
  assert "captured child1 infos split into entry, resumes and privates"
    (length infos == 1 + n + length privs && drop (1 + n) infos == privs)
  assert "captured child1 resume labels follow the entry label"
    (map (toInteger . miIndex) (take n (drop 1 infos)) == [base + 1 .. base + toInteger n])
  assert "captured child1 private labels continue the resume labels"
    (map (toInteger . miIndex) privs
      == [base + toInteger n + 1 .. base + toInteger n + toInteger (length privs)])
  assert "captured child1 info declarations are unique"
    (nub (map miIndex infos) == map miIndex infos)
  alt <- right "captured child1 body alternative" (buildCapturedAlt doc child1Identity base layout)
  req <- right "captured child1 lowering request" (buildCapturedRequest doc child1Identity)
  lowered <- right "captured child1 lowering" (lowerRefCaseMethods doc req alt)
  assert "captured child1 lowers to entry plus resumes"
    (map fmName lowered == ["b" ++ show i | i <- [base .. base + toInteger n]])
  assert "captured child1 emitted infos match the source infos"
    (concatMap fmInfos lowered == infos)
  assert "captured child1 emitted declarations are unique"
    (let decls = [(fmOwner m, miIndex info) | m <- lowered, info <- fmInfos m]
     in nub decls == decls)
  putStrLn "scheduling-captured: source inventory/entry/private/resumeInfo placement and emission passed"
  env <- right "captured production envelope (intended post-fix Right)" (mapLeft refusalMessage
    (produceEnvelopeNative capturedDocHash capturedSrcHash value doc))
  assert "captured envelope carries the admitted hashes"
    (envDocHash env == capturedDocHash && envSrcHash env == capturedSrcHash)
  assert "captured envelope entry declares Main" (envEntryModule env == "Main")
  assert "captured envelope covers the child1 entry and resumes"
    (all (`elem` map fmName (envMethods env)) ["b" ++ show i | i <- [base .. base + toInteger n]])
  checkCapturedSpineScopes doc env child1Identity n
  checkActualEnvelopeMethods doc env lowered base n
  putStrLn "ModuleSchedulingCapturedCheck: captured production envelope accepted"

-- | Actual-method regression over the REAL production envelope,
-- through the stable 'FinishedMethod' API only ('fmName',
-- 'fmOwner', 'fmBinding', 'fmInfos', 'fmDescriptor',
-- 'fmMaxLocals', 'fmCode'): the envelope's actual
-- child1 entry-plus-resume methods agree with the lowered
-- methods in name, owner, binding, info records, descriptors,
-- maxLocals and full op streams, and every
-- actual envelope method keeps a unique name and a unique
-- (binding, info-index) declaration.
checkActualEnvelopeMethods :: AstDoc -> Envelope -> [FinishedMethod] -> Integer -> Int -> IO ()
checkActualEnvelopeMethods _ env lowered base n = do
  let wantNames = ["b" ++ show i | i <- [base .. base + toInteger n]]
      actual = [m | m <- envMethods env, fmName m `elem` wantNames]
  assert "actual envelope child1 methods match lowered names"
    (map fmName actual == map fmName lowered)
  assert "actual envelope child1 methods match lowered owners"
    (map fmOwner actual == map fmOwner lowered)
  assert "actual envelope child1 methods match lowered bindings"
    (map fmBinding actual == map fmBinding lowered)
  assert "actual envelope child1 methods match lowered infos"
    (concatMap fmInfos actual == concatMap fmInfos lowered)
  assert "actual envelope child1 methods match lowered descriptors"
    (map fmDescriptor actual == map fmDescriptor lowered)
  assert "actual envelope child1 methods match lowered maxLocals"
    (map fmMaxLocals actual == map fmMaxLocals lowered)
  assert "actual envelope child1 methods match lowered code"
    (map fmCode actual == map fmCode lowered)
  let names = map fmName (envMethods env)
  assert "actual envelope method names are unique" (nub names == names)
  let decls = [(fmBinding m, miIndex info) | m <- envMethods env, info <- fmInfos m]
  assert "actual envelope method declarations are unique" (nub decls == decls)

-- | Intended post-fix scope contract over the ACTUAL capture, checked
-- through the REAL production envelope ('produceEnvelopeNative').
-- The historical bug refused the capture; this check asserts the fixed
-- behavior: a @Right@ envelope whose @spine_scopes@ encoding carries
-- source-bound scopes with the admitted payload geometry, unique
-- entry/private/resume placement and unique info indices.
checkCapturedSpineScopes :: AstDoc -> Envelope -> LM.Identity -> Int -> IO ()
checkCapturedSpineScopes doc env childIdent childResumes = do
  childScopes <- right "captured child1 spine scopes" (caseSpineScopes doc childIdent)
  assert "captured child1 scopes cover its resumes" (length childScopes == childResumes)
  mainScopes <- right "captured main1 spine scopes" (caseSpineScopes doc main1Identity)
  mainLayout <- right "captured main1 spine layout" (schedSeqLayout doc main1Identity)
  assert "captured main1 scopes cover its resumes" (length mainScopes == length mainLayout)
  let envScopes = envSpineScopes env
  assert "captured envelope carries spine scopes" (not (null envScopes))
  assert "captured child1 scopes ride the envelope" (all (`elem` envScopes) childScopes)
  assert "captured main1 scopes ride the envelope" (all (`elem` envScopes) mainScopes)
  -- Admitted payload geometry from the actual captured probe
  -- (b14 locals [6]; b15/b17/b20 [6,8]; b18 incoming0 [8]; b21/b22 [8]):
  -- pop-order-insensitive so the assertion pins the source slot sets,
  -- not an incidental vector order.
  mapM_ (assertScopeGeometry envScopes)
    [ ("b14", [6], 1, 1, 1)
    , ("b15", [6, 8], 2, 1, 1)
    , ("b17", [6, 8], 2, 1, 0)
    , ("b18", [8], 1, 0, 0)
    , ("b20", [6, 8], 2, 1, 0)
    , ("b21", [8], 1, 1, 0)
    , ("b22", [8], 1, 1, 0)
    ]
  -- No duplicate/ambiguous scope keys: (full owner, exact info) is unique
  -- even across differing payload vectors.
  let scopeKeys = [(smsOwner scope, smsInfo scope) | scope <- envScopes]
  assert "captured envelope scope keys are unique" (nub scopeKeys == scopeKeys)
  -- Every scope info agrees with its placed method info and saved counts.
  mapM_ assertScopeInfoAgreement envScopes
  -- Entry/private/resume placement uniqueness across the envelope.
  let methodNames = map fmName (envMethods env)
  assert "captured envelope method names are unique" (nub methodNames == methodNames)
  let allInfos = concatMap fmInfos (envMethods env)
  assert "captured envelope info indices are unique" (nub (map miIndex allInfos) == map miIndex allInfos)
  let decls = [(fmBinding m, miIndex info) | m <- envMethods env, info <- fmInfos m]
  assert "captured envelope method declarations are unique" (nub decls == decls)
  -- The wire encoding carries the scopes under @spine_scopes@.
  assert "captured envelope wire carries spine_scopes"
    ("spine_scopes" `isInfixOf` encodeEnvelope env)
  -- The scheduling spine bindings are not terminal raise workers; this
  -- read-only selector needs no 'ModuleRaiseTail' changes.
  mapM_ (\ident -> assert ("captured scheduling binding is not a raise tail: " ++ LM.prettyIdentity ident)
    (not (raiseTailShape doc ident)))
    [child1Identity, child2Identity, main1Identity, main2Identity, mainIdentity]
  putStrLn "scheduling-captured: envelope spine scopes, placement and wire presence passed"
  where
    assertScopeGeometry scopes (name, saved, savedR, physicalR, liveCount) =
      case [scope | scope <- scopes, miName (smsInfo scope) == name] of
        [scope] -> do
          assert ("captured scope " ++ name ++ " payload geometry")
            (sort (smsSavedLocals scope) == sort saved
              && smsSavedR scope == savedR
              && miSavedR (smsInfo scope) == savedR
              && miSavedW (smsInfo scope) == 0
              && miIncomingR (smsInfo scope) == physicalR
              && length (smsIncoming scope) == liveCount
              && (liveCount == 0 || physicalR > 0)
              && (physicalR /= 0 || liveCount == 0)
              && all (`elem` smsLiveLocals scope) (smsSavedLocals scope ++ map incomingSlot (smsIncoming scope)))
          assert ("captured scope " ++ name ++ " is live") (not (null (smsLiveLocals scope)))
        _ -> fail ("captured scope is missing or ambiguous in the envelope: " ++ name)
    assertScopeInfoAgreement scope = do
      assert ("captured scope info agrees with its saved lanes: " ++ miName (smsInfo scope))
        (smsSavedR scope == length (smsSavedLocals scope)
          && miSavedR (smsInfo scope) == smsSavedR scope
          && miSavedW (smsInfo scope) == 0)
      assert ("captured scope incoming agrees with its placed info: " ++ miName (smsInfo scope))
        (if miIncomingR (smsInfo scope) == 0
          then null (smsIncoming scope)
          else length (smsIncoming scope) <= 2)

mapLeft :: (e -> f) -> Either e a -> Either f a
mapLeft f = either (Left . f) Right

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
