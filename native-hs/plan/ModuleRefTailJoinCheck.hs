-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the coordinator-owned REF-tail assembly join:
-- static-kind mapping, refusal taxonomy, narrow engagement and live
-- lowering through real fixture documents. Positive bodies, bank
-- shapes and worker refusal strings stay owned by
-- 'ModuleRefTailLowerCheck'; this check pins only the join's own
-- derivation (request tables to context, placement infos to
-- declarations, verdict classification) against the same fixtures.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  , fmBinding
  , fmCode
  , fmDescriptor
  , fmName
  , fmOwner
  )
import Jstg.Ast
  ( AstBind (AstBind)
  , AstBinder (AstBinder)
  , AstDoc (..)
  , AstExpr (AstApp)
  , AstExternal (..)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup)
  , AstRep (..)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
  , identName
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleRefTailJoin
  ( RefBodyShape (..)
  , RefJoinRefusal (..)
  , agreeStaticKinds
  , classifyRefJoin
  , refBodyShape
  , refBuildContext
  , refDeclFor
  , refEngage
  , refTailAttempt
  , staticKindFor
  )
import ModuleRefTailLower
  ( RefInfoDecl (..)
  , RefStaticKind (..)
  , checkRefTailJoin
  )
import System.Environment (getArgs)

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

main :: IO ()
main = do
  argv <- getArgs
  let (helloPath, synthPath, importPath) = case argv of
        (a : b : c : _) -> (a, b, c)
        (a : b : _) -> (a, b, "tests/e2e/fixtures-finished-method/ref-tail-import.jstg.json")
        (a : _) -> (a, "tests/e2e/fixtures-finished-method/ref-tail-synth.jstg.json", "tests/e2e/fixtures-finished-method/ref-tail-import.jstg.json")
        _ -> ( "tests/e2e/fixtures-finished-method/hello-main.jstg.json"
             , "tests/e2e/fixtures-finished-method/ref-tail-synth.jstg.json"
             , "tests/e2e/fixtures-finished-method/ref-tail-import.jstg.json"
             )
  hello <- loadDoc "hello fixture refused" helloPath
  synth <- loadDoc "synth fixture refused" synthPath
  importDoc <- loadDoc "import fixture refused" importPath
  kindMapping
  taxonomyPins
  engagement hello
  contradiction hello
  positive synth
  importPositive importDoc
  importedValueProofControls importDoc
  importNegative importDoc
  calleeEscape synth
  ordTopEngages
  putStrLn "ModuleRefTailJoinCheck: focused checks passed"

-- | Runtime imports cannot stand in for value provenance. The source
-- declaration alone proves a static CAF, and malformed roles still refuse
-- even when a forged arity-zero Info-import row claims the identity.
importedValueProofControls :: AstDoc -> IO ()
importedValueProofControls doc = do
  let key = extImpIdent "extThunkVal"
      rows = [LM.StaticEntry key "caf"]
      forgedImports = [LM.Import key 0 [] (Just ["lifted"])]
      matches (AstExternal ident _ _ _ _ _) = ident == externalIdentity
      externalIdentity = case [ident | AstExternal ident _ _ _ _ _ <- astExternals doc,
                                      identName ident == "extThunkVal"] of
        [ident] -> ident
        _ -> error "value-proof fixture lacks a unique extThunkVal"
      changed arity lf reps deadEnd = doc { astExternals =
        [if matches ext then AstExternal ident arity lf details reps deadEnd else ext
        | ext@(AstExternal ident _ _ details _ _) <- astExternals doc] }
      refuses candidate = case agreeStaticKinds candidate forgedImports rows of
        Left RefJoinContradiction{} -> True
        _ -> False
  assert "source-declared CAF needs no runtime Info import"
    (agreeStaticKinds doc [] rows == Right ())
  mapM_ (\(label, candidate) -> assert label (refuses candidate))
    [ ("function declaration cannot prove a CAF", changed 0 "function" (Just [AstRep "lifted"]) Nothing)
    , ("positive arity cannot prove a CAF", changed 1 "thunk" (Just [AstRep "lifted"]) Nothing)
    , ("wrong result representation cannot prove a CAF", changed 0 "thunk" (Just [AstRep "addr"]) Nothing)
    , ("missing representation cannot prove a CAF", changed 0 "thunk" Nothing Nothing)
    , ("dead-end declaration cannot prove a CAF", changed 0 "thunk" (Just [AstRep "lifted"]) (Just True))
    , ("missing declaration cannot be replaced by an Info import", doc { astExternals = filter (not . matches) (astExternals doc) })
    , ("duplicate declarations cannot prove a CAF", doc { astExternals = astExternals doc ++ filter matches (astExternals doc) })
    ]

loadDoc :: String -> FilePath -> IO AstDoc
loadDoc label path = do
  text <- readFile path
  case parseJson text >>= readAstDoc of
    Left why -> ioError (userError (label ++ ": " ++ why))
    Right doc -> pure doc

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

-- | The producer static-kind rows map to the authoritative lane
-- kinds; any other reported kind rides along quoted, never admitted.
kindMapping :: IO ()
kindMapping = do
  assert "addr maps to address bytes" (staticKindFor "addr" == RefAddressBytes)
  assert "caf maps to the CAF cell" (staticKindFor "caf" == RefCafCell)
  assert "static maps to the constructor value" (staticKindFor "static" == RefConValue)
  assert "unknown kinds ride along quoted"
    (staticKindFor "constructor" == RefOtherStatic "constructor")
  assert "binding rows are not value kinds"
    (staticKindFor "binding" == RefOtherStatic "binding")

-- | The taxonomy pins the exact worker messages each class covers.
-- Contradiction markers quote context, declaration and agreement
-- refusals the derivation owns; every other helper refusal names a
-- shape outside the lane.
taxonomyPins :: IO ()
taxonomyPins = do
  mapM_ (assertContradiction . RefJoinContradiction)
    [ "ref tail caller declaration disagrees with AST arity: 1 declared but 0 formal(s)"
    , "ref tail placement declares an identity more than once"
    , "ref tail tables carry the erased void# in imports"
    , "ref tail static kinds duplicate an identity"
    , "ref tail placement label is not b<label>: b-1"
    , "ref tail info index is negative: -1"
    , "ref tail caller has no declared info: binding:main:Main.main2"
    , "ref tail owner is not hs/main/Main"
    , "ref tail identity is not a top-level value"
    , "ref tail tables name an imports identity outside the document externals: binding:x:Y.z"
    , "ref tail supplied method disagrees with the re-derived method"
    ]
  mapM_ (assertDecline . RefScopeDecline)
    [ "ref tail body is not a direct application"
    , "ref tail callee is the erased void#"
    , "ref tail value position carries the erased void#"
    , "ref tail callee is not a proven owned global"
    , "ref tail closure captures 1 free variable(s)"
    , "ref tail application is partial: 0 argument(s) for arity 1"
    , "ref tail static kind is not a lifted value kind: address-bytes"
    , "ref tail group is recursive"
    , "ref tail callee is an imported function value"
    ]
  where
    assertContradiction expected = assert ("contradiction pins " ++ show expected) $
      case expected of
        RefJoinContradiction msg -> classifyRefJoin msg == expected
        _ -> False
    assertDecline expected = assert ("decline pins " ++ show expected) $
      case expected of
        RefScopeDecline msg -> classifyRefJoin msg == expected
        _ -> False

helloIdent :: String -> LM.Identity
helloIdent name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing

helloInfo :: InfoKind -> Int -> Int -> Integer -> MethodInfo
helloInfo kind arity index label = MethodInfo
  { miIndex = index
  , miKind = kind
  , miName = "b" ++ show label
  , miFormalArity = arity
  , miIncomingW = 0
  , miIncomingR = 0
  , miSavedW = 0
  , miSavedR = 0
  , miCaptureFullWidth = False
  }

-- | The lane does not engage without a single @b<label>@ info, a
-- matching label, or a unique document item: the caller keeps its
-- own verdict in all three cases.
engagement :: AstDoc -> IO ()
engagement hello = do
  let target = (helloIdent "main2", 7, [helloInfo Thunk 0 0 7])
  assert "multi-info entries do not engage"
    (refTailAttempt hello [] [] [target] (helloIdent "main2", 7, [helloInfo Thunk 0 0 7, helloInfo Thunk 0 1 7]) docHash srcHash == Nothing)
  assert "mislabeled infos do not engage"
    (refTailAttempt hello [] [] [target] (helloIdent "main2", 7, [helloInfo Thunk 0 0 8]) docHash srcHash == Nothing)
  assert "unknown identities do not engage"
    (refTailAttempt hello [] [] [target] (helloIdent "noSuchTop", 7, [helloInfo Thunk 0 0 7]) docHash srcHash == Nothing)
  assert "declarations need a single labeled info"
    (refDeclFor (helloIdent "main2") 7 [helloInfo Thunk 0 0 7, helloInfo Thunk 0 1 7] == Nothing)

-- | A stale placement refuses loudly: the derived declaration claims
-- arity 1 for the nullary @main2@ closure, so the helper's
-- declaration\/AST agreement fires and the join maps it to a join
-- contradiction.
contradiction :: AstDoc -> IO ()
contradiction hello = do
  let target = (helloIdent "main2", 7, [helloInfo Thunk 1 0 7])
  result <- case refTailAttempt hello [] [] [target] target docHash srcHash of
    Nothing -> ioError (userError "stale placement did not engage")
    Just outcome -> pure outcome
  case result of
    Left (RefJoinContradiction msg) ->
      assert "stale arity names the disagreement"
        ("ref tail caller declaration disagrees with AST arity: 1 declared but 0 formal(s)" `isInfixOf` msg)
    other -> ioError (userError ("stale placement was not a contradiction: " ++ show other))

-- | Document identities for the import document (@refimport@,
-- @ReImport@) and its externals under @ghc-internal@/ExtPrim@.
impIdent :: String -> LM.Identity
impIdent name = LM.Identity "binding" "refimport" "ReImport" name "v" Nothing Nothing

extImpIdent :: String -> LM.Identity
extImpIdent name = LM.Identity "binding" "ghc-internal" "ExtPrim" name "v" Nothing Nothing

-- | The validated import declarations standing in for the coordinator
-- rows, in request order: @unpackBytes@ rides position 0, the 0-arity
-- @extThunkVal@ slot rides position 1, @ghostImp@ deliberately
-- carries no row and @noIdxImp@ carries a row but no infos index.
importImports :: [LM.Import]
importImports =
  [ LM.Import (extImpIdent "unpackBytes") 1 ["addr"] (Just ["lifted"])
  , LM.Import (extImpIdent "extThunkVal") 0 [] (Just ["lifted"])
  , LM.Import (extImpIdent "noIdxImp") 1 ["addr"] (Just ["lifted"])
  , LM.Import (extImpIdent "weirdImp") 1 ["int"] (Just ["lifted"])
  , LM.Import (extImpIdent "densePairImp") 2 ["void", "addr"] (Just ["lifted"])
  , LM.Import (extImpIdent "denseTripleImp") 3 ["lifted", "void", "addr"] (Just ["lifted"])
  ]

-- | The import-document statics rows: the @blobImp@ address bytes and
-- the 0-arity imported-thunk proven slot. The latter has no document
-- item; the join agrees it against the exact bound external declaration.
importStatics :: [LM.StaticEntry]
importStatics =
  [ LM.StaticEntry (impIdent "blobImp") "addr"
  , LM.StaticEntry (extImpIdent "extThunkVal") "caf"
  ]

impInfo :: InfoKind -> Int -> Int -> Integer -> MethodInfo
impInfo kind arity index label = MethodInfo
  { miIndex = index
  , miKind = kind
  , miName = "b" ++ show label
  , miFormalArity = arity
  , miIncomingW = 0
  , miIncomingR = 0
  , miSavedW = 0
  , miSavedR = 0
  , miCaptureFullWidth = False
  }

impEntries :: [(LM.Identity, Integer, [MethodInfo])]
impEntries =
  [ (impIdent "callImpTop", 3, [impInfo Function 1 3 3])
  , (impIdent "badGhostImp", 7, [impInfo Function 1 7 7])
  , (impIdent "badWeirdImp", 9, [impInfo Function 1 9 9])
  ]

-- | The @imports@ window the mechanical writer emits for a resolved
-- import slot: the callee comes from the imports table at its order
-- position, never from the infos table.
hasImportsWindow :: Int -> [FinishedOp] -> Bool
hasImportsWindow idx code =
  any isImportsField code && any isIdx code
  where
    isImportsField (FGetField _ field _) = field == "imports"
    isImportsField _ = False
    isIdx (FLdcInt n) = n == idx
    isIdx _ = False

-- | An imported direct callee lowers through the imports window:
-- @callImpTop@ applies the imported @unpackBytes@ to the @blobImp@
-- address slot, so the join derives the full coordinator context
-- (decls plus infos-table order positions) and the re-derived method
-- dispatches @unpackBytes@ at its imports-table position 0.
importPositive :: AstDoc -> IO ()
importPositive doc = do
  let target = (impIdent "callImpTop", 3, [impInfo Function 1 3 3])
  method <- case refTailAttempt doc importImports importStatics impEntries target docHash srcHash of
    Nothing -> ioError (userError "imported callee did not engage")
    Just (Right [m]) -> pure m
    Just other -> ioError (userError ("imported callee did not lower: " ++ show other))
  assert "imported call keeps its method name" (fmName method == "b3")
  assert "imported call keeps its owner" (fmOwner method == "hs/refimport/ReImport")
  assert "imported call dispatches through the imports window" (hasImportsWindow 0 (fmCode method))
  (item, _) <- case refEngage doc (impIdent "callImpTop") 3 [impInfo Function 1 3 3] of
    Nothing -> ioError (userError "imported call did not engage for re-derivation")
    Just engaged -> pure engaged
  let ctx = refBuildContext importImports importStatics (impDeclsOf impEntries)
  assert "imported re-derivation agrees" (checkRefTailJoin ctx docHash srcHash doc item method == Right ())
  where
    impDeclsOf entries = [decl | entry <- entries, Just decl <- [uncurry3 refDeclFor entry]]
    uncurry3 f (a, b, c) = f a b c

-- | Import-table gaps stay loud: @badGhostImp@ calls an import with
-- no declared row (contradiction: the bound request cannot resolve
-- it), while @badWeirdImp@ calls a row with an unknown argument
-- representation (scope decline: the shape is outside the lane).
importNegative :: AstDoc -> IO ()
importNegative doc = do
  ghost <- case refTailAttempt doc importImports importStatics impEntries (impIdent "badGhostImp", 7, [impInfo Function 1 7 7]) docHash srcHash of
    Nothing -> ioError (userError "ghost callee did not engage")
    Just outcome -> pure outcome
  case ghost of
    Left (RefJoinContradiction msg) ->
      assert "ghost import names its gate"
        ("imported callee has no declared import" `isInfixOf` msg)
    other -> ioError (userError ("ghost callee was not a contradiction: " ++ show other))
  weird <- case refTailAttempt doc importImports importStatics impEntries (impIdent "badWeirdImp", 9, [impInfo Function 1 9 9]) docHash srcHash of
    Nothing -> ioError (userError "weird callee did not engage")
    Just outcome -> pure outcome
  case weird of
    Left (RefScopeDecline msg) ->
      assert "weird import names its gate"
        ("import arg rep is unknown" `isInfixOf` msg)
    other -> ioError (userError ("weird callee was not a decline: " ++ show other))

synthIdent :: String -> LM.Identity
synthIdent name = LM.Identity "binding" "refsynth" "ReSynth" name "v" Nothing Nothing

synthEntries :: [(LM.Identity, Integer, [MethodInfo])]
synthEntries =
  [ (synthIdent name, label, [synthInfo kind arity index label])
  | (name, kind, arity, index, label) <-
      [ ("leafTop", Function, 1, 0, 0)
      , ("stepTop", Function, 1, 1, 1)
      , ("finTop", Function, 1, 2, 2)
      , ("helperTop", Function, 1, 3, 3)
      , ("combineTop", Function, 2, 4, 4)
      , ("useTop", Function, 1, 5, 5)
      , ("mixTop", Function, 1, 6, 6)
      , ("lazyTop", Thunk, 0, 7, 7)
      , ("cafUseTop", Function, 1, 8, 8)
      , ("conUseTop", Function, 1, 9, 9)
      ]
  ]

synthInfo :: InfoKind -> Int -> Int -> Integer -> MethodInfo
synthInfo kind arity index label = MethodInfo
  { miIndex = index
  , miKind = kind
  , miName = "b" ++ show label
  , miFormalArity = arity
  , miIncomingW = 0
  , miIncomingR = 0
  , miSavedW = 0
  , miSavedR = 0
  , miCaptureFullWidth = False
  }

synthStatics :: [LM.StaticEntry]
synthStatics =
  [ LM.StaticEntry (synthIdent "blobTop") "addr"
  , LM.StaticEntry (synthIdent "blob2Top") "addr"
  , LM.StaticEntry (synthIdent "lazyTop") "caf"
  , LM.StaticEntry (synthIdent "conTop") "static"
  ]

-- | The derived context lowers the synthetic leaf exactly: the
-- request-order tables and placement-derived declarations agree with
-- the validated document, and the minted method re-derives cleanly.
positive :: AstDoc -> IO ()
positive synth = do
  let target = (synthIdent "leafTop", 0, [synthInfo Function 1 0 0])
  (item, decl) <- case refEngage synth (synthIdent "leafTop") 0 [synthInfo Function 1 0 0] of
    Nothing -> ioError (userError "synthetic leaf did not engage")
    Just engaged -> pure engaged
  assert "leaf declaration carries the placement facts"
    (decl == RefInfoDecl (synthIdent "leafTop") Function 1 0 "b0")
  result <- case refTailAttempt synth [] synthStatics synthEntries target docHash srcHash of
    Nothing -> ioError (userError "synthetic leaf did not lower")
    Just outcome -> pure outcome
  method <- case result of
    Right [one] -> pure one
    other -> ioError (userError ("synthetic leaf did not lower cleanly: " ++ show other))
  assert "leaf method names its placement label" (fmName method == "b0")
  assert "leaf method binds its closure" (fmBinding method == synthIdent "leafTop")
  assert "leaf owner derives from the document" (fmOwner method == "hs/refsynth/ReSynth")
  assert "leaf descriptor is (Fiber)I" (fmDescriptor method == "(Lghcjvm/rts/Fiber;)I")
  let ctx = refBuildContext [] synthStatics (declsOf synthEntries)
  case checkRefTailJoin ctx docHash srcHash synth item method of
    Right () -> pure ()
    Left why -> ioError (userError ("synthetic leaf failed re-derivation: " ++ why))
  where
    declsOf entries = [decl | entry <- entries, Just decl <- [uncurry3 refDeclFor entry]]
    uncurry3 f (a, b, c) = f a b c

-- | Floated top-level binders route to the REF probe: a nullary
-- updatable direct-application thunk carrying the frontend's GHC
-- unique ordinal engages with the @Thunk@ shape exactly like its
-- unnumbered sibling (see Note [Floated top-level binders carry
-- ordinals] in ModuleRefTailJoin), while a nested parent or an
-- out-of-range ordinal keeps the scalar path. This is the upstream
-- @arith001@ @Main.r42#0@ regression: the probe used to demand
-- ordinal absence, so the floated thunk fell into the pair bridge
-- and refused its single-block placement there.
ordTopEngages :: IO ()
ordTopEngages = do
  assert "ord-less direct thunk engages as Thunk"
    (claimed (ordFloatDoc Nothing Nothing) ordFloatKeyNothing Thunk)
  assert "floated direct thunk engages as Thunk"
    (claimed (ordFloatDoc (Just 0) Nothing) ordFloatKey Thunk)
  assert "large floated ordinal engages as Thunk"
    (claimed (ordFloatDoc (Just 2147483647) Nothing) ordFloatKeyMax Thunk)
  assert "nested parent keeps the scalar path"
    (refBodyShape (ordFloatDoc (Just 0) (Just "join")) ordFloatKey == Nothing)
  assert "out-of-range ordinal keeps the scalar path"
    (refBodyShape (ordFloatDoc (Just 2147483648) Nothing) ordFloatKeyOutOfRange == Nothing)
  assert "negative ordinal keeps the scalar path"
    (refBodyShape (ordFloatDoc (Just (-1)) Nothing) ordFloatKeyNegative == Nothing)
  where
    claimed doc key kind = case refBodyShape doc key of
      Just (RefBodyShape _ foundKind 0) -> foundKind == kind
      _ -> False

-- | One floated-thunk document: a @v@-namespace lifted binding in the
-- unit's module whose closure is exactly the probe's nullary
-- updatable direct-application shape. The callee is never resolved
-- here (the probe is routing-only); only the binder gate and the
-- caller shape decide.
ordFloatDoc :: Maybe Integer -> Maybe String -> AstDoc
ordFloatDoc ord parent = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "ordfloat"
  , astModule = "OrdFloat"
  , astHeader = []
  , astItems =
      [ AstBindGroup False
          [ AstBind
              (AstBinder
                (AstIdent BindingEntity (Just "ordfloat") (Just "OrdFloat") "v" "satTop" parent ord)
                [AstRep "lifted"] (Just True))
              (AstClosure "updatable" "caf" [] []
                (AstApp
                  (AstIdent BindingEntity (Just "ghc-internal") (Just "ExtMod") "v" "extFun" Nothing Nothing) [])
                (Just [AstRep "lifted"]) Nothing)
          ]
      ]
  , astConstructors = []
  , astTycons = []
  , astExternals = []
  }

ordFloatKey :: LM.Identity
ordFloatKey = LM.Identity "binding" "ordfloat" "OrdFloat" "satTop" "v" (Just 0) Nothing

ordFloatKeyNothing :: LM.Identity
ordFloatKeyNothing = LM.Identity "binding" "ordfloat" "OrdFloat" "satTop" "v" Nothing Nothing

ordFloatKeyMax :: LM.Identity
ordFloatKeyMax = LM.Identity "binding" "ordfloat" "OrdFloat" "satTop" "v" (Just 2147483647) Nothing

ordFloatKeyOutOfRange :: LM.Identity
ordFloatKeyOutOfRange = LM.Identity "binding" "ordfloat" "OrdFloat" "satTop" "v" (Just 2147483648) Nothing

ordFloatKeyNegative :: LM.Identity
ordFloatKeyNegative = LM.Identity "binding" "ordfloat" "OrdFloat" "satTop" "v" (Just (-1)) Nothing

-- | A direct callee riding another lowering path pre-declines: with
-- @stepTop@ placed as a two-method entry it carries no declaration,
-- so the coordinator names the escape instead of reaching the
-- helper's uncovered-declaration refusal.
calleeEscape :: AstDoc -> IO ()
calleeEscape synth = do
  let leaf = (synthIdent "leafTop", 0, [synthInfo Function 1 0 0])
      stepPair = (synthIdent "stepTop", 1, [synthInfo Function 1 1 1, synthInfo Function 1 2 1])
      placed = leaf : stepPair : drop 2 synthEntries
  result <- case refTailAttempt synth [] synthStatics placed leaf docHash srcHash of
    Nothing -> ioError (userError "pair-callee leaf did not engage")
    Just outcome -> pure outcome
  case result of
    Left (RefScopeDecline msg) ->
      assert "pair callee names the escape"
        ("ref tail callee escapes the single-method placement inventory" `isInfixOf` msg)
    other -> ioError (userError ("pair callee was not a scope decline: " ++ show other))
