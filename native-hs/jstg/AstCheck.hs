-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Decoder data/shape checks, NOT schema/scope/admission or codegen oracles.
-- Optional --actual PATH reads an externally hash-bound retained document via
-- BoundedInput; canonical admission protects the existing recursive parser.
-- Compilation and execution are UNRUN until an admitted resource window.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import CanonicalValidate (validateCanonical)
import Data.Either (isLeft, isRight)
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import Validate (Verdict (..))

obj :: [(String, JVal)] -> JVal
obj = JObj
texts :: [String] -> JVal
texts = JArr . map JStr
set :: String -> JVal -> JVal -> JVal
set key value (JObj fields) = JObj ((key, value) : filter ((/= key) . fst) fields)
set _ _ value = value
dropKey :: String -> JVal -> JVal
dropKey key (JObj fields) = JObj (filter ((/= key) . fst) fields)
dropKey _ value = value

global, local, conId, tyconId :: JVal
global = obj [("entity", JStr "binding"), ("unit", JStr "main"), ("module", JStr "Main"), ("ns", JStr "v"), ("name", JStr "worker")]
local = obj [("entity", JStr "binding"), ("ns", JStr "v"), ("name", JStr "x"), ("ord", JNum "0")]
conId = obj [("entity", JStr "constructor"), ("unit", JStr "main"), ("module", JStr "Main"), ("ns", JStr "d"), ("name", JStr "C")]
tyconId = set "entity" (JStr "tycon") (set "ns" (JStr "t") (set "name" (JStr "T") conId))
binder :: Bool -> JVal -> JVal
binder top identity = (if top then set "exported" (JBool False) else id)
  (obj [("id", identity), ("reps", texts ["int"])])
literal, litExpr, varArg, app, closure, binding :: JVal
literal = obj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr "3")]
litExpr = obj [("e", JStr "lit"), ("lit", literal)]
varArg = obj [("var", local)]
app = obj [("e", JStr "app"), ("fun", global), ("args", JArr [varArg, obj [("lit", literal)]])]
closure = obj [("kind", JStr "closure"), ("args", JArr [binder False local]), ("body", litExpr)
  , ("ccs", JStr "current"), ("free", JArr []), ("update", JStr "reentrant")]
binding = obj [("binder", binder True global), ("rhs", closure)]

document :: JVal -> JVal
document body = obj
  [ ("format", JStr "jstg"), ("version", JStr "2.2-draft")
  , ("module", obj [("unit", JStr "main"), ("name", JStr "Main")])
  , ("producer", obj [("frontend", JStr "check"), ("ghc", JStr "9.14")])
  , ("opt", JStr "-O0"), ("opt_flags", JArr []), ("requires", JArr [])
  , ("profile", obj [("jstg_abi", JStr "jstg-2.2-draft"), ("word_bits", JNum "64")
      , ("machine_model", JStr "jvm64"), ("profile_id", JStr "stable-ghc-9.14"), ("source_profile", JStr "stable-ghc-9.14")])
  , ("interface", obj [("hash", JStr (replicate 32 '0')), ("imports", JArr [])])
  , ("bindings", JArr [obj [("kind", JStr "bind"), ("rec", JBool False)
      , ("binds", JArr [set "rhs" (set "body" body closure) binding])]])
  , ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])
  ]

readBody :: JVal -> Either String AstExpr
readBody value = do
  doc <- readAstDoc (document value)
  case astItems doc of
    [AstBindGroup False [AstBind _ AstClosure {closureBody = body}]] -> Right body
    _ -> Left "synthetic closure shape changed"
readClosure :: JVal -> Either String AstRhs
readClosure rhs = do
  doc <- readAstDoc (set "bindings" (JArr [obj [("kind", JStr "bind"), ("rec", JBool False)
    , ("binds", JArr [set "rhs" rhs binding])]]) (document litExpr))
  case astItems doc of
    [AstBindGroup False [AstBind _ found]] -> Right found
    _ -> Left "synthetic closure shape changed"

expectedLocal, expectedGlobal :: AstIdent
expectedLocal = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
expectedGlobal = AstIdent BindingEntity (Just "main") (Just "Main") "v" "worker" Nothing Nothing

vectors :: [(String, Bool)]
vectors = literalVectors ++ expressionVectors ++ refusalVectors ++ versionGateVectors ++ identityVectors ++ boundaryVectors
  ++ [ ("closure-optional-presence", case (readClosure closure, readClosure (set "type_reps" (texts []) (set "dead_end" (JBool True) closure))) of
          (Right AstClosure {closureTypeReps = Nothing, closureDeadEnd = Nothing},
            Right AstClosure {closureTypeReps = Just [], closureDeadEnd = Just True}) -> True
          _ -> False)
     , ("closure-update-free-argument-order", case readClosure (set "free" (JArr [local]) (set "update" (JStr "single-entry") closure)) of
          Right AstClosure {closureUpdate = "single-entry", closureFree = [identity], closureArgs = [arg]} ->
            identity == expectedLocal && binderIdent arg == expectedLocal && binderExported arg == Nothing
          _ -> False)
     , ("closure-argument-order", case readClosure (set "args" (JArr [binder False local, binder False (set "name" (JStr "y") local)]) closure) of
          Right AstClosure {closureArgs = args} -> map (identName . binderIdent) args == ["x", "y"]
          _ -> False)
     , ("constructor-rhs-ticks-presence", let rhs = obj [("kind", JStr "con"), ("ccs", JStr "caf"), ("con", conId), ("args", JArr [varArg])] in
          case (readClosure rhs, readClosure (set "ticks" (texts ["source", "hpc"]) rhs)) of
            (Right (AstConRhs "caf" _ [AstVar _] Nothing), Right (AstConRhs "caf" _ [AstVar _] (Just ["source", "hpc"]))) -> True
            _ -> False)
     , ("constructor-rhs-empty-ticks-refused", isLeft (readClosure (obj [("kind", JStr "con"), ("ccs", JStr "caf"), ("con", conId), ("args", JArr []), ("ticks", texts [])])))
     , ("top-string-and-export-preserved", case readAstDoc (set "bindings" (JArr [obj [("kind", JStr "string")
          , ("binder", set "exported" (JBool True) (binder True global)), ("bytes", JStr "000aff")]]) (document litExpr)) of
          Right AstDoc {astItems = [AstString top "000aff"]} -> binderExported top == Just True && binderIdent top == expectedGlobal
          _ -> False)
     , ("opaque-metadata-retained-not-admitted", let raw = obj [("unmodeled", JArr [JNum "7"])] in
          case readAstDoc (set "producer" raw (document litExpr)) of
            Right doc -> lookup "producer" (astHeader doc) == Just raw
            _ -> False)
     , ("tables-preserve-order-and-optional-fields", tableControl)
     ]
  ++ autoIdentityVectors

literalVectors :: [(String, Bool)]
literalVectors =
  [("literal-" ++ name, readBody (obj [("e", JStr "lit"), ("lit", value)]) == Right (AstLit wanted))
    | (name, value, wanted) <-
      [ ("number", literal, NumberLiteral "int" "3")
      , ("negative-int64", set "type" (JStr "int64") (set "value" (JStr "-9223372036854775808") literal), NumberLiteral "int64" "-9223372036854775808")
      , ("word64", set "type" (JStr "word64") (set "value" (JStr "18446744073709551615") literal), NumberLiteral "word64" "18446744073709551615")
      , ("bignat-text", set "type" (JStr "bignat") (set "value" (JStr (replicate 100 '9')) literal), NumberLiteral "bignat" (replicate 100 '9'))
      , ("char", obj [("l", JStr "char"), ("value", JStr "128512")], CharLiteral "128512")
      , ("bytes", obj [("l", JStr "string"), ("bytes", JStr "00ff")], StringLiteral "00ff")
      , ("null-addr", obj [("l", JStr "null-addr")], NullAddrLiteral)
      , ("signaling-float-bits", obj [("l", JStr "float"), ("bits", JStr "7f800001")], FloatBits "7f800001")
      , ("negative-zero-double", obj [("l", JStr "double"), ("bits", JStr "8000000000000000")], DoubleBits "8000000000000000")
      , ("rubbish-empty", obj [("l", JStr "rubbish"), ("reps", texts [])], RubbishLiteral [])
      , ("label", obj [("l", JStr "label"), ("name", JStr "symbol"), ("what", JStr "function")], LabelLiteral "symbol" "function")
      ]]

expressionVectors :: [(String, Bool)]
expressionVectors =
  [ ("app-full-IDs-and-argument-order", readBody app == Right (AstApp expectedGlobal [AstVar expectedLocal, AstLitArg (NumberLiteral "int" "3")]))
  , ("con-expression", isRight (readBody conExpr))
  , ("primop-and-result-reps", readBody opExpr == Right (AstOp (PrimOp "+#") [AstVar expectedLocal] [AstRep "int"] Nothing))
  , ("tagToEnum-result-identity", isRight (readBody (set "op" (obj [("k", JStr "primop"), ("name", JStr "tagToEnum#")]) (set "result_tycon" tyconId opExpr))))
  , ("let-and-LNE-remain-distinct", case (readBody (letExpr "let"), readBody (letExpr "let-no-escape")) of
      (Right (AstLet False [AstBind localBinder _] (AstApp _ _)), Right (AstLetNoEscape False [_] _)) -> binderIdent localBinder == expectedLocal
      _ -> False)
  , ("tick-nests-expression", readBody (obj [("e", JStr "tick"), ("tick", JStr "source"), ("body", app)]) ==
      Right (AstTick "source" (AstApp expectedGlobal [AstVar expectedLocal, AstLitArg (NumberLiteral "int" "3")])))
  , ("case-three-alternative-forms", case readBody caseExpr of
      Right (AstCase _ _ PolyAlt [AstAlt DefaultAlt [] _, AstAlt (LitAlt _) [] _, AstAlt (DataAlt _) [_] _]) -> True
      _ -> False)
  , ("case-empty-2.2-retained", isRight (readBody (set "alts" (JArr []) caseExpr)))
  ] ++ [("op-" ++ label, isRight (readBody (set "op" op opExpr))) | (label, op) <-
    [("primcall", obj [("k", JStr "primcall"), ("label", JStr "f"), ("unit", JStr "u")])
    , ("foreign-dynamic", obj [("k", JStr "foreign"), ("conv", JStr "ccall"), ("safety", JStr "safe"), ("target", JStr "dynamic")])
    , ("foreign-static", obj [("k", JStr "foreign"), ("conv", JStr "capi"), ("safety", JStr "interruptible"), ("target", JStr "static"), ("label", JStr "f"), ("is_function", JBool False)])]]
    ++ [("alt-type-" ++ label, isRight (readBody (set "alt_type" alt caseExpr))) | (label, alt) <-
      [("multi", obj [("t", JStr "multi"), ("arity", JNum "2")]), ("alg", obj [("t", JStr "alg"), ("tycon", tyconId)])
      , ("prim", obj [("t", JStr "prim"), ("rep", JStr "int")])]]

conExpr, opExpr, caseExpr :: JVal
conExpr = obj [("e", JStr "con"), ("con", conId), ("args", JArr [varArg]), ("arg_reps", JArr [])]
opExpr = obj [("e", JStr "op"), ("op", obj [("k", JStr "primop"), ("name", JStr "+#")]), ("args", JArr [varArg]), ("result_reps", texts ["int"])]
caseExpr = obj [("e", JStr "case"), ("scrut", app), ("binder", binder False local), ("alt_type", obj [("t", JStr "poly")])
  , ("alts", JArr [alt (obj [("c", JStr "default")]) [], alt (obj [("c", JStr "lit"), ("lit", literal)]) []
      , alt (obj [("c", JStr "data"), ("con", conId)]) [binder False local]])]
  where alt con binders = obj [("con", con), ("binders", JArr binders), ("rhs", litExpr)]
letExpr :: String -> JVal
letExpr kind = obj [("e", JStr kind), ("rec", JBool False)
  , ("binds", JArr [obj [("binder", binder False local), ("rhs", closure)]]), ("body", app)]

refusalVectors :: [(String, Bool)]
refusalVectors = [("refuse-" ++ name, isLeft (readAstDoc value)) | (name, value) <-
  [("unknown-root-key", set "future" (JBool True) base), ("missing-bindings", dropKey "bindings" base)
  , ("old-version-explicitly-unsupported", set "version" (JStr "2.1-draft") base)
  , ("duplicate-root", case base of JObj fields -> JObj (("bindings", JArr []) : fields); _ -> base)
  , ("raw-metadata-duplicate", set "producer" (JObj [("a", JBool True), ("a", JBool False)]) base)]]
  ++ [("refuse-expression-" ++ name, isLeft (readBody value)) | (name, value) <-
    [("unknown-tag", obj [("e", JStr "lambda")]), ("extra-key", set "future" (JBool True) app)
    , ("missing-args", dropKey "args" app), ("nonempty-con-arg-reps", set "arg_reps" (JArr [texts []]) conExpr)
    , ("tagToEnum-missing-tycon", set "op" (obj [("k", JStr "primop"), ("name", JStr "tagToEnum#")]) opExpr)
    , ("spurious-result-tycon", set "result_tycon" tyconId opExpr)
    , ("both-argument-kinds", set "args" (JArr [obj [("var", local), ("lit", literal)]]) app)
    , ("void-not-wire-rep", set "result_reps" (texts ["void"]) opExpr)
    , ("vector-leading-zero", set "result_reps" (texts ["vec:01:int8"]) opExpr)
    , ("let-empty", set "binds" (JArr []) (letExpr "let"))
    , ("bad-number", set "lit" (set "value" (JStr "-0") literal) litExpr)
    , ("float-bits-uppercase", obj [("e", JStr "lit"), ("lit", obj [("l", JStr "float"), ("bits", JStr "7FC00000")])])
    , ("literal-extra-field", set "lit" (set "extra" (JBool True) literal) litExpr)]]
  ++ [("refuse-rhs-" ++ name, isLeft (readClosure value)) | (name, value) <-
    [("unknown-kind", set "kind" (JStr "future") closure), ("missing-body", dropKey "body" closure)
    , ("false-dead-end", set "dead_end" (JBool False) closure), ("bad-update", set "update" (JStr "unknown") closure)]]
  where base = document litExpr

-- | Version-gate triad for the 2.3-draft admission
-- (See Note [2.3-draft opt facts are validated and dropped] in Jstg.Ast):
-- fact-free 2.3-draft documents decode to the same body as 2.2-draft;
-- well-shaped 2.3-draft opt facts validate and drop to exactly the
-- fact-free projection; malformed facts, facts on 2.2-draft and unknown
-- versions refuse.
versionGateVectors :: [(String, Bool)]
versionGateVectors =
  [ ("version-2.3-draft-admits-fact-free-document", case (readAstDoc (document litExpr), readAstDoc version23) of
      (Right two2, Right two3) -> astVersion two3 == "2.3-draft" && astItems two2 == astItems two3
      _ -> False)
  , ("version-2.4-draft-refused", isLeft (readAstDoc (set "version" (JStr "2.4-draft") (document litExpr))))
  , ("opt-fact-key-refused-2.2-draft", isLeft (readAstDoc (factDoc "2.2-draft" factEntry)))
  , ("opt-facts-2.3-validated-and-dropped", case (readAstDoc (factDoc "2.3-draft" binding2), readAstDoc (factDoc "2.3-draft" (fullFacts binding2))) of
      (Right plain, Right withFacts) -> astItems plain == astItems withFacts
      _ -> False)
  , ("opt-fact-bad-tag-sig-refused", isLeft (readAstDoc (factDoc "2.3-draft" (set "tag_sig" (JStr "bogus") binding2))))
  , ("opt-fact-bad-cpr-refused", isLeft (readAstDoc (factDoc "2.3-draft" (set "cpr" (JStr "flat") binding2))))
  , ("opt-fact-one-shot-non-bool-refused", isLeft (readAstDoc (factDoc "2.3-draft" (set "one_shot" (JArr [JBool True, JStr "x"]) binding2))))
  , ("opt-fact-strictness-token-refused", isLeft (readAstDoc (factDoc "2.3-draft" (set "strictness" (JArr [JStr "S", JStr "Q"]) binding2))))
  , ("opt-fact-arity-mismatch-refused", isLeft (readAstDoc (factDoc "2.3-draft" (set "strictness" (JArr [JStr "S"]) binding2))))
  , ("opt-fact-one-shot-on-con-rhs-refused", isLeft (readAstDoc (factDoc "2.3-draft" (set "one_shot" (JArr []) conBinding))))
  ]
  where
    version23 = set "version" (JStr "2.3-draft") (document litExpr)
    closure2 = set "args" (JArr [binder False local, binder False local]) closure
    binding2 = set "rhs" closure2 binding
    conRhs = obj [("kind", JStr "con"), ("ccs", JStr "caf"), ("con", conId), ("args", JArr [varArg])]
    conBinding = obj [("binder", binder True global), ("rhs", conRhs)]
    fullFacts entry = set "tag_sig" (JStr "whnf")
      (set "one_shot" (JArr [JBool True, JBool False])
      (set "strictness" (JArr [JStr "S", JStr "L"])
      (set "cpr" (JStr "none") entry)))
    factEntry = set "tag_sig" (JStr "whnf") binding
    factDoc version entry = set "bindings"
      (JArr [obj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry])]])
      (set "version" (JStr version) (document litExpr))

identityVectors :: [(String, Bool)]
identityVectors =
  [ ("field-parent-and-internal-ord-preserved", case bodyIdentity field of
      Right identity -> identNamespace identity == "f" && identParent identity == Just "B1" && identOrdinal identity == Just 7
        && identUnit identity == Just "main" && identModule identity == Just "Main"
      _ -> False)
  , ("field-top-binder-preserved", case readAstDoc (set "bindings" (JArr [obj [("kind", JStr "bind"), ("rec", JBool False)
      , ("binds", JArr [set "binder" (binder True field) binding])]]) (document litExpr)) of
      Right AstDoc {astItems = [AstBindGroup False [AstBind top _]]} ->
        identParent (binderIdent top) == Just "B1" && identOrdinal (binderIdent top) == Just 7 && binderExported top == Just False
      _ -> False)
  , ("parent-identity-is-not-short-name-equality", bodyIdentity field /= bodyIdentity (set "parent" (JStr "B2") field))
  , ("ord-identity-is-not-short-name-equality", bodyIdentity field /= bodyIdentity (set "ord" (JNum "8") field))
  , ("max-ordinal-preserved", case bodyIdentity (set "ord" (JNum "2147483647") local) of
      Right identity -> identOrdinal identity == Just 2147483647; _ -> False)
  ] ++ [("refuse-identity-" ++ name, isLeft (bodyIdentity value)) | (name, value) <-
      [("missing-field-parent", dropKey "parent" field), ("parent-on-value", set "parent" (JStr "B1") local)
      , ("missing-local-ord", dropKey "ord" local), ("negative-ord", set "ord" (JNum "-1") local)
      , ("oversized-ord", set "ord" (JNum "2147483648") local), ("missing-module", dropKey "module" global)
      , ("constructor-in-var-position", conId), ("unknown-ID-field", set "unique" (JNum "9") local)]]
  where
    field = set "ns" (JStr "f") (set "parent" (JStr "B1") (set "ord" (JNum "7") global))
    bodyIdentity identity = do
      body <- readBody (set "fun" identity app)
      case body of AstApp found _ -> Right found; _ -> Left "expected app"

tableControl :: Bool
tableControl = case readAstDoc value of
  Right AstDoc {astConstructors = [AstConstructor _ _ 1 0 (FieldReps []), AstConstructor _ _ 2 0 (UnboxedLayout "tuple")]
    , astTycons = [AstTycon _ [(_, 2), (_, 1)]]
    , astExternals = [AstExternal _ 1 "function" "record-selector" Nothing Nothing,
        AstExternal _ 1 "function" "record-selector" (Just []) (Just True)]} -> True
  _ -> False
  where
    entry = obj [("id", conId), ("tycon", tyconId), ("tag", JNum "1"), ("rep_arity", JNum "0"), ("field_reps", texts [])]
    tycon = obj [("id", tyconId), ("constructors", JArr [obj [("id", conId), ("tag", JNum "2")], obj [("id", conId), ("tag", JNum "1")]])]
    external = obj [("id", global), ("arity", JNum "1"), ("lf", JStr "function"), ("details", JStr "record-selector")]
    value = set "constructors" (JArr [entry, set "tag" (JNum "2") (set "unboxed" (JStr "tuple") (dropKey "field_reps" entry))])
      (set "tycons" (JArr [tycon]) (set "externals" (JArr [external, set "reps" (texts []) (set "dead_end" (JBool True) external)]) (document litExpr)))

-- These deliberately opaque-header trees isolate resource defense from
-- schema/admission. They are not valid-program or accepted-corpus fixtures.
boundaryVectors :: [(String, Bool)]
boundaryVectors =
  [ ("depth2048-decoder-boundary", isRight (readAstDoc (set "profile" (nest 2047) base)))
  , ("depth2049-decoder-refusal", isLeft (readAstDoc (set "profile" (nest 2048) base)))
  , ("width32768-decoder-boundary", isRight (readAstDoc (set "requires" (JArr (replicate 32768 (JBool True))) base)))
  , ("width32769-decoder-refusal", isLeft (readAstDoc (set "requires" (JArr (replicate 32769 (JBool True))) base)))
  , ("node-bound-refusal", isLeft (readAstDoc (set "requires" (JArr (replicate 40 (JArr (replicate 2048 (JBool True))))) base)))
  , ("text-bound-refusal", isLeft (readAstDoc (set "opt" (JStr (replicate 1048577 'a')) base)))
  , ("unbounded-vec-count-is-preserved-text", readBody (set "result_reps" (texts ["vec:" ++ replicate 50 '9' ++ ":double"]) opExpr) ==
      Right (AstOp (PrimOp "+#") [AstVar expectedLocal] [AstRep ("vec:" ++ replicate 50 '9' ++ ":double")] Nothing))
  ]
  where
    base = document litExpr
    nest :: Int -> JVal
    nest n = foldr (\_ value -> JArr [value]) JNull [1 .. n]

-- Read-only models of NativePlanAutoCheck's identity corpus, not target
-- record admission. Its document helper intentionally has only module and
-- partial bindings (no version/header, RHS shape, reps or exported flag).
-- Such identity-unit inputs MUST NOT silently become typed AST documents.
--
-- completeIdentityDocument below supplies the decoder's complete 2.2 wire
-- envelope. It is still synthetic: duplicate/ghost/ordinal variants violate
-- full semantic admission deliberately. No FullValidation.Pass is asserted.
-- The unchanged --actual mode likewise takes FullValidation standing as a
-- caller precondition; it does not execute FullValidation. No decoded AST
-- replaces that prerequisite.
autoValueIdentity :: String -> Maybe String -> JVal
autoValueIdentity name ordinal = obj
  ([("entity", JStr "binding"), ("unit", JStr "main"), ("module", JStr "Main")
    , ("name", JStr name), ("ns", JStr "v")]
    ++ maybe [] (\value -> [("ord", JNum value)]) ordinal)

autoFieldIdentity :: String -> String -> Maybe String -> JVal
autoFieldIdentity name parent ordinal = set "ns" (JStr "f")
  (set "parent" (JStr parent) (autoValueIdentity name ordinal))

autoPartialDocument :: [JVal] -> JVal
autoPartialDocument identities = obj
  [("module", obj [("name", JStr "Main"), ("unit", JStr "main")])
  , ("bindings", JArr [obj [("binder", obj [("id", identity)]), ("rhs", obj [])]
      | identity <- identities])]

identityTopItem :: JVal -> JVal
identityTopItem identity = obj
  [("kind", JStr "bind"), ("rec", JBool False)
  , ("binds", JArr [set "binder" (set "reps" (texts ["lifted"]) (binder True identity)) binding])]

completeIdentityDocument :: [JVal] -> JVal
completeIdentityDocument items = set "bindings" (JArr items) (document litExpr)

topIdentityEvidence :: JVal -> Either String [(AstIdent, Maybe Bool, [AstRep])]
topIdentityEvidence value = do
  doc <- readAstDoc value
  Right [(binderIdent top, binderExported top, binderReps top)
    | item <- astItems doc, top <- tops item]
  where
    tops (AstBindGroup _ binds) = [top | AstBind top _ <- binds]
    tops (AstString top _) = [top]

reverseIdentityKeys :: JVal -> JVal
reverseIdentityKeys (JObj fields) = JObj [(key, reverseIdentityKeys value) | (key, value) <- reverse fields]
reverseIdentityKeys (JArr values) = JArr (map reverseIdentityKeys values)
reverseIdentityKeys value = value

autoIdentityVectors :: [(String, Bool)]
autoIdentityVectors =
  [ ("auto-corpus-complete-envelope-keeps-value-and-seven-field-IDs", topIdentityEvidence mixed == Right
      [(valueExpected, Just False, [AstRep "lifted"])
      ,(fieldExpected, Just False, [AstRep "lifted"])
      ,(fieldExpected {identParent = Just "B"}, Just False, [AstRep "lifted"])])
  , ("auto-corpus-object-key-order-has-no-identity-effect", readAstDoc mixed == readAstDoc (reverseModeledKeys mixed))
  , ("auto-corpus-global-absence-differs-from-internal-ordinal-zero", case topIdentityEvidence
      (completeIdentityDocument [identityTopItem value, identityTopItem (set "ord" (JNum "0") value)]) of
        Right [(a, _, _), (b, _, _)] -> a == valueExpected && b == valueExpected {identOrdinal = Just 0} && a /= b
        _ -> False)
  , ("auto-corpus-empty-field-parent-is-present-not-defaulted", topIdentityEvidence
      (completeIdentityDocument [identityTopItem (autoFieldIdentity "shared" "" Nothing)]) == Right
        [(fieldExpected {identParent = Just "", identOrdinal = Nothing}, Just False, [AstRep "lifted"])])
  , ("auto-corpus-string-top-keeps-full-ID-bytes-and-export", case readAstDoc
      (completeIdentityDocument [identityTopItem value, stringItem]) of
        Right AstDoc {astItems = [AstBindGroup _ _, AstString top "000aff"]} ->
          binderIdent top == stringExpected && binderExported top == Just True && binderReps top == [AstRep "addr"]
        _ -> False)
  , ("auto-corpus-duplicate-top-ID-is-retained-for-admission", topIdentityEvidence
      (completeIdentityDocument [identityTopItem field, identityTopItem field]) == Right
        (replicate 2 (fieldExpected, Just False, [AstRep "lifted"])))
  , ("auto-corpus-duplicate-string-ID-is-retained-for-admission", case readAstDoc
      (completeIdentityDocument [stringItem, stringItem]) of
        Right AstDoc {astItems = [AstString a bytesA, AstString b bytesB]} ->
          binderIdent a == stringExpected && a == b && bytesA == "000aff" && bytesB == bytesA
        _ -> False)
  , ("auto-corpus-parent-ghost-evidence-remains-distinct", ghostEvidence (set "parent" (JStr "B") field)
      (fieldExpected {identParent = Just "B"}))
  , ("auto-corpus-ordinal-ghost-evidence-remains-distinct", ghostEvidence (set "ord" (JNum "1") field)
      (fieldExpected {identOrdinal = Just 1}))
  , ("auto-corpus-namespace-ghost-evidence-remains-distinct", ghostEvidence (dropKey "parent" (set "ns" (JStr "v") field))
      (fieldExpected {identNamespace = "v", identParent = Nothing}))
  , ("auto-corpus-foreign-unit-field-is-preserved-not-resolved", ghostEvidence
      (set "unit" (JStr "other-unit") field) (fieldExpected {identUnit = Just "other-unit"}))
  , ("auto-corpus-real-FD-identity-is-not-a-full-document", isLeft (readAstDoc (autoPartialDocument [fdField])))
  , ("auto-corpus-complete-FD-envelope-keeps-exact-identity", topIdentityEvidence
      (set "module" (obj [("unit", JStr "ghc-internal"), ("name", JStr "GHC.Internal.IO.FD")])
        (completeIdentityDocument [identityTopItem fdField])) == Right
          [(AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.IO.FD") "f" "fdFD" (Just "FD") Nothing,
            Just False, [AstRep "lifted"])] )
  , ("auto-corpus-flat-partial-items-refused-in-complete-envelope", isLeft (readAstDoc
      (set "bindings" (JArr [obj [("binder", obj [("id", value)]), ("rhs", obj [])]]) (document litExpr))))
  , ("auto-corpus-missing-reps-exported-not-defaulted", isLeft (readAstDoc
      (set "bindings" (JArr [obj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr
        [obj [("binder", obj [("id", value)]), ("rhs", closure)]])]]) (document litExpr))))
  ]
  ++ [("auto-corpus-partial-document-refused-" ++ name, isLeft (readAstDoc (autoPartialDocument ids)))
     | (name, ids) <- [("ordinary", [value]), ("fields", [field, otherParent]),
        ("duplicate", [field, field]), ("ordinal-ghost", [set "ord" (JNum "1") field])]]
  ++ [("auto-corpus-namespace-kept-" ++ ns, topIdentityEvidence
      (completeIdentityDocument [identityTopItem (set "ns" (JStr ns) value)]) == Right
        [(valueExpected {identNamespace = ns}, Just False, [AstRep "lifted"])]) | ns <- ["d", "t", "tv"]]
  ++ [("auto-corpus-field-identity-refused-" ++ name, isLeft (readAstDoc
      (completeIdentityDocument [identityTopItem invalid])))
     | (name, invalid) <- [("missing-parent", dropKey "parent" field), ("null-parent", set "parent" JNull field)
        , ("numeric-parent", set "parent" (JNum "0") field), ("parent-on-value", set "parent" (JStr "A") value)
        , ("missing-module", dropKey "module" field), ("unknown-key", set "extra" JNull field)
        , ("duplicate-parent", case field of JObj fields -> JObj (("parent", JStr "A") : fields); _ -> field)]]
  ++ [("auto-corpus-field-ordinal-refused-" ++ name, isLeft (readAstDoc
      (completeIdentityDocument [identityTopItem (set "ord" ordinal field)])))
     | (name, ordinal) <- [("string", JStr "0"), ("null", JNull), ("negative", JNum "-1")
        , ("leading-zero", JNum "01"), ("positive-sign", JNum "+0"), ("over-bound", JNum "2147483648")
        , ("non-ASCII", JNum "٠")]]
  where
    value = autoValueIdentity "first worker with spaces" Nothing
    field = autoFieldIdentity "shared" "A" (Just "0")
    otherParent = set "parent" (JStr "B") field
    valueExpected = AstIdent BindingEntity (Just "main") (Just "Main") "v" "first worker with spaces" Nothing Nothing
    fieldExpected = AstIdent BindingEntity (Just "main") (Just "Main") "f" "shared" (Just "A") (Just 0)
    mixed = completeIdentityDocument (map identityTopItem [value, field, otherParent])
    stringID = autoValueIdentity "second\"\\worker" (Just "0")
    stringExpected = AstIdent BindingEntity (Just "main") (Just "Main") "v" "second\"\\worker" Nothing (Just 0)
    stringItem = obj [("kind", JStr "string"), ("bytes", JStr "000aff")
      , ("binder", set "reps" (texts ["addr"]) (set "exported" (JBool True) (binder True stringID)))]
    -- Copied identity only, from NativePlanAutoCheck.fdField's documented
    -- pinned GHC.Internal.IO.FD document; no complete-program provenance claim.
    fdField = obj [("entity", JStr "binding"), ("unit", JStr "ghc-internal")
      , ("module", JStr "GHC.Internal.IO.FD"), ("name", JStr "fdFD"), ("ns", JStr "f"), ("parent", JStr "FD")]
    ghostEvidence ghost expected = case readAstDoc (completeIdentityDocument
      [set "binds" (JArr [set "rhs" (set "body" (obj [("e", JStr "app"), ("fun", ghost), ("args", JArr [])]) closure)
        (set "binder" (set "reps" (texts ["lifted"]) (binder True field)) binding)]) (identityTopItem field)]) of
        Right AstDoc {astItems = [AstBindGroup _ [AstBind top AstClosure {closureBody = AstApp target []}]]} ->
          binderIdent top == fieldExpected && target == expected && target /= binderIdent top
        _ -> False
    -- astHeader intentionally retains raw object order. Reverse only modeled
    -- payloads here, so the claim is identity equivalence, not header sorting.
    reverseModeledKeys (JObj fields) = JObj
      [(key, if key `elem` ["bindings", "constructors", "tycons", "externals"]
        then reverseIdentityKeys value0 else value0) | (key, value0) <- fields]
    reverseModeledKeys value0 = value0

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  outcomes <- mapM (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name) >> return ok) vectors
  args <- getArgs
  actual <- case args of
    [] -> putStrLn "Actual AST input not requested; synthetic decoder checks only" >> return True
    ["--actual", path] -> actualCheck path
    _ -> putStrLn "usage: ast-check [--actual HASH_BOUND_OWNED_JSTG]" >> return False
  putStrLn (show (length (filter id outcomes)) ++ "/" ++ show (length outcomes) ++ " synthetic decoder checks")
  if and outcomes && actual then return () else exitFailure

actualCheck :: FilePath -> IO Bool
actualCheck path = do
  input <- readBoundedInput 1048576 path
  case input of
    Left why -> putStrLn ("FAIL actual bounded input: " ++ show why) >> return False
    Right got -> case validateCanonical (decodedText got) of
      Pass -> case parseJson (decodedText got) >>= readAstDoc of
        Left why -> putStrLn ("FAIL actual AST: " ++ why) >> return False
        Right doc -> do
          let ok = astUnit doc == "main" && astModule doc == "Main" && not (null (astItems doc))
          putStrLn ((if ok then "PASS " else "FAIL ") ++ "actual Main AST (data reading only), bytes=" ++ show (byteCount got))
          return ok
      verdict -> putStrLn ("FAIL actual canonical precondition: " ++ show verdict) >> return False
