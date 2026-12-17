-- SPDX-License-Identifier: Apache-2.0
-- | Structural JSTG validation over 'JVal' (second checker, never the oracle).
--
-- Toolchain: @/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc@
-- (sha256 @4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483@),
-- @ghc --make -Wall@, base-only (base-4.22.0.0); no cabal, no extra
-- packages, no handwritten FFI. The JSON layer is the committed
-- 'Jstg.Json' module (imported read-only; this slice owns no parser
-- fork: the delivered standalone copy was proven code-identical and
-- removed at intake).
--
-- Implemented rules, each citing @schemas/jstg-v2.schema.json@ (frozen,
-- read-only):
--
-- * R-TOP (schema root @required@ + @properties@): the 13 required
--   top-level fields are present with the expected JSON types; @format@
--   is @"jstg"@ and @version@ is a known draft (schema @version@ enum).
-- * R-BIND (schema @$defs\/bindItem@, @stringItem@, @topBinder@): every
--   @bindings@ element is kind @bind@ (non-empty @binds@, boolean @rec@,
--   each entry an object with @binder@ and @rhs@ objects) or kind
--   @string@ (@binder@ plus @bytes@); binders carry @exported@, @id@
--   and @reps@. V5.1 additionally requires exactly one entry in a
--   non-recursive top-level bind group.
-- * R-REPS (schema @$defs\/rep@, @reps@): every @reps@ entry is a
--   vocabulary member, including the @vec:N:T@ family.
-- * R-IFACE (schema @properties.interface@: @required@, hash @pattern@,
--   imports items): closed object with a 32-hex @hash@ and @imports@
--   entries carrying a 32-hex @hash@ plus a non-empty @module@; the
--   seam gate additionally refuses a length-1 import cycle (the
--   enclosing @module.name@ listed in @imports@, see Note [W189 seam
--   envelope gates]).
-- * R-PROD (schema @properties.producer@: @required@, string types):
--   closed object with string @frontend@ and @ghc@.
-- * R-PROF (schema @properties.profile@: @required@, @enum@\/@const@):
--   closed object; @jstg_abi@ enum, @machine_model@ @"jvm64"@, string
--   @profile_id@\/@source_profile@, @word_bits@ 64; the seam gate
--   additionally refuses version drift (@jstg_abi@ must be @"jstg-"@
--   plus @version@, see Note [W189 seam envelope gates]).
-- * R-OPT (schema @properties.opt@ + @properties.opt_flags@ with
--   @uniqueItems: true@): @opt@ is a string; @opt_flags@ holds strings
--   only and duplicates fail (the REAL @uniqueItems@ rule).
-- * R-REQ (schema @properties.requires@ with @uniqueItems: true@ and a
--   7-member @enum@): members are vocabulary members and duplicates
--   fail (the REAL @uniqueItems@ rule).
-- * R-EXT (schema @properties.externals@ items @$defs\/externalEntry@):
--   closed entries with required @arity@ (@$defs\/nat@), @details@
--   and @lf@ enums, a @$defs\/globalBinding@ @id@, optional @reps@
--   (@$defs\/reps@) and optional @dead_end@ (@const true@).
-- * R-TYC (schema @properties.tycons@ items @$defs\/tyconEntry@):
--   closed entries with a @$defs\/tyconIdentity@ @id@ and
--   @constructors@ refs (@$defs\/constructorIdentity@ + @$defs\/tag@).
-- * R-CON (schema @properties.constructors@ items
--   @$defs\/constructorEntry@ with @oneOf@): closed entries with
--   constructor @id@, @rep_arity@ (@$defs\/nat@), @tag@, tycon
--   identity, and exactly one of @field_reps@ (@$defs\/reps@) or
--   @unboxed@ (@tuple@\/@sum@); the seam gate additionally balances
--   top-level @con@ rhs @args@ against the table @rep_arity@ (see
--   Note [W189 seam envelope gates]; the composer walk extends the
--   balance to nested @con@ expressions, see Note [W189 seam composer
--   arity walk] in Composer).
-- * R-CLOSURE (schema @$defs\/closure@: closed envelope with required
--   @args@\/@body@\/@ccs@\/@free@\/@kind@\/@update@, the @update@ enum,
--   the @ccs@ enum, optional @type_reps@ via R-REPS and optional
--   @dead_end@ const true; nested @args@ elements, @free@ identities
--   and the @body@ expression belong to later rules, so only their
--   container shapes are admitted here, mirroring the oracle's
--   shallow closure leg).
-- * R-CONRHS (schema @$defs\/conRhs@: closed envelope with required
--   @args@\/@ccs@\/@con@\/@kind@, the @ccs@ enum, and optional @ticks@
--   (@minItems: 1@, tick-kind enum); the nested @con@ identity and
--   @args@ elements belong to later rules, so only their container
--   shapes are admitted here, mirroring the oracle's shallow conRhs
--   leg).
--
-- Once R-BIND and V5.1 admit the groups, duplicate full top-level binding
-- identities remain outside this slice's rule set: the schema's
-- @uniqueItems@ covers only @opt_flags@ and @requires@, so such a duplicate
-- yields 'Uncovered', never a pass or a fail from this slice.
--
-- Anything else outside this rule set (unknown item kinds, unknown
-- @rhs@ kinds, or any deeper shape this slice does not own) yields
-- 'Uncovered', never a pass.
module Validate
  ( Verdict (..)
  , validateDoc
  , validateJson
  , hasDuplicateKeys
  , strictLeft
  ) where

import Data.List (sort, sortOn)
import Jstg.Json (JVal (..), parseJson)

data Verdict
  = Pass
  | Fail String
  | Uncovered String
  deriving (Eq, Show)

-- | Parse then validate; a JSON syntax error is a 'Fail'.
validateJson :: String -> Verdict
validateJson input =
  case parseJson input of
    Left err -> Fail ("json syntax: " ++ err)
    Right val -> validateDoc val

-- | Structural envelope check. Order: R-TOP, the envelope section
-- rules (R-IFACE, R-PROD, R-PROF, R-OPT, R-REQ, R-EXT, R-TYC, R-CON),
-- R-BIND (+R-REPS inline), R-DUP, then the coverage boundary.
validateDoc :: JVal -> Verdict
validateDoc (JObj top) = doTop top
validateDoc _ = Fail "R-TOP: document is not a JSON object"

doTop :: [(String, JVal)] -> Verdict
doTop top =
  require "R-TOP" top "bindings" isArr
    (require "R-TOP" top "constructors" isArr
      (require "R-TOP" top "externals" isArr
        (require "R-TOP" top "format" isStr
          (require "R-TOP" top "interface" isObj
            (require "R-TOP" top "module" isObj
              (require "R-TOP" top "opt" isStr
                (require "R-TOP" top "opt_flags" isArr
                  (require "R-TOP" top "producer" isObj
                    (require "R-TOP" top "profile" isObj
                      (require "R-TOP" top "requires" isArr
                        (require "R-TOP" top "tycons" isArr
                          (require "R-TOP" top "version" isStr
                            (checkConst top "format" "jstg"
                              (checkVersion top (checkEnvelope top (checkSeam top (checkBindings top)))))))))))))))))
  where
    checkSeam t Pass = checkDrift t (checkCycle t (checkArity t Pass))
    checkSeam _ verdict = verdict
    checkBindings t =
      case lookup "bindings" t of
        Just (JArr items) ->
          case checkItems items of
            Left v -> v
            Right names -> checkNames names
        _ -> Fail "R-TOP: bindings is not an array"

require :: String -> [(String, JVal)] -> String -> (JVal -> Bool) -> Verdict -> Verdict
require rule top name ok next
  | name `notElem` map fst top = Fail (rule ++ ": missing field: " ++ name)
  | otherwise =
      case lookup name top of
        Just v | ok v -> next
        _ -> Fail (rule ++ ": wrong type for field: " ++ name)

isArr, isObj, isStr :: JVal -> Bool
isArr (JArr _) = True
isArr _ = False
isObj (JObj _) = True
isObj _ = False
isStr (JStr _) = True
isStr _ = False

-- Note [W189 seam envelope gates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Three fail-closed envelope gates over the admitted top level. Each
-- refuses a malformed class the section rules check only half of, so
-- each stayed a 'Pass' through the bare seam ('Composer' propagates
-- every envelope verdict unchanged, and the deep composer walk extends
-- the arity balance past the top level
-- (see Note [W189 seam composer arity walk] in Composer):
--
-- * Version drift: the section rules check @version@ and
--   @profile.jstg_abi@ against their own vocabularies but never their
--   agreement (the agreement lives only in 'HeaderValidate' V2.6,
--   which the bare seam never runs). 'checkDrift' refuses
--   @jstg_abi /= "jstg-" ++ version@.
-- * Import cycle: 'checkInterface' checks each import entry but never
--   compares @imports@ against the enclosing @module.name@.
--   'checkCycle' refuses the enclosing module naming itself (the only
--   import cycle observable in one document).
-- * Unbalanced PrimRep arity: 'checkConstructorEntry' range-checks
--   @rep_arity@ and vocabulary-checks @field_reps@ but never balances
--   them against use sites. 'checkArity' refuses a top-level @con@
--   rhs whose @args@ count disagrees with the table @rep_arity@ for
--   its constructor (compared as canonical digit strings, so no
--   unbounded conversion; a constructor missing from the table is
--   skipped -- absent-table uses belong to V9.1, never to this gate).
--
-- 'checkSeam' runs only on a would-be 'Pass', so no existing refusal
-- (or its needle) is masked; every gate skips -- defers to the
-- section rule that owns the shape -- unless the compared fields are
-- positively observed with the expected JSON types. The text barrier
-- below this gate is documented under
-- See Note [W189 canonical seam text gate] in CanonicalValidate.
checkDrift :: [(String, JVal)] -> Verdict -> Verdict
checkDrift top next =
  case (lookup "version" top, lookup "profile" top) of
    (Just (JStr version), Just (JObj profile)) ->
      case lookup "jstg_abi" profile of
        Just (JStr abi)
          | abi == "jstg-" ++ version -> next
          | otherwise -> Fail ("R-PROF: jstg_abi drifts from version: " ++ abi ++ " vs " ++ version)
        _ -> next
    _ -> next

checkCycle :: [(String, JVal)] -> Verdict -> Verdict
checkCycle top next =
  case (ownModule top, importModules top) of
    (Just own, Just imports)
      | own `elem` imports -> Fail ("R-IFACE: interface imports own module (import cycle): " ++ own)
      | otherwise -> next
    _ -> next
  where
    ownModule t =
      case lookup "module" t of
        Just (JObj m) ->
          case lookup "name" m of
            Just (JStr n) -> Just n
            _ -> Nothing
        _ -> Nothing
    importModules t =
      case lookup "interface" t of
        Just (JObj iface) ->
          case lookup "imports" iface of
            Just (JArr items) -> mapM importModule items
            _ -> Nothing
        _ -> Nothing
    importModule (JObj e) =
      case lookup "module" e of
        Just (JStr m) -> Just m
        _ -> Nothing
    importModule _ = Nothing

checkArity :: [(String, JVal)] -> Verdict -> Verdict
checkArity top next =
  case (lookup "constructors" top, lookup "bindings" top) of
    (Just (JArr cons), Just (JArr items)) ->
      let table = concatMap tableRow cons
      in case [err | item <- items, err <- topArity table item] of
           [] -> next
           (err : _) -> Fail err
    _ -> next
  where
    -- Note [Post-unarisation field_reps arity]: boxed constructors with
    -- zero-width/coercion fields (e.g. GHC.Internal.Types.MkCoercible:
    -- rep_arity=1, field_reps=[]) drop those fields during unarisation so
    -- runtime StgConApp args match length(field_reps), not rep_arity.
    -- Unboxed constructors (no field_reps) fall back to rep_arity.
    tableRow (JObj e) =
      case lookup "id" e of
        Just (JObj ident) ->
          case lookup "field_reps" e of
            Just (JArr reps) -> [(canonicalIdent ident, show (length reps))]
            _ ->
              case lookup "rep_arity" e of
                Just (JNum raw) -> [(canonicalIdent ident, raw)]
                _ -> []
        _ -> []
    tableRow _ = []
    topArity table (JObj kvs) =
      case lookup "kind" kvs of
        Just (JStr "bind") ->
          case lookup "binds" kvs of
            Just (JArr binds) -> concatMap (bindArity table) binds
            _ -> []
        _ -> []
    topArity _ _ = []
    bindArity table (JObj e) =
      case lookup "rhs" e of
        Just (JObj rhs) -> rhsArity table rhs
        _ -> []
    bindArity _ _ = []
    rhsArity table rhs =
      case (lookup "kind" rhs, lookup "con" rhs, lookup "args" rhs) of
        (Just (JStr "con"), Just (JObj con), Just (JArr args)) ->
          case lookup (canonicalIdent con) table of
            Just raw
              | show (length args) /= raw ->
                  ["R-CON: con rhs has " ++ show (length args) ++ " args but table rep_arity is " ++ raw]
            _ -> []
        _ -> []

checkConst :: [(String, JVal)] -> String -> String -> Verdict -> Verdict
checkConst top name want next =
  case lookup name top of
    Just (JStr got) | got == want -> next
    _ -> Fail ("R-TOP: wrong value for field: " ++ name)

checkVersion :: [(String, JVal)] -> Verdict -> Verdict
checkVersion top next =
  case lookup "version" top of
    Just (JStr v) | v `elem` ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"] -> next
    _ -> Fail "R-TOP: wrong value for field: version"

-- | Apply one envelope-section rule to an R-TOP-admitted field.
-- A violation is a 'Fail'; the field is always present here.
ruleField :: String -> [(String, JVal)] -> String -> (JVal -> Either String ()) -> Verdict -> Verdict
ruleField rule top name check next =
  case lookup name top of
    Just v ->
      case check v of
        Left err -> Fail (rule ++ ": " ++ err)
        Right () -> next
    Nothing -> Fail ("R-TOP: missing field: " ++ name)

-- | Envelope section rules: R-IFACE, R-PROD, R-PROF, R-OPT, R-REQ,
-- R-EXT, R-TYC, R-CON, ending in the given R-BIND verdict.
checkEnvelope :: [(String, JVal)] -> Verdict -> Verdict
checkEnvelope top next =
  ruleField "R-IFACE" top "interface" checkInterface
    (ruleField "R-PROD" top "producer" checkProducer
      (ruleField "R-PROF" top "profile" checkProfile
        (ruleField "R-OPT" top "opt" checkOpt
          (ruleField "R-OPT" top "opt_flags" checkOptFlags
            (ruleField "R-REQ" top "requires" checkRequires
              (ruleField "R-EXT" top "externals" checkExternals
                (ruleField "R-TYC" top "tycons" checkTycons
                  (ruleField "R-CON" top "constructors" checkConstructors
                    next))))))))

-- | Closed-object key discipline (schema @additionalProperties: false@
-- plus @required@): every required key present, no other key admitted.
closedKeys :: [String] -> [String] -> [(String, JVal)] -> Either String ()
closedKeys required optional kvs = do
  let names = map fst kvs
  mapM_ (requireName names) required
  case filter (`notElem` (required ++ optional)) names of
    (k : _) -> Left ("unexpected key: " ++ k)
    [] -> Right ()

-- | Required-key probe over one key-name pass: the names are computed
-- once by 'closedKeys' instead of once per required key.
requireName :: [String] -> String -> Either String ()
requireName names k
  | k `elem` names = Right ()
  | otherwise = Left ("missing key: " ++ k)

getKey :: String -> [(String, JVal)] -> Either String JVal
getKey k kvs =
  case lookup k kvs of
    Just v -> Right v
    Nothing -> Left ("missing key: " ++ k)

-- | Schema @$defs\/name@ (@minLength: 1@).
checkName :: JVal -> Either String ()
checkName (JStr s) | not (null s) = Right ()
checkName _ = Left "expected a non-empty string"

-- | Plain string (schema @type: string@, no minimum).
checkString :: JVal -> Either String ()
checkString (JStr _) = Right ()
checkString _ = Left "expected a string"

-- | Schema @properties.interface.hash@ (@pattern: ^[0-9a-f]{32}$@).
checkHash :: JVal -> Either String ()
checkHash (JStr s) | isHash32 s = Right ()
checkHash _ = Left "expected a 32-character lowercase hex hash"

isHash32 :: String -> Bool
isHash32 s = length s == 32 && all (`elem` "0123456789abcdef") s

-- | R-IFACE (schema @properties.interface@).
checkInterface :: JVal -> Either String ()
checkInterface (JObj kvs) = do
  closedKeys ["hash", "imports"] [] kvs
  getKey "hash" kvs >>= checkHash
  imports <- getKey "imports" kvs
  case imports of
    JArr items -> mapM_ checkImport items
    _ -> Left "imports is not an array"
checkInterface _ = Left "interface is not an object"

checkImport :: JVal -> Either String ()
checkImport (JObj kvs) = do
  closedKeys ["hash", "module"] [] kvs
  getKey "hash" kvs >>= checkHash
  getKey "module" kvs >>= checkName
checkImport _ = Left "import entry is not an object"

-- | R-PROD (schema @properties.producer@: closed, string
-- @frontend@ and @ghc@).
checkProducer :: JVal -> Either String ()
checkProducer (JObj kvs) = do
  closedKeys ["frontend", "ghc"] [] kvs
  getKey "frontend" kvs >>= checkString
  getKey "ghc" kvs >>= checkString
checkProducer _ = Left "producer is not an object"

-- | R-PROF (schema @properties.profile@: closed; @jstg_abi@ enum,
-- @machine_model@ const, @word_bits@ const).
checkProfile :: JVal -> Either String ()
checkProfile (JObj kvs) = do
  closedKeys ["jstg_abi", "machine_model", "profile_id", "source_profile", "word_bits"] [] kvs
  abi <- getKey "jstg_abi" kvs
  case abi of
    JStr a | a `elem` ["jstg-2.0-draft", "jstg-2.1-draft", "jstg-2.2-draft", "jstg-2.3-draft"] -> Right ()
    _ -> Left "jstg_abi is not a known draft"
  machine <- getKey "machine_model" kvs
  case machine of
    JStr "jvm64" -> Right ()
    _ -> Left "machine_model is not jvm64"
  getKey "profile_id" kvs >>= checkString
  getKey "source_profile" kvs >>= checkString
  bits <- getKey "word_bits" kvs
  case bits of
    JNum "64" -> Right ()
    _ -> Left "word_bits is not 64"
checkProfile _ = Left "profile is not an object"

-- | R-OPT, @opt@ half (schema @properties.opt@: string).
checkOpt :: JVal -> Either String ()
checkOpt (JStr _) = Right ()
checkOpt _ = Left "opt is not a string"

-- | Collect a string array's members.
strMembers :: JVal -> Either String [String]
strMembers (JArr xs) = mapM strMember xs
  where
    strMember (JStr s) = Right s
    strMember _ = Left "expected an array of strings"
strMembers _ = Left "expected an array"

-- | R-OPT, @opt_flags@ half (schema @properties.opt_flags@:
-- string items plus @uniqueItems: true@).
checkOptFlags :: JVal -> Either String ()
checkOptFlags v = do
  members <- strMembers v
  case findDup members of
    Just d -> Left ("duplicate opt_flags entry (uniqueItems): " ++ d)
    Nothing -> Right ()

-- | Schema @properties.requires@ item vocabulary.
reqFeatures :: [String]
reqFeatures =
  [ "bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec" ]

-- | R-REQ (schema @properties.requires@: @enum@ items plus
-- @uniqueItems: true@).
checkRequires :: JVal -> Either String ()
checkRequires v = do
  members <- strMembers v
  mapM_ checkFeature members
  case findDup members of
    Just d -> Left ("duplicate requires entry (uniqueItems): " ++ d)
    Nothing -> Right ()
  where
    checkFeature f
      | f `elem` reqFeatures = Right ()
      | otherwise = Left ("unknown requires feature: " ++ f)

-- | Schema @$defs\/nat@ (@integer@, 0..2147483647) over raw JSON
-- number text: canonical digits only, so @1.0@\/@1e2@\/@-0@ fail.
checkNat :: JVal -> Either String ()
checkNat (JNum raw)
  | isNatText raw && length raw <= 10 && natValue raw <= 2147483647 = Right ()
checkNat _ = Left "expected a nat (integer 0..2147483647)"

-- | Schema @$defs\/tag@ (@integer@, 1..2147483647).
checkTag :: JVal -> Either String ()
checkTag (JNum raw)
  | isNatText raw && length raw <= 10 && natValue raw >= 1 && natValue raw <= 2147483647 = Right ()
checkTag _ = Left "expected a tag (integer 1..2147483647)"

isNatText :: String -> Bool
isNatText "0" = True
isNatText (c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
isNatText _ = False

natValue :: String -> Integer
natValue = strictLeft (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0

-- | Total strict left fold (replaces the former bare qualified strict fold).
-- Explicit strict recursion with complete '[]' / '(:)' patterns;
-- values are byte-identical on every input.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : rest) =
      let acc' = f acc x
      in acc' `seq` go acc' rest

-- | Schema @$defs\/ns@.
checkNs :: JVal -> Either String ()
checkNs (JStr n) | n `elem` ["v", "d", "t", "tv", "f"] = Right ()
checkNs _ = Left "expected an ns member (v/d/t/tv/f)"

-- | Schema @$defs\/globalBinding@ (closed; @parent@ optional).
checkGlobalBinding :: JVal -> Either String ()
checkGlobalBinding (JObj kvs) = do
  closedKeys ["entity", "module", "name", "ns", "unit"] ["parent"] kvs
  checkBindingHead "binding" kvs
  case lookup "parent" kvs of
    Just v -> checkString v
    Nothing -> Right ()
checkGlobalBinding _ = Left "expected a global binding object"

-- | Shared @entity@\/@module@\/@name@\/@ns@\/@unit@ head check with a
-- fixed @entity@ const (schema @$defs\/globalBinding@ head).
checkBindingHead :: String -> [(String, JVal)] -> Either String ()
checkBindingHead entity kvs = do
  ent <- getKey "entity" kvs
  case ent of
    JStr e | e == entity -> Right ()
    _ -> Left "wrong entity const"
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  getKey "ns" kvs >>= checkNs

-- | Schema @$defs\/tyconIdentity@ (@entity@ tycon, @ns@ t).
checkTyconIdentity :: JVal -> Either String ()
checkTyconIdentity (JObj kvs) = do
  closedKeys ["entity", "module", "name", "ns", "unit"] [] kvs
  ent <- getKey "entity" kvs
  case ent of
    JStr "tycon" -> Right ()
    _ -> Left "wrong entity const"
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  ns <- getKey "ns" kvs
  case ns of
    JStr "t" -> Right ()
    _ -> Left "tycon ns is not t"
checkTyconIdentity _ = Left "expected a tycon identity object"

-- | Schema @$defs\/constructorIdentity@ (@entity@ constructor, @ns@ d).
checkConstructorIdentity :: JVal -> Either String ()
checkConstructorIdentity (JObj kvs) = do
  closedKeys ["entity", "module", "name", "ns", "unit"] [] kvs
  ent <- getKey "entity" kvs
  case ent of
    JStr "constructor" -> Right ()
    _ -> Left "wrong entity const"
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  ns <- getKey "ns" kvs
  case ns of
    JStr "d" -> Right ()
    _ -> Left "constructor ns is not d"
checkConstructorIdentity _ = Left "expected a constructor identity object"

-- | Schema @$defs\/reps@ container (members via R-REPS).
checkRepsArray :: JVal -> Either String ()
checkRepsArray (JArr xs) = mapM_ checkRep xs
checkRepsArray _ = Left "reps is not an array"

-- | R-EXT (schema @properties.externals@ items
-- @$defs\/externalEntry@: closed, @oneOf@-free optionals).
checkExternals :: JVal -> Either String ()
checkExternals (JArr items) = mapM_ checkExternalEntry items
checkExternals _ = Left "externals is not an array"

checkExternalEntry :: JVal -> Either String ()
checkExternalEntry (JObj kvs) = do
  closedKeys ["arity", "details", "id", "lf"] ["reps", "dead_end"] kvs
  getKey "id" kvs >>= checkGlobalBinding
  getKey "arity" kvs >>= checkNat
  lf <- getKey "lf" kvs
  case lf of
    JStr l | l `elem` ["function", "thunk", "constructor", "unknown", "unlifted", "let-no-escape", "absent"] -> Right ()
    _ -> Left "unknown external lf"
  details <- getKey "details" kvs
  case details of
    JStr d | d `elem` ["con-worker", "con-wrapper", "record-selector", "class-op", "primop", "foreign", "other"] -> Right ()
    _ -> Left "unknown external details"
  case lookup "reps" kvs of
    Just v -> checkRepsArray v
    Nothing -> Right ()
  case lookup "dead_end" kvs of
    Just (JBool True) -> Right ()
    Just _ -> Left "dead_end is not const true"
    Nothing -> Right ()
checkExternalEntry _ = Left "external entry is not an object"

-- | R-TYC (schema @properties.tycons@ items @$defs\/tyconEntry@).
checkTycons :: JVal -> Either String ()
checkTycons (JArr items) = mapM_ checkTyconEntry items
checkTycons _ = Left "tycons is not an array"

checkTyconEntry :: JVal -> Either String ()
checkTyconEntry (JObj kvs) = do
  closedKeys ["constructors", "id"] [] kvs
  getKey "id" kvs >>= checkTyconIdentity
  ctors <- getKey "constructors" kvs
  case ctors of
    JArr items -> mapM_ checkTyconCtor items
    _ -> Left "tycon constructors is not an array"
checkTyconEntry _ = Left "tycon entry is not an object"

checkTyconCtor :: JVal -> Either String ()
checkTyconCtor (JObj kvs) = do
  closedKeys ["id", "tag"] [] kvs
  getKey "id" kvs >>= checkConstructorIdentity
  getKey "tag" kvs >>= checkTag
checkTyconCtor _ = Left "tycon constructor ref is not an object"

-- | R-CON (schema @properties.constructors@ items
-- @$defs\/constructorEntry@ with @oneOf@: exactly one of
-- @field_reps@, @unboxed@).
checkConstructors :: JVal -> Either String ()
checkConstructors (JArr items) = mapM_ checkConstructorEntry items
checkConstructors _ = Left "constructors is not an array"

checkConstructorEntry :: JVal -> Either String ()
checkConstructorEntry (JObj kvs) = do
  closedKeys ["id", "rep_arity", "tag", "tycon"] ["field_reps", "unboxed"] kvs
  getKey "id" kvs >>= checkConstructorIdentity
  getKey "rep_arity" kvs >>= checkNat
  getKey "tag" kvs >>= checkTag
  getKey "tycon" kvs >>= checkTyconIdentity
  let hasFields = "field_reps" `elem` map fst kvs
      hasUnboxed = "unboxed" `elem` map fst kvs
  case (hasFields, hasUnboxed) of
    (True, False) ->
      case lookup "field_reps" kvs of
        Just v -> checkRepsArray v
        Nothing -> Left "missing key: field_reps"
    (False, True) ->
      case lookup "unboxed" kvs of
        Just (JStr u) | u == "tuple" || u == "sum" -> Right ()
        _ -> Left "unboxed is not tuple/sum"
    _ -> Left "constructor entry needs exactly one of field_reps, unboxed"
checkConstructorEntry _ = Left "constructor entry is not an object"

-- | A rule refusal ('Bad') versus a shape outside the implemented
-- rule set ('Out', reported as 'Uncovered', never a pass).
data Issue = Bad String | Out String
  deriving (Eq, Show)

-- | R-BIND: check every @bindings@ element; returns the collected
-- top-level binder identities (canonical full identities, not bare
-- names). Unknown item or @rhs@ kinds are outside the rule set:
-- 'Uncovered', never a pass.
checkItems :: [JVal] -> Either Verdict [String]
checkItems = go []
  where
    go acc [] = Right (reverse acc)
    go acc (v : vs) =
      case itemNames v of
        Left (Out u) -> Left (Uncovered u)
        Left (Bad err) -> Left (Fail err)
        Right names -> go (names ++ acc) vs

itemNames :: JVal -> Either Issue [String]
itemNames (JObj kvs) =
  case lookup "kind" kvs of
    Just (JStr "bind") -> bindNames kvs
    Just (JStr "string") -> stringName kvs
    Just (JStr k) -> Left (Out ("outside rule set: bindings item kind: " ++ k))
    _ -> Left (Bad "R-BIND: bindings item has no string kind")
itemNames _ = Left (Bad "R-BIND: bindings item is not an object")

bindNames :: [(String, JVal)] -> Either Issue [String]
bindNames kvs =
  case (lookup "binds" kvs, lookup "rec" kvs) of
    (Just (JArr binds), Just (JBool recursive))
      | null binds -> Left (Bad "R-BIND: bind item has empty binds")
      | not recursive && length binds /= 1 ->
          Left (Bad ("V5.1: a non-recursive group has exactly one BIND, not " ++ show (length binds)))
      | otherwise -> mapM bindEntryName binds
    (Just (JArr _), _) -> Left (Bad "R-BIND: bind item rec is not boolean")
    _ -> Left (Bad "R-BIND: bind item needs binds array and rec")

bindEntryName :: JVal -> Either Issue String
bindEntryName (JObj kvs) =
  case (lookup "binder" kvs, lookup "rhs" kvs) of
    (Just (JObj binder), Just (JObj rhs)) ->
      case (topBinderName binder, checkRhsKind rhs) of
        (Left err, _) -> Left (Bad err)
        (_, Left issue) -> Left issue
        (Right name, Right ()) -> Right name
    _ -> Left (Bad "R-BIND: bind entry needs binder and rhs objects")
bindEntryName _ = Left (Bad "R-BIND: bind entry is not an object")

stringName :: [(String, JVal)] -> Either Issue [String]
stringName kvs =
  case (lookup "binder" kvs, lookup "bytes" kvs) of
    (Just (JObj binder), Just (JStr _)) ->
      case topBinderName binder of
        Left err -> Left (Bad err)
        Right name -> Right [name]
    _ -> Left (Bad "R-BIND: string item needs binder object and bytes string")

-- | R-BIND binder shape + R-REPS check of its @reps@.
topBinderName :: [(String, JVal)] -> Either String String
topBinderName binder =
  case (lookup "exported" binder, lookup "id" binder, lookup "reps" binder) of
    (Just (JBool _), Just (JObj ident), Just (JArr reps)) -> do
      name <- binderIdName ident
      mapM_ checkRep reps
      Right name
    _ -> Left "R-BIND: binder needs exported boolean, id object, reps array"

-- | Canonical full binder identity for R-DUP: the whole id object
-- with sorted keys, rendered deterministically. String equality here
-- is whole-id-object equality (the 'BinderValidate' @ordered@ notion):
-- every present field must agree, so a wrapper differing only in
-- @module@ (e.g. @:Main@ vs @M@ under the same @name@) is NOT a
-- duplicate. The bare @name@ alone must never decide duplication.
binderIdName :: [(String, JVal)] -> Either String String
binderIdName ident =
  case lookup "name" ident of
    Just (JStr n) | not (null n) -> Right (canonicalIdent ident)
    _ -> Left "R-BIND: binder id needs a non-empty name string"

canonicalIdent :: [(String, JVal)] -> String
canonicalIdent fields = show (JObj (sortOn fst fields))

checkRhsKind :: [(String, JVal)] -> Either Issue ()
checkRhsKind rhs =
  case lookup "kind" rhs of
    Just (JStr "closure") -> checkClosure rhs
    Just (JStr "con") -> checkConRhs rhs
    Just (JStr k) -> Left (Out ("outside rule set: rhs kind: " ++ k))
    _ -> Left (Bad "R-BIND: rhs has no string kind")

-- | Lift a rule refusal into the item-shape domain.
bad :: Either String a -> Either Issue a
bad = either (Left . Bad) Right

-- | Membership in a closed string vocabulary.
checkEnum :: String -> [String] -> JVal -> Either String ()
checkEnum _ vocab (JStr s) | s `elem` vocab = Right ()
checkEnum msg _ _ = Left msg

-- | Schema @$defs\/closure@ @update@ enum.
closureUpdates :: [String]
closureUpdates = ["reentrant", "updatable", "single-entry", "jumped-to"]

-- | Schema @$defs\/ccs@ enum (shared by closure and con rhs).
ccsValues :: [String]
ccsValues = ["current", "dont-care", "caf", "singleton"]

-- | Schema @$defs\/tickKind@ enum.
tickKinds :: [String]
tickKinds = ["prof", "hpc", "breakpoint", "source"]

-- | R-CLOSURE (schema @$defs\/closure@).
checkClosure :: [(String, JVal)] -> Either Issue ()
checkClosure rhs = bad $ do
  closedKeys ["args", "body", "ccs", "free", "kind", "update"] ["type_reps", "dead_end"] rhs
  getKey "update" rhs >>= checkEnum "unknown closure update" closureUpdates
  getKey "ccs" rhs >>= checkEnum "unknown closure ccs" ccsValues
  args <- getKey "args" rhs
  case args of
    JArr _ -> Right ()
    _ -> Left "closure args is not an array"
  free <- getKey "free" rhs
  case free of
    JArr _ -> Right ()
    _ -> Left "closure free is not an array"
  body <- getKey "body" rhs
  case body of
    JObj _ -> Right ()
    _ -> Left "closure body is not an object"
  case lookup "type_reps" rhs of
    Just v -> checkRepsArray v
    Nothing -> Right ()
  case lookup "dead_end" rhs of
    Just (JBool True) -> Right ()
    Just _ -> Left "dead_end is not const true"
    Nothing -> Right ()

-- | R-CONRHS (schema @$defs\/conRhs@).
checkConRhs :: [(String, JVal)] -> Either Issue ()
checkConRhs rhs = bad $ do
  closedKeys ["args", "ccs", "con", "kind"] ["ticks"] rhs
  getKey "ccs" rhs >>= checkEnum "unknown con ccs" ccsValues
  con <- getKey "con" rhs
  case con of
    JObj _ -> Right ()
    _ -> Left "con is not an object"
  args <- getKey "args" rhs
  case args of
    JArr _ -> Right ()
    _ -> Left "con args is not an array"
  case lookup "ticks" rhs of
    Just (JArr ts)
      | null ts -> Left "con ticks is empty (minItems 1)"
      | otherwise -> mapM_ (checkEnum "unknown tick kind" tickKinds) ts
    Just _ -> Left "con ticks is not an array"
    Nothing -> Right ()

-- | R-REPS vocabulary membership (schema @$defs\/rep@ pattern,
-- including @vec:N:T@).
checkRep :: JVal -> Either String ()
checkRep (JStr r) | validRep r = Right ()
checkRep (JStr r) = Left ("R-REPS: bad rep: " ++ r)
checkRep _ = Left "R-REPS: rep is not a string"

validRep :: String -> Bool
validRep r | r `elem` baseReps = True
validRep ('v' : 'e' : 'c' : ':' : rest) = validVec rest
validRep _ = False

baseReps :: [String]
baseReps =
  [ "lifted", "unlifted", "boxed"
  , "int", "int8", "int16", "int32", "int64"
  , "word", "word8", "word16", "word32", "word64"
  , "addr", "float", "double"
  ]

validVec :: String -> Bool
validVec s =
  case break (== ':') s of
    (n, ':' : t) -> validNat n && t `elem` vecTypes
    _ -> False

vecTypes :: [String]
vecTypes =
  [ "int8", "int16", "int32", "int64"
  , "word8", "word16", "word32", "word64"
  , "float", "double"
  ]

-- | Canonical non-negative decimal: @0@ or @[1-9][0-9]*@.
validNat :: String -> Bool
validNat "0" = True
validNat (c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
validNat _ = False

-- | Duplicate top-level binder identities: NO contract rule (the
-- schema's @uniqueItems@ covers only @opt_flags@ and @requires@), so
-- this is 'Uncovered', never a pass or a slice-level fail. Comparison
-- is over canonical full identities (every id field must agree);
-- sharing a bare @name@ across distinct identities is not a duplicate.
-- True full-identity duplicates still refuse here.
checkNames :: [String] -> Verdict
checkNames names =
  case findDup names of
    Just d -> Uncovered ("duplicate top-level binding name (no schema rule): " ++ d)
    Nothing -> Pass

-- Note [W169 strict key-scan scale]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Five second-checker modules (Header/Literal/Metadata/Table/Schema
-- validate) probed each object's key list with
-- @length ks == length (nub ks)@: a quadratic 'elem' walk per object, so
-- one in-contract object with tens of thousands of keys cost O(k^2)
-- before any real refusal.  They now share 'hasDuplicateKeys' (one sort
-- plus one adjacent pass, O(k log k)).  The boolean answer is identical
-- to the 'nub' form on every input, so verdicts and needles are
-- unchanged; only CPU time moves.  Same contract as the W163 'findDup'
-- fix below and the B3 'FeatureValidate' probe.

-- | True iff some key occurs twice; O(k log k).
-- See Note [W169 strict key-scan scale].
hasDuplicateKeys :: [String] -> Bool
hasDuplicateKeys names = any (uncurry (==)) (zip sorted (drop 1 sorted))
  where
    sorted = sort names

-- Note [W163 duplicate-binder scale]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'findDup' used to compare every member against every earlier member
-- (a quadratic seen-list walk), so duplicate detection over a large
-- in-contract document cost O(n^2) visits: 8000 distinct top-level
-- bindings spent ~1.6 s and 16000 spent ~6.6 s in R-DUP alone (the
-- shared R-OPT and R-REQ legs paid the same walk), turning tens of
-- thousands of bindings -- far below the 'BoundedInput' byte cap --
-- into a minutes-long hang instead of a prompt pass or refusal.
-- The replacement tags each member with its traversal index, sorts
-- stably by member (equal members keep ascending indices), and scans
-- the runs once: the first duplicate in traversal order is exactly
-- the duplicated member whose SECOND occurrence index is smallest,
-- so the reported member (and its verdict message) is identical to
-- the old walk on every input. Only CPU time changes.
-- See Note [W163 duplicate-binder scale] in ValidateCheck.
findDup :: [String] -> Maybe String
findDup members =
  fmap snd (bestSecond Nothing (sortOn fst (zip members [(0 :: Int) ..])))
  where
    bestSecond :: Maybe (Int, String) -> [(String, Int)] -> Maybe (Int, String)
    bestSecond best [] = best
    bestSecond best ((name, _) : tagged) =
      let (second, rest) = secondInRun name tagged
      in bestSecond (tighter best second name) rest
    secondInRun :: String -> [(String, Int)] -> (Maybe Int, [(String, Int)])
    secondInRun name tagged =
      case span ((== name) . fst) tagged of
        ([], rest) -> (Nothing, rest)
        ((_, second) : _, rest) -> (Just second, rest)
    tighter :: Maybe (Int, String) -> Maybe Int -> String -> Maybe (Int, String)
    tighter best Nothing _ = best
    tighter Nothing (Just second) name = Just (second, name)
    tighter (Just (first, firstName)) (Just second) name
      | second < first = Just (second, name)
      | otherwise = Just (first, firstName)
