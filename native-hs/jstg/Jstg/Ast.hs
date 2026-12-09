-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Structured compiler data for normalized JSTG 2.2/2.3 (JSTG-V2 sections 3-9).
-- This decoder is NOT admission: callers retain bounded UTF-8 input,
-- canonical/schema/profile/scope/table/representation validation through the
-- existing FullValidation API. Nothing here executes or lowers a program.
module Jstg.Ast
  ( AstDoc (..), AstIdent (..), Entity (..), AstRep (..), AstBinder (..)
  , AstItem (..), AstBind (..), AstRhs (..), AstExpr (..), AstArg (..)
  , AstLiteral (..), AstOperation (..), AstAltType (..), AstAlt (..)
  , AstAltCon (..), AstConstructor (..), ConstructorLayout (..)
  , AstTycon (..), AstExternal (..), readAstDoc
  , AstEnvelope (..), defaultAstEnvelope, bootArchiveAstEnvelope
  , readAstDocWithEnvelope
  ) where

import Control.Monad (foldM, unless)
import Data.List (sort)
import Jstg.Json (JVal (..))

data Entity = BindingEntity | ConstructorEntity | TyconEntity deriving (Eq, Show)

-- | No namespace rewriting or short-name key. Missing ord/parent remain
-- distinct from ord 0/parent "". Unit/module presence distinguishes locals.
data AstIdent = AstIdent
  { identEntity :: Entity, identUnit :: Maybe String, identModule :: Maybe String
  , identNamespace :: String, identName :: String, identParent :: Maybe String
  , identOrdinal :: Maybe Integer
  } deriving (Eq, Show)

-- | Exact scalar or vec:N:E spelling. A vector count is not narrowed to a
-- host Int; representation interpretation remains a later compiler pass.
newtype AstRep = AstRep { repSpelling :: String } deriving (Eq, Show)

data AstBinder = AstBinder
  { binderIdent :: AstIdent, binderReps :: [AstRep]
  , binderExported :: Maybe Bool
  } deriving (Eq, Show)

data AstDoc = AstDoc
  { astVersion :: String, astUnit :: String, astModule :: String
  , astHeader :: [(String, JVal)]
  , astItems :: [AstItem], astConstructors :: [AstConstructor]
  , astTycons :: [AstTycon], astExternals :: [AstExternal]
  } deriving (Eq, Show)

data AstItem = AstBindGroup Bool [AstBind] | AstString AstBinder String deriving (Eq, Show)
data AstBind = AstBind AstBinder AstRhs deriving (Eq, Show)
data AstRhs
  = AstClosure
      { closureUpdate :: String, closureCcs :: String, closureFree :: [AstIdent]
      , closureArgs :: [AstBinder], closureBody :: AstExpr
      , closureTypeReps :: Maybe [AstRep], closureDeadEnd :: Maybe Bool }
  | AstConRhs String AstIdent [AstArg] (Maybe [String])
  deriving (Eq, Show)

data AstExpr
  = AstApp AstIdent [AstArg]
  | AstLit AstLiteral
  | AstCon AstIdent [AstArg] [[AstRep]]
  | AstOp AstOperation [AstArg] [AstRep] (Maybe AstIdent)
  | AstCase AstExpr AstBinder AstAltType [AstAlt]
  | AstLet Bool [AstBind] AstExpr
  | AstLetNoEscape Bool [AstBind] AstExpr
  | AstTick String AstExpr
  deriving (Eq, Show)

data AstArg = AstVar AstIdent | AstLitArg AstLiteral deriving (Eq, Show)
data AstLiteral
  = NumberLiteral String String | CharLiteral String | StringLiteral String
  | NullAddrLiteral | FloatBits String | DoubleBits String
  | RubbishLiteral [AstRep] | LabelLiteral String String
  deriving (Eq, Show)
data AstOperation
  = PrimOp String | PrimCall String String
  | ForeignDynamic String String | ForeignStatic String String String Bool
  deriving (Eq, Show)
data AstAltType = PolyAlt | MultiAlt Integer | AlgAlt AstIdent | PrimAlt AstRep
  deriving (Eq, Show)
data AstAltCon = DefaultAlt | DataAlt AstIdent | LitAlt AstLiteral deriving (Eq, Show)
data AstAlt = AstAlt AstAltCon [AstBinder] AstExpr deriving (Eq, Show)
data ConstructorLayout = FieldReps [AstRep] | UnboxedLayout String deriving (Eq, Show)
data AstConstructor = AstConstructor AstIdent AstIdent Integer Integer ConstructorLayout
  deriving (Eq, Show)
data AstTycon = AstTycon AstIdent [(AstIdent, Integer)] deriving (Eq, Show)
data AstExternal = AstExternal AstIdent Integer String String (Maybe [AstRep]) (Maybe Bool)
  deriving (Eq, Show)

-- | Finite decoder envelope: hard caps on admitted tree nodes, decoded
-- key\/string characters, container nesting depth, and container width.
-- Every bound is finite; exceeding any bound is refused deterministically.
data AstEnvelope = AstEnvelope
  { envMaxNodes :: !Int
  , envMaxChars :: !Int
  , envMaxDepth :: !Int
  , envMaxWidth :: !Int
  } deriving (Eq, Show)

-- | Default envelope: the canonical preflight bounds (see
-- Note [Pixel JSTG bounds] in BoundedInput, Note [Sequential
-- statement chains and container depth] and Note [Canonical
-- validation bounds] in CanonicalValidate), so 'readAstDoc' admits
-- whatever the preflight admits up to 131072 entries per container,
-- and refuses whatever it refuses on depth.
-- The 131072 width mirrors the preflight's 131072-commas cap: a
-- 131072-entry all-scalar container costs 131072 fuel against the
-- 262144 budget, so width binds before fuel on single-container
-- extremes and no valid 131072-element container false-exhausts
-- (a 64-arm @CmmSwitchTest64@-scale switch costs hundreds of fuel;
-- a 12.4 MB @GHC.Internal.Classes@-scale document exceeds the 4MiB
-- text cap first and routes to the boot-archive envelope below,
-- never to fuel exhaustion here). The decoder counts entries where
-- the preflight counts commas: both caps are 131072, so they agree
-- on every document up to 131072 entries; a 131073-entry scalar
-- container is the single documented edge the preflight admits and
-- the decoder refuses fail-closed. Wider or multi-giant documents
-- stay fail-closed under this envelope.
defaultAstEnvelope :: AstEnvelope
defaultAstEnvelope = AstEnvelope
  { envMaxNodes = 262145
  , envMaxChars = 4194304
  , envMaxDepth = 2048
  , envMaxWidth = 131072
  }

-- | Boot-archive envelope: admits all 207 pinned GHC-9.14
-- @.jstg.json@ modules (largest is @GHC.Internal.Classes@ at ~12.4 MB
-- source characters and 18,508 container width) while staying finite in every dimension.
-- The width mirrors the default envelope (see Note [Pixel JSTG
-- bounds] in BoundedInput) so both gates agree up to 131072 entries.
bootArchiveAstEnvelope :: AstEnvelope
bootArchiveAstEnvelope = AstEnvelope
  { envMaxNodes = 2097152
  , envMaxChars = 33554432
  , envMaxDepth = 1024
  , envMaxWidth = 131072
  }

-- | Accepts 2.2-draft and 2.3-draft only. All root fields are retained,
-- either modeled or explicitly opaque header data. Tables stay ordered
-- lists, never lossy maps.
--
-- Note [2.3-draft opt facts are validated and dropped]: the 2.3-draft
-- binds-entry keys @tag_sig@, @one_shot@, @strictness@ and @cpr@ are
-- advisory optimization facts owned by the Java intake (Reader) and the
-- optimizer consumers. This envelope decoder is not an optimizer: it
-- strictly validates their shapes (mirroring the pinned schema and the
-- 2.3-only, fail-closed Reader rule -- facts on a 2.2-draft document
-- refuse as unknown fields) and then drops them, so 2.3-draft documents
-- decode to exactly the AST their fact-free projection would. Dropping
-- validated facts is a sound fallback: no lowering decision reads them.
-- Unknown versions, unknown binding keys and malformed fact values
-- still refuse.
readAstDoc :: JVal -> Either String AstDoc
readAstDoc = readAstDocWithEnvelope defaultAstEnvelope

-- | Envelope-parameterized decoder; identical to 'readAstDoc' under
-- 'defaultAstEnvelope'.
readAstDocWithEnvelope :: AstEnvelope -> JVal -> Either String AstDoc
readAstDocWithEnvelope envelope value = do
  preflight envelope value
  fields <- object "document" topKeys [] value
  format <- field "format" fields >>= string
  version <- field "version" fields >>= string
  unless (format == "jstg" && (version == "2.2-draft" || version == "2.3-draft"))
    (Left "AST reader requires format jstg/version 2.2-draft or 2.3-draft")
  modFields <- field "module" fields >>= object "module" ["unit", "name"] []
  unit <- field "unit" modFields >>= nonempty
  modName <- field "name" modFields >>= nonempty
  items <- field "bindings" fields >>= arrayOf (readItem version)
  constructors <- field "constructors" fields >>= arrayOf readConstructor
  tycons <- field "tycons" fields >>= arrayOf readTycon
  externals <- field "externals" fields >>= arrayOf readExternal
  let modeled = ["module", "bindings", "constructors", "tycons", "externals"]
  Right (AstDoc version unit modName (filter (\(key, _) -> key `notElem` modeled) fields)
    items constructors tycons externals)
  where
    topKeys = ["bindings", "constructors", "externals", "format", "interface", "module"
      , "opt", "opt_flags", "producer", "profile", "requires", "tycons", "version"]

-- Defense before recursive conversion, not a replacement parser/validator.
-- Canonical admission permits <=2048 open containers, <=131072 commas
-- per container (see Note [Pixel JSTG bounds] in BoundedInput and
-- Note [Canonical validation bounds] in CanonicalValidate),
-- <=262144 container/comma tokens and <=4MiB source characters. A
-- finite tree then has <=262145 JVal nodes; decoded key/string
-- characters cannot exceed the source length. These derived guards
-- do not narrow that admitted envelope.
preflight :: AstEnvelope -> JVal -> Either String ()
preflight envelope root =
  walk (envMaxNodes envelope) (envMaxChars envelope) [(0 :: Int, root)]
  where
    walk :: Int -> Int -> [(Int, JVal)] -> Either String ()
    walk _ _ [] = Right ()
    walk fuel chars ((depth, value) : pending)
      | fuel <= 0 = Left "AST decoder node bound exceeded"
      | otherwise = case value of
          JObj fields -> do
            container depth fields
            remaining <- foldM charge chars (map fst fields)
            let names = sort (map fst fields)
            unless (and (zipWith (/=) names (drop 1 names)))
              (Left "duplicated object key in AST input")
            walk (fuel - 1) remaining (map (\(_, v) -> (depth + 1, v)) fields ++ pending)
          JArr values -> do
            container depth values
            walk (fuel - 1) chars (map (\v -> (depth + 1, v)) values ++ pending)
          JStr text -> do
            remaining <- charge chars text
            walk (fuel - 1) remaining pending
          JNum text -> do
            remaining <- charge chars text
            walk (fuel - 1) remaining pending
          _ -> walk (fuel - 1) chars pending
    container depth entries = do
      unless (depth < envMaxDepth envelope) (Left "AST decoder container depth bound exceeded")
      unless (length (take (envMaxWidth envelope + 1) entries) <= envMaxWidth envelope)
        (Left "AST decoder container width bound exceeded")
    charge budget text =
      let count = length (take (budget + 1) text)
      in if count <= budget then Right (budget - count) else Left "AST decoder text bound exceeded"

object :: String -> [String] -> [String] -> JVal -> Either String [(String, JVal)]
object context required optional (JObj fields) = do
  let keys = map fst fields
  unless (all (`elem` keys) required && all (`elem` (required ++ optional)) keys)
    (Left (context ++ ": missing or unknown field"))
  Right fields
object context _ _ _ = Left (context ++ ": expected object")

field :: String -> [(String, JVal)] -> Either String JVal
field key fields = maybe (Left ("missing field: " ++ key)) Right (lookup key fields)

optionalField :: String -> (JVal -> Either String a) -> [(String, JVal)] -> Either String (Maybe a)
optionalField key decode fields = traverse decode (lookup key fields)

string :: JVal -> Either String String
string (JStr value) = Right value
string _ = Left "expected string"
nonempty :: JVal -> Either String String
nonempty value = do
  text <- string value
  if null text then Left "expected nonempty name" else Right text
boolean :: JVal -> Either String Bool
boolean (JBool value) = Right value
boolean _ = Left "expected boolean"
arrayOf :: (JVal -> Either String a) -> JVal -> Either String [a]
arrayOf decode (JArr values) = mapM decode values
arrayOf _ _ = Left "expected array"
enum :: [String] -> JVal -> Either String String
enum choices value = do
  text <- string value
  if text `elem` choices then Right text else Left ("unknown enum value: " ++ text)

decimal :: String -> Bool
decimal "0" = True
decimal (first : rest) = first >= '1' && first <= '9' && all digit rest
decimal _ = False
digit :: Char -> Bool
digit c = c >= '0' && c <= '9'
natural :: JVal -> Either String Integer
natural (JNum text)
  | decimal text && (length text < 10 || length text == 10 && text <= "2147483647") = Right (goNat 0 text)
  where
    -- Total strict tail recursion over the decimal digits (INV-QUAL-004):
    -- both list outcomes are named, the accumulator is 'seq'-forced,
    -- and no partial fold remains.
    goNat :: Integer -> String -> Integer
    goNat acc [] = acc
    goNat acc (d : ds) =
      let acc' = acc * 10 + toInteger (fromEnum d - fromEnum '0')
      in acc' `seq` goNat acc' ds
natural _ = Left "expected natural below 2^31"
tag :: JVal -> Either String Integer
tag value = do
  n <- natural value
  if n > 0 then Right n else Left "constructor tag must be positive"
hex :: Maybe Int -> JVal -> Either String String
hex width value = do
  text <- string value
  unless (all (`elem` "0123456789abcdef") text && even (length text)
    && maybe True (== length text) width) (Left "invalid literal hexadecimal spelling")
  Right text

readIdent :: Entity -> JVal -> Either String AstIdent
readIdent expected value = do
  fields <- object "identity" ["entity", "name", "ns"] ["unit", "module", "parent", "ord"] value
  entityText <- field "entity" fields >>= enum ["binding", "constructor", "tycon"]
  let entity = case entityText of
        "binding" -> BindingEntity
        "constructor" -> ConstructorEntity
        _ -> TyconEntity
  unless (entity == expected) (Left "identity entity differs from its use")
  unit <- optionalField "unit" nonempty fields
  modName <- optionalField "module" nonempty fields
  name <- field "name" fields >>= nonempty
  ns <- field "ns" fields >>= enum ["v", "d", "t", "tv", "f"]
  parent <- optionalField "parent" string fields
  ordinal <- optionalField "ord" natural fields
  unless ((unit == Nothing) == (modName == Nothing)) (Left "identity needs both unit and module")
  unless ((ns == "f") == (parent /= Nothing)) (Left "identity parent is present exactly for namespace f")
  case entity of
    BindingEntity -> unless (unit /= Nothing || ordinal /= Nothing) (Left "local identity needs ord")
    ConstructorEntity -> unless (unit /= Nothing && ordinal == Nothing && ns == "d") (Left "invalid constructor identity")
    TyconEntity -> unless (unit /= Nothing && ordinal == Nothing && ns == "t") (Left "invalid tycon identity")
  Right (AstIdent entity unit modName ns name parent ordinal)

readBinder :: Bool -> JVal -> Either String AstBinder
readBinder top value = do
  fields <- object "binder" (["id", "reps"] ++ if top then ["exported"] else []) [] value
  identity <- field "id" fields >>= readIdent BindingEntity
  unless ((identUnit identity /= Nothing) == top) (Left "binder identity has wrong local/top-level scope")
  reps <- field "reps" fields >>= readReps
  exported <- optionalField "exported" boolean fields
  Right (AstBinder identity reps exported)

readRep :: JVal -> Either String AstRep
readRep value = do
  text <- string value
  let scalar = ["lifted", "unlifted", "boxed", "int", "int8", "int16", "int32", "int64"
        , "word", "word8", "word16", "word32", "word64", "addr", "float", "double"]
      elements = ["int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64", "float", "double"]
      vector = case break (== ':') text of
        ("vec", ':' : more) -> case break (== ':') more of
          (count, ':' : element) -> decimal count && element `elem` elements
          _ -> False
        _ -> False
  if text `elem` scalar || vector then Right (AstRep text) else Left ("unknown representation: " ++ text)
readReps :: JVal -> Either String [AstRep]
readReps = arrayOf readRep

readItem :: String -> JVal -> Either String AstItem
readItem version value = do
  kind <- discriminator "kind" value
  case kind of
    "bind" -> do
      fields <- object "bind item" ["kind", "rec", "binds"] [] value
      rec <- field "rec" fields >>= boolean
      binds <- field "binds" fields >>= arrayOf (readBind version True)
      groupSize rec binds
      Right (AstBindGroup rec binds)
    "string" -> do
      fields <- object "string item" ["kind", "binder", "bytes"] [] value
      AstString <$> (field "binder" fields >>= readBinder True) <*> (field "bytes" fields >>= hex Nothing)
    _ -> Left ("unknown binding item kind: " ++ kind)

readBind :: String -> Bool -> JVal -> Either String AstBind
readBind version top value = do
  fields <- object "binding" ["binder", "rhs"] (optFactKeys version) value
  checkOptFacts version fields
  AstBind <$> (field "binder" fields >>= readBinder top)
    <*> (field "rhs" fields >>= readRhs version)

-- | Optional binds-entry keys by document version. The W17-1 2.3-draft
-- optimization facts are advisory data owned by the Java intake and the
-- optimizer consumers; older documents refuse them as unknown fields.
optFactKeys :: String -> [String]
optFactKeys version
  | version == "2.3-draft" = ["tag_sig", "one_shot", "strictness", "cpr"]
  | otherwise = []

-- | Strict W17-1 fact validation, then drop (see Note [2.3-draft opt
-- facts are validated and dropped]). Shapes mirror the pinned schema
-- and the fail-closed Reader rule: 2.3-only, tag_sig/cpr enums,
-- one_shot booleans and strictness tokens with one entry per closure
-- formal on closure RHS only. The decoded 'AstBind' carries no fact
-- fields: no lowering decision reads them.
checkOptFacts :: String -> [(String, JVal)] -> Either String ()
checkOptFacts version fields
  | not (any (`elem` factKeys) (map fst fields)) = Right ()
  | version /= "2.3-draft" =
      Left "optimization facts (tag_sig/one_shot/strictness/cpr) need version 2.3-draft"
  | otherwise = do
      rhs <- field "rhs" fields
      mapM_ (checkFact rhs) fields
  where
    factKeys = ["tag_sig", "one_shot", "strictness", "cpr"]
    checkFact _ ("tag_sig", value) = enum tagSigValues value >> Right ()
    checkFact _ ("cpr", value) = enum ["none", "flat_con"] value >> Right ()
    checkFact entry ("one_shot", value) =
      checkArgFacts "one_shot" entry value (\flag -> boolean flag >> Right ())
    checkFact entry ("strictness", value) =
      checkArgFacts "strictness" entry value (\tok -> enum ["S", "L", "A"] tok >> Right ())
    checkFact _ _ = Right ()

-- | Element-wise check plus the closure-arity coupling: the list must
-- ride a closure RHS with exactly one entry per formal.
checkArgFacts :: String -> JVal -> JVal -> (JVal -> Either String ()) -> Either String ()
checkArgFacts key rhs value checkElt = do
  items <- case value of
    JArr entries -> Right entries
    _ -> Left (key ++ " holds an array")
  nargs <- case closureArity rhs of
    Left _ -> Left (key ++ " needs a closure RHS")
    Right count -> Right count
  mapM_ checkElt items
  unless (length items == nargs)
    (Left (key ++ " has length " ++ show (length items)
      ++ " but the closure has " ++ show nargs ++ " arguments"))

-- | Closure formal count from the raw RHS value.
closureArity :: JVal -> Either String Int
closureArity (JObj rhsFields) = do
  kind <- maybe (Left "expected kind") string (lookup "kind" rhsFields)
  unless (kind == "closure") (Left "expected a closure RHS")
  args <- maybe (Left "expected args") Right (lookup "args" rhsFields)
  case args of
    JArr formals -> Right (length formals)
    _ -> Left "expected an args array"
closureArity _ = Left "expected a closure RHS"

-- | Pinned @optTagSig@ enum (schemas/jstg-v2.schema.json).
tagSigValues :: [String]
tagSigValues =
  ["unknown", "whnf", "con_tag_1", "con_tag_2", "con_tag_3", "con_tag_4"
  , "con_tag_5", "con_tag_6", "con_tag_7", "con_tag_8"]
groupSize :: Bool -> [a] -> Either String ()
groupSize rec binds = unless (not (null binds) && (rec || length binds == 1))
  (Left "binding group must be nonempty; nonrecursive group has exactly one binding")

discriminator :: String -> JVal -> Either String String
discriminator key (JObj fields) = field key fields >>= string
discriminator _ _ = Left "expected tagged object"
readDeadEnd :: JVal -> Either String Bool
readDeadEnd (JBool True) = Right True
readDeadEnd _ = Left "dead_end is true when present"
ccsKinds, tickKinds :: [String]
ccsKinds = ["current", "dont-care", "caf", "singleton"]
tickKinds = ["prof", "hpc", "breakpoint", "source"]

readRhs :: String -> JVal -> Either String AstRhs
readRhs version value = do
  kind <- discriminator "kind" value
  case kind of
    "closure" -> do
      fields <- object "closure rhs" ["kind", "args", "body", "ccs", "free", "update"] ["type_reps", "dead_end"] value
      update <- field "update" fields >>= enum ["reentrant", "updatable", "single-entry", "jumped-to"]
      ccs <- field "ccs" fields >>= enum ccsKinds
      free <- field "free" fields >>= arrayOf (readIdent BindingEntity)
      args <- field "args" fields >>= arrayOf (readBinder False)
      body <- field "body" fields >>= readExpr version
      reps <- optionalField "type_reps" readReps fields
      deadEnd <- optionalField "dead_end" readDeadEnd fields
      Right (AstClosure update ccs free args body reps deadEnd)
    "con" -> do
      fields <- object "constructor rhs" ["kind", "args", "ccs", "con"] ["ticks"] value
      ccs <- field "ccs" fields >>= enum ccsKinds
      con <- field "con" fields >>= readIdent ConstructorEntity
      args <- field "args" fields >>= arrayOf readArg
      ticks <- optionalField "ticks" (arrayOf (enum tickKinds)) fields
      unless (ticks /= Just []) (Left "constructor ticks must be nonempty when present")
      Right (AstConRhs ccs con args ticks)
    _ -> Left ("unknown rhs kind: " ++ kind)

readExpr :: String -> JVal -> Either String AstExpr
readExpr version value = do
  kind <- discriminator "e" value
  case kind of
    "app" -> do
      f <- object "app" ["e", "fun", "args"] [] value
      AstApp <$> (field "fun" f >>= readIdent BindingEntity) <*> (field "args" f >>= arrayOf readArg)
    "lit" -> do
      f <- object "literal expression" ["e", "lit"] [] value
      AstLit <$> (field "lit" f >>= readLiteral)
    "con" -> do
      f <- object "constructor expression" ["e", "con", "args", "arg_reps"] [] value
      con <- field "con" f >>= readIdent ConstructorEntity
      args <- field "args" f >>= arrayOf readArg
      reps <- field "arg_reps" f >>= arrayOf readReps
      unless (null reps) (Left "codegen-input constructor arg_reps must be empty")
      Right (AstCon con args reps)
    "op" -> do
      f <- object "operation expression" ["e", "op", "args", "result_reps"] ["result_tycon"] value
      op <- field "op" f >>= readOperation
      args <- field "args" f >>= arrayOf readArg
      reps <- field "result_reps" f >>= readReps
      tycon <- optionalField "result_tycon" (readIdent TyconEntity) f
      unless ((op == PrimOp "tagToEnum#") == (tycon /= Nothing))
        (Left "result_tycon is present exactly on tagToEnum#")
      Right (AstOp op args reps tycon)
    "case" -> do
      f <- object "case" ["e", "scrut", "binder", "alt_type", "alts"] [] value
      AstCase <$> (field "scrut" f >>= readExpr version) <*> (field "binder" f >>= readBinder False)
        <*> (field "alt_type" f >>= readAltType) <*> (field "alts" f >>= arrayOf (readAlt version))
    "let" -> readLet version AstLet value
    "let-no-escape" -> readLet version AstLetNoEscape value
    "tick" -> do
      f <- object "tick" ["e", "tick", "body"] [] value
      AstTick <$> (field "tick" f >>= enum tickKinds) <*> (field "body" f >>= readExpr version)
    _ -> Left ("unknown expression tag: " ++ kind)

readLet :: String -> (Bool -> [AstBind] -> AstExpr -> AstExpr) -> JVal -> Either String AstExpr
readLet version constructor value = do
  f <- object "let" ["e", "rec", "binds", "body"] [] value
  rec <- field "rec" f >>= boolean
  binds <- field "binds" f >>= arrayOf (readBind version False)
  groupSize rec binds
  constructor rec binds <$> (field "body" f >>= readExpr version)
readArg :: JVal -> Either String AstArg
readArg (JObj [("var", value)]) = AstVar <$> readIdent BindingEntity value
readArg (JObj [("lit", value)]) = AstLitArg <$> readLiteral value
readArg _ = Left "argument is exactly var or lit"

readLiteral :: JVal -> Either String AstLiteral
readLiteral value = do
  kind <- discriminator "l" value
  case kind of
    "number" -> do
      f <- object "number literal" ["l", "type", "value"] [] value
      typ <- field "type" f >>= enum ["int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64", "bignat"]
      text <- field "value" f >>= string
      unless (decimal text || case text of '-' : rest -> rest /= "0" && decimal rest; _ -> False)
        (Left "noncanonical number literal spelling")
      Right (NumberLiteral typ text)
    "char" -> do
      f <- object "char literal" ["l", "value"] [] value
      text <- field "value" f >>= string
      unless (decimal text) (Left "noncanonical character literal spelling")
      Right (CharLiteral text)
    "string" -> do
      f <- object "string literal" ["l", "bytes"] [] value
      StringLiteral <$> (field "bytes" f >>= hex Nothing)
    "float" -> do
      f <- object "float literal" ["l", "bits"] [] value
      FloatBits <$> (field "bits" f >>= hex (Just 8))
    "double" -> do
      f <- object "double literal" ["l", "bits"] [] value
      DoubleBits <$> (field "bits" f >>= hex (Just 16))
    "null-addr" -> object "null-addr literal" ["l"] [] value >> Right NullAddrLiteral
    "rubbish" -> do
      f <- object "rubbish literal" ["l", "reps"] [] value
      RubbishLiteral <$> (field "reps" f >>= readReps)
    "label" -> do
      f <- object "label literal" ["l", "name", "what"] [] value
      LabelLiteral <$> (field "name" f >>= string) <*> (field "what" f >>= enum ["function", "data"])
    _ -> Left ("unknown literal kind: " ++ kind)

readOperation :: JVal -> Either String AstOperation
readOperation value = do
  kind <- discriminator "k" value
  case kind of
    "primop" -> do
      f <- object "primop" ["k", "name"] [] value
      PrimOp <$> (field "name" f >>= nonempty)
    "primcall" -> do
      f <- object "primcall" ["k", "label", "unit"] [] value
      PrimCall <$> (field "label" f >>= string) <*> (field "unit" f >>= string)
    "foreign" -> do
      target <- discriminator "target" value
      let extra = if target == "static" then ["label", "is_function"] else []
      f <- object "foreign operation" (["k", "conv", "safety", "target"] ++ extra) [] value
      conv <- field "conv" f >>= enum ["ccall", "capi", "stdcall", "prim", "javascript"]
      safety <- field "safety" f >>= enum ["safe", "interruptible", "unsafe"]
      case target of
        "dynamic" -> Right (ForeignDynamic conv safety)
        "static" -> ForeignStatic conv safety <$> (field "label" f >>= string) <*> (field "is_function" f >>= boolean)
        _ -> Left ("unknown foreign target: " ++ target)
    _ -> Left ("unknown operation kind: " ++ kind)

readAltType :: JVal -> Either String AstAltType
readAltType value = do
  kind <- discriminator "t" value
  case kind of
    "poly" -> object "poly alternative" ["t"] [] value >> Right PolyAlt
    "multi" -> do
      f <- object "multi alternative" ["t", "arity"] [] value
      MultiAlt <$> (field "arity" f >>= natural)
    "alg" -> do
      f <- object "algebraic alternative" ["t", "tycon"] [] value
      AlgAlt <$> (field "tycon" f >>= readIdent TyconEntity)
    "prim" -> do
      f <- object "primitive alternative" ["t", "rep"] [] value
      PrimAlt <$> (field "rep" f >>= readRep)
    _ -> Left ("unknown alternative type: " ++ kind)
readAlt :: String -> JVal -> Either String AstAlt
readAlt version value = do
  f <- object "alternative" ["con", "binders", "rhs"] [] value
  conValue <- field "con" f
  kind <- discriminator "c" conValue
  con <- case kind of
    "default" -> object "default alternative" ["c"] [] conValue >> Right DefaultAlt
    "data" -> do
      cf <- object "data alternative" ["c", "con"] [] conValue
      DataAlt <$> (field "con" cf >>= readIdent ConstructorEntity)
    "lit" -> do
      cf <- object "literal alternative" ["c", "lit"] [] conValue
      LitAlt <$> (field "lit" cf >>= readLiteral)
    _ -> Left ("unknown alternative constructor: " ++ kind)
  AstAlt con <$> (field "binders" f >>= arrayOf (readBinder False)) <*> (field "rhs" f >>= readExpr version)

readConstructor :: JVal -> Either String AstConstructor
readConstructor value = do
  f <- object "constructor table entry" ["id", "tycon", "tag", "rep_arity"] ["field_reps", "unboxed"] value
  layout <- case (lookup "field_reps" f, lookup "unboxed" f) of
    (Just reps, Nothing) -> FieldReps <$> readReps reps
    (Nothing, Just kind) -> UnboxedLayout <$> enum ["tuple", "sum"] kind
    _ -> Left "constructor needs exactly one of field_reps/unboxed"
  AstConstructor <$> (field "id" f >>= readIdent ConstructorEntity) <*> (field "tycon" f >>= readIdent TyconEntity)
    <*> (field "tag" f >>= tag) <*> (field "rep_arity" f >>= natural) <*> pure layout
readTycon :: JVal -> Either String AstTycon
readTycon value = do
  f <- object "tycon table entry" ["id", "constructors"] [] value
  AstTycon <$> (field "id" f >>= readIdent TyconEntity) <*> (field "constructors" f >>= arrayOf entry)
  where
    entry item = do
      f <- object "tycon constructor" ["id", "tag"] [] item
      (,) <$> (field "id" f >>= readIdent ConstructorEntity) <*> (field "tag" f >>= tag)
readExternal :: JVal -> Either String AstExternal
readExternal value = do
  f <- object "external table entry" ["id", "arity", "lf", "details"] ["reps", "dead_end"] value
  identity <- field "id" f >>= readIdent BindingEntity
  unless (identUnit identity /= Nothing && identOrdinal identity == Nothing)
    (Left "external identity must be global")
  arity <- field "arity" f >>= natural
  lf <- field "lf" f >>= enum ["function", "thunk", "constructor", "unknown", "unlifted", "let-no-escape", "absent"]
  details <- field "details" f >>= enum ["con-worker", "con-wrapper", "record-selector", "class-op", "primop", "foreign", "other"]
  AstExternal identity arity lf details <$> optionalField "reps" readReps f <*> optionalField "dead_end" readDeadEnd f
