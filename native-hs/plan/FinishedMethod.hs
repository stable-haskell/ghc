-- SPDX-License-Identifier: Apache-2.0
-- | Additive finished-method carrier: the executable physical JVM
-- method contract, separate from the scalar @Plan@ gates.
--
-- A 'FinishedMethod' is a COMPLETE ORDERED physical JVM operation
-- stream for exactly one emitted method. Haskell chooses every
-- operand, local, label, owner, name, descriptor and transfer; the
-- mechanical Java writer replays each op into exactly one
-- 'CodeBuilder' call and owns only fixed CodeABI constructor/run/info
-- scaffolding. Java never infers STG semantics, calls the
-- reader/admission/codegen, or fills gaps: an unknown table entry or
-- an unlisted runtime reference refuses here first.
--
-- Slice 1 (accepted Goal29 decision @86955769@, criteria unchanged)
-- carries straight-line code plus labels, unconditional branches and
-- returns, loads/stores, int/long constants, the frozen Fiber field
-- triple, the generated @infos@ array, object creation with explicit
-- @\<init\>@, and the single admitted allocation-charge call. Slice 3
-- (pure-body adapter) adds the closed physical vocabulary for the
-- classified scalar\/case\/local-join\/quotient families: long add\/sub
-- and @lcmp@, the bitwise and shift ops, @ifeq@\/@iflt@, @l2i@, the full
-- typed FP stack (@fadd@\/@dadd@\/@fmul@\/@dmul@\/@fdiv@\/@ddiv@\/@f2d@\/
-- @d2f@ and the four FP comparisons), and the eight fixed JDK calls
-- (@Long.reverse@, unsigned @divideUnsigned@\/@remainderUnsigned@, the
-- four FP bitcasts, @Math.sqrt@). Tail-transfer ops stay refused
-- here and join with their own seam. Slice 4 adds the closed frame
-- carriers on the EXISTING @FInvokeVirtual@ vocabulary gated by exact
-- triples (no new constructors): reserve, reserve_failed, push_w,
-- pop_r and pop_w against @ghcjvm.rts.Fiber@, with the
-- reserve-before-mutation, untouched-failure-return, balanced-pop and
-- PopInfo-shape discipline the validator pins. Slice 2
-- adds the @function@ info kind, the @ifne@ conditional branch for
-- two-way alternative dispatch, reference array store, @pop@,
-- int-to-long conversion and long multiplication for the verified
-- @main1@ shape, plus whole-collection @doc_sha256@/@source_sha256@
-- provenance. The
-- MVar/fork scheduling slice admits the exact RTS triples the
-- MVar-sequencing spine emits (@MVar.\<init\>@, @MVar.put@\/@take@,
-- @ForkOps.fork@, the blocking-resume frames, the @Con$R1.r0@ read),
-- each inside its narrow helper/receiver-local/bank window. Pure
-- publishes return @RETURN@; transfers install their blocking resume
-- in @Fiber.next@ before the call and convert @CONTINUE@ to @RETURN@
-- while returning @BLOCK@ untouched; the @checkcast MVar@ admits only
-- inside the transfer windows.
--
-- Hello tail-call vocabulary additionally admits reads
-- of the scaffold-owned @imports@/@statics@ module tables and
-- @Pap.ofFunction@ construction, each with the exact triple the
-- current Codegen emits. Field writes are opcode-sensitive: only fiber
-- banks admit @putfield@, and a module-table array load must be
-- immediately consumed by @ldc@+@aaload@ so no generated-table reference
-- can reach a store. An @ofFunction@ call additionally requires a
-- declared @function@ info with formal arity at least one in the same
-- method. Everything else (switches, virtual calls beyond
-- @Fiber.pushInfo@, general external call lowering) still refuses and
-- joins only with its own grounding. The additive constructor-tag
-- inspection slice admits only a @checkcast Con@ followed by the exact
-- @Con.info@ and @Info.tag@ reads rooted in a @Fiber.r@ array load.
--
-- Method identity reuses the existing gate conventions
-- (@PlanModel.checkTop@): owner @hs/\<unit\>/\<module slash\>@, name
-- @b\<label\>@, descriptor @(Lghcjvm/rts/Fiber;)I@. Info records carry
-- the RTS fields (@PlanFrame111@ pattern): index, kind, name, formal
-- arity, incoming words/refs, saved words/refs, and the full-width
-- capture flag.
module FinishedMethod
  ( methodSchema
  , methodProfile
  , InfoKind (..)
  , MethodInfo (..)
  , FinishedOp (..)
  , FinishedMethod (..)
  , encodeFinishedMethod
  , encodeFinishedMethodValue
  , parseFinishedMethod
  , decodeFinishedMethod
  , validateFinishedMethod
  , validateFinishedMethodWithPrivateInfos
  , isCapturedThunkMethod
  , isCaptureGeometry
  , checkCaptureThunkWindows
  , LexicalMethodScope (..)
  , SpineMethodScope (..)
  , SpineIncomingBinding (..)
  , incomingSlot
  , spineScopeProfile
  , encodeSpineMethodScope
  , validateFinishedMethodWithLexicalInfos
  , validateFinishedMethodWithSpineScopes
  , AlgebraicProfile (..)
  , validateFinishedMethodWithAlgebraicInfos
  , checkFrameDiscipline
  , checkKeys, checkKeysSet, hasNoDupsOnSet, sameMultiset
  ) where

import Control.Monad (unless, when)
import Data.Char (ord)
import Data.List (isPrefixOf)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Json (JVal (..), parseJson)
import ModuleFastPathMethods (admittedIndySites, importSiteOk)
import PlanModel
  ( PJson (..)
  , asArr
  , asInt
  , asObj
  , asStr
  , planField
  , renderJson
  )

-- Note [B3 Finished Single-Pass Keys]
-- Method decoding used to re-scan keys with 'nub' plus linear
-- 'notElem' filters at every object level: @O(N^2)@ on large
-- methods. 'checkKeysSet' funnels every key-shape check through one
-- 'Set', and 'hasNoDupsOnSet' replaces the remaining small-domain
-- 'nub' probes, preserving every diagnostic exactly
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

-- Note [B3 Finished Validate Perf]
-- Single-pass method validation.
--
-- 'checkKeysSet' used to walk each object three times (@map fst@, 'Set'
-- build, 'length', plus two 'filter' scans); one strict fold now collects
-- the key set, the key count and the first unknown key together, keeping
-- the duplicated-key\/unknown-key\/missing-key error order.
-- 'hasNoDupsOnSet' fuses its @map@ plus @length@ passes into one strict
-- walk, and 'sameMultiset' counts with an explicit strict accumulator
-- instead of a lazy @Map.fromListWith (+)@ chain. The method validator
-- collects the four branch-target groups in one pass ('collectTargets')
-- over the method code with no intermediate (++) lists, probes label
-- membership through one 'Set', and folds recorded-label presence plus
-- name agreement in a single pass; spine-scope info keys ride one 'Set'
-- as well. Group validation order (goto, ifne, ifeq, iflt) and every
-- diagnostic match the old traversals exactly. 'isMethodOwner',
-- 'isMethodName' and 'checkLowerHex64' validate their spellings in one
-- strict pass each with identical verdicts. No new flags, no weakened
-- refusals.

-- | Required @method_schema@ value. Version 1 is the first executable
-- slice; it moves only with consequential review.
methodSchema :: Integer
methodSchema = 1

-- | Required wire profile tag, distinct from the module envelope and
-- the scalar plan profiles.
methodProfile :: String
methodProfile = "mplan-method-v1"

-- | Match the replay reader's existing one-MiB document bound.
methodMaxBytes :: Integer
methodMaxBytes = 1 * 1024 * 1024

-- | Current RTS @Abi.REGISTER_CAPACITY@: the physical Fiber bank bound.
fiberRegisterCapacity :: Int
fiberRegisterCapacity = 64

-- | Explicit info-table entry kinds for slices 1-2. A THUNK entry
-- starts a suspended closure body; a RETURN_POINT entry owns one
-- suspended continuation; a FUNCTION entry owns one plain function
-- body. Constructor, CAF and PAP info shapes arrive with their own
-- lowering slices. The spellings map to the verified
-- @ghcjvm.rts.Abi@ kind numbers (THUNK, RETURN_POINT, FUNCTION) in
-- the mechanical writer, never here.
data InfoKind = Thunk | ReturnPoint | Function
  deriving (Eq, Show)

-- | One explicit RTS info record: index into the generated @infos@
-- array, kind, entry name, formal arity, incoming word/ref counts,
-- saved word/ref counts, and the full-width capture flag. The field
-- meanings mirror @ghcjvm.rts.Info@ (@wordArgs@/@refArgs@ incoming,
-- @wordSlots@/@refSlots@ saved).
data MethodInfo = MethodInfo
  { miIndex :: Int
  , miKind :: InfoKind
  , miName :: String
  , miFormalArity :: Int
  , miIncomingW :: Int
  , miIncomingR :: Int
  , miSavedW :: Int
  , miSavedR :: Int
  , miCaptureFullWidth :: Bool
  } deriving (Eq, Show)

-- | One physical JVM operation with every operand explicit. Labels
-- and branch targets are method-local names; slots are physical
-- locals; owners/names/descriptors are exact runtime references.
-- Anything outside this whitelist refuses at decode: the writer
-- replays only listed ops.
data FinishedOp
  = FLabel String
  | FGoto String
  | FIfNe String
  | FLoadWord Int
  | FLoadRef Int
  | FLoadInt Int
  | FStoreWord Int
  | FStoreRef Int
  | FStoreInt Int
  | FLdcInt Int
  | FLdcLong Integer
  | FGetField String String String
  | FPutField String String String
  | FCheckCast String
  | FArrayLoad
  | FArrayLoadLong
  | FArrayLoadInt
  | FArrayStore
  | FArrayStoreLong
  | FArrayStoreByte
  | FNew String
  -- | Bounded guest-array allocation for source-bound capture
  -- environments (scheduling sat Pap vectors). Counts are explicit
  -- source-bound immediates, 0 (empty lane) to 64 (bank capacity).
  -- 'FNewRefArray' allocates @Object[]@ ONLY, never an arbitrary
  -- element class; element stores use the existing array-store ops.
  | FNewWordArray Int
  | FNewRefArray Int
  | FNewByteArray Int
  | FDup
  | FPop
  | FPop2
  | FInvokeSpecial String String String
  | FInvokeStatic String String String
  | FInvokeVirtual String String String
  -- | Wave 18 fast path: unknown-apply @invokedynamic@ sites
  -- bootstrapped by @ghcjvm.rts.ApplyBootstrap@ (ADR 0012 §1a).
  -- Fields are the bootstrap method name, the call-site name and the
  -- call-site descriptor; the bootstrap owner is fixed to
  -- @ghcjvm.rts.ApplyBootstrap@ at emission.
  | FInvokeDynamic String String String
  -- | Wave 18 cross-module @$direct@ @invokedynamic@ sites
  -- bootstrapped by @ghcjvm.rts.ImportBootstrap@ (ADR 0012 §1c,
  -- @ImportDirectLowering.importSite@). Fields are the callee
  -- @(unit, module, symbol)@ coordinates, the call-site arity, and
  -- the call-site descriptor (an admitted scalar lane signature,
  -- identical to the matching @Info.invokeDirect*@ trampoline).
  -- The bootstrap owner (@ghcjvm.rts.ImportBootstrap@), bootstrap
  -- name (@bootstrap@) and invocation name (@runDirect@) are fixed
  -- at emission.
  | FImportDynamic String String String Int String
  | FIAdd
  | FI2L
  | FLMul
  | FLAdd
  | FLSub
  | FLCmp
  | FLAnd
  | FLOr
  | FLXor
  | FLShl
  | FLShr
  | FLUShr
  | FL2I
  | FFAdd
  | FDAdd
  | FFMul
  | FDMul
  | FFDiv
  | FDDiv
  | FF2D
  | FD2F
  | FFCmpG
  | FFCmpL
  | FDCmpG
  | FDCmpL
  | FIfEq String
  | FIfLt String
  | FIReturn
  | FAReturn
  | FLReturn
  | FReturn
  deriving (Eq, Show)

-- | One finished method: the owning binding, the generated method
-- identity, the physical local count, the explicit info records, and
-- the complete ordered op stream.
data FinishedMethod = FinishedMethod
  { fmBinding :: LM.Identity
  , fmOwner :: String
  , fmName :: String
  , fmDescriptor :: String
  , fmDocHash :: String
  , fmSrcHash :: String
  , fmMaxLocals :: Int
  , fmInfos :: [MethodInfo]
  , fmCode :: [FinishedOp]
  } deriving (Eq, Show)

-- | Canonical wire bytes for one finished method.
encodeFinishedMethod :: FinishedMethod -> String
encodeFinishedMethod = renderJson . encodeFinishedMethodValue

-- | Profile tag plus schema, binding, identity, locals, infos, code.
encodeFinishedMethodValue :: FinishedMethod -> PJson
encodeFinishedMethodValue m = PObj
  [ ("binding", encodeIdent (fmBinding m))
  , ("code", PArr (map encodeOp (fmCode m)))
  , ("descriptor", PStr (fmDescriptor m))
  , ("doc_sha256", PStr (fmDocHash m))
  , ("infos", PArr (map encodeInfo (fmInfos m)))
  , ("max_locals", PInt (toInteger (fmMaxLocals m)))
  , ("method_schema", PInt methodSchema)
  , ("name", PStr (fmName m))
  , ("owner", PStr (fmOwner m))
  , ("profile", PStr methodProfile)
  , ("source_sha256", PStr (fmSrcHash m))
  ]

encodeInfo :: MethodInfo -> PJson
encodeInfo info = PObj
  [ ("capture_words_full_width", PBool (miCaptureFullWidth info))
  , ("formal_arity", PInt (toInteger (miFormalArity info)))
  , ("incoming_r", PInt (toInteger (miIncomingR info)))
  , ("incoming_w", PInt (toInteger (miIncomingW info)))
  , ("index", PInt (toInteger (miIndex info)))
  , ("kind", PStr (renderKind (miKind info)))
  , ("name", PStr (miName info))
  , ("saved_r", PInt (toInteger (miSavedR info)))
  , ("saved_w", PInt (toInteger (miSavedW info)))
  ]

renderKind :: InfoKind -> String
renderKind Thunk = "thunk"
renderKind ReturnPoint = "return-point"
renderKind Function = "function"

encodeOp :: FinishedOp -> PJson
encodeOp op = case op of
  FLabel name -> PObj [("name", PStr name), ("op", PStr "label")]
  FGoto target -> PObj [("op", PStr "goto"), ("target", PStr target)]
  FIfNe target -> PObj [("op", PStr "ifne"), ("target", PStr target)]
  FLoadWord slot -> PObj [("op", PStr "lload"), ("slot", PInt (toInteger slot))]
  FLoadRef slot -> PObj [("op", PStr "aload"), ("slot", PInt (toInteger slot))]
  FLoadInt slot -> PObj [("op", PStr "iload"), ("slot", PInt (toInteger slot))]
  FStoreWord slot -> PObj [("op", PStr "lstore"), ("slot", PInt (toInteger slot))]
  FStoreRef slot -> PObj [("op", PStr "astore"), ("slot", PInt (toInteger slot))]
  FStoreInt slot -> PObj [("op", PStr "istore"), ("slot", PInt (toInteger slot))]
  FLdcInt value -> PObj [("op", PStr "ldc_int"), ("value", PInt (toInteger value))]
  FLdcLong value -> PObj [("op", PStr "ldc_long"), ("value", PInt value)]
  FGetField owner name descriptor -> PObj
    [("descriptor", PStr descriptor), ("name", PStr name)
    , ("op", PStr "getfield"), ("owner", PStr owner)]
  FPutField owner name descriptor -> PObj
    [("descriptor", PStr descriptor), ("name", PStr name)
    , ("op", PStr "putfield"), ("owner", PStr owner)]
  FCheckCast cls -> PObj [("class", PStr cls), ("op", PStr "checkcast")]
  FArrayLoad -> PObj [("op", PStr "aaload")]
  FArrayLoadLong -> PObj [("op", PStr "laload")]
  FArrayLoadInt -> PObj [("op", PStr "iaload")]
  FArrayStore -> PObj [("op", PStr "aastore")]
  FArrayStoreLong -> PObj [("op", PStr "lastore")]
  FArrayStoreByte -> PObj [("op", PStr "bastore")]
  FNew cls -> PObj [("class", PStr cls), ("op", PStr "new")]
  FNewWordArray count -> PObj [("count", PInt (toInteger count)), ("op", PStr "new_word_array")]
  FNewRefArray count -> PObj [("count", PInt (toInteger count)), ("op", PStr "new_ref_array")]
  FNewByteArray count -> PObj [("count", PInt (toInteger count)), ("op", PStr "new_byte_array")]
  FDup -> PObj [("op", PStr "dup")]
  FPop -> PObj [("op", PStr "pop")]
  FPop2 -> PObj [("op", PStr "pop2")]
  FInvokeSpecial owner name descriptor -> PObj
    [("descriptor", PStr descriptor), ("name", PStr name)
    , ("op", PStr "invokespecial"), ("owner", PStr owner)]
  FInvokeStatic owner name descriptor -> PObj
    [("descriptor", PStr descriptor), ("name", PStr name)
    , ("op", PStr "invokestatic"), ("owner", PStr owner)]
  FInvokeVirtual owner name descriptor -> PObj
    [("descriptor", PStr descriptor), ("name", PStr name)
    , ("op", PStr "invokevirtual"), ("owner", PStr owner)]
  FInvokeDynamic bootstrap name descriptor -> PObj
    [("bootstrap", PStr bootstrap), ("descriptor", PStr descriptor)
    , ("name", PStr name), ("op", PStr "invokedynamic")]
  FImportDynamic unit module_ symbol arity descriptor -> PObj
    [("arity", PInt (toInteger arity)), ("descriptor", PStr descriptor)
    , ("module", PStr module_), ("op", PStr "importdynamic")
    , ("symbol", PStr symbol), ("unit", PStr unit)]
  FIAdd -> PObj [("op", PStr "iadd")]
  FI2L -> PObj [("op", PStr "i2l")]
  FLMul -> PObj [("op", PStr "lmul")]
  FLAdd -> PObj [("op", PStr "ladd")]
  FLSub -> PObj [("op", PStr "lsub")]
  FLCmp -> PObj [("op", PStr "lcmp")]
  FLAnd -> PObj [("op", PStr "land")]
  FLOr -> PObj [("op", PStr "lor")]
  FLXor -> PObj [("op", PStr "lxor")]
  FLShl -> PObj [("op", PStr "lshl")]
  FLShr -> PObj [("op", PStr "lshr")]
  FLUShr -> PObj [("op", PStr "lushr")]
  FL2I -> PObj [("op", PStr "l2i")]
  FFAdd -> PObj [("op", PStr "fadd")]
  FDAdd -> PObj [("op", PStr "dadd")]
  FFMul -> PObj [("op", PStr "fmul")]
  FDMul -> PObj [("op", PStr "dmul")]
  FFDiv -> PObj [("op", PStr "fdiv")]
  FDDiv -> PObj [("op", PStr "ddiv")]
  FF2D -> PObj [("op", PStr "f2d")]
  FD2F -> PObj [("op", PStr "d2f")]
  FFCmpG -> PObj [("op", PStr "fcmpg")]
  FFCmpL -> PObj [("op", PStr "fcmpl")]
  FDCmpG -> PObj [("op", PStr "dcmpg")]
  FDCmpL -> PObj [("op", PStr "dcmpl")]
  FIfEq target -> PObj [("op", PStr "ifeq"), ("target", PStr target)]
  FIfLt target -> PObj [("op", PStr "iflt"), ("target", PStr target)]
  FIReturn -> PObj [("op", PStr "ireturn")]
  FAReturn -> PObj [("op", PStr "areturn")]
  FLReturn -> PObj [("op", PStr "lreturn")]
  FReturn -> PObj [("op", PStr "return")]

-- | Full seven-field identity, mirroring the manifest codec key order
-- and meanings used by the v2 envelope.
encodeIdent :: LM.Identity -> PJson
encodeIdent ident = PObj
  ( [ ("entity", PStr (LM.identEntity ident))
    , ("module", PStr (LM.identModule ident))
    , ("name", PStr (LM.identName ident))
    , ("ns", PStr (LM.identNs ident))
    ]
      ++ maybeField "ord" (fmap (PInt . toInteger) (LM.identOrd ident))
      ++ maybeField "parent" (fmap PStr (LM.identParent ident))
      ++ [("unit", PStr (LM.identUnit ident))]
  )

maybeField :: String -> Maybe PJson -> [(String, PJson)]
maybeField _ Nothing = []
maybeField key (Just value) = [(key, value)]

-- | Parse canonical wire bytes, then decode and validate.
parseFinishedMethod :: String -> Either String FinishedMethod
parseFinishedMethod text
  | utf8Length text > methodMaxBytes =
      Left ("method document exceeds " ++ show methodMaxBytes ++ " bytes")
  | otherwise = case parseJson text of
      Left why -> Left ("method is not canonical JSON: " ++ why)
      Right val -> decodeFinishedMethod "method" val

utf8Length :: String -> Integer
utf8Length = strictFoldl (\size c -> size + utf8CharLength c) 0

utf8CharLength :: Char -> Integer
utf8CharLength c
  | value <= 0x7f = 1
  | value <= 0x7ff = 2
  | value <= 0xffff = 3
  | otherwise = 4
  where
    value = ord c

-- | Strict decode: no duplicate or unknown keys, required shapes only.
decodeFinishedMethod :: String -> JVal -> Either String FinishedMethod
decodeFinishedMethod ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx
    ["binding", "code", "descriptor", "doc_sha256", "infos", "max_locals"
    , "method_schema", "name", "owner", "profile", "source_sha256"] [] kvs
  schema <- planField "method_schema" kvs >>= asInt (ctx ++ ".method_schema")
  unless (schema == methodSchema)
    (Left ("unexpected method.method_schema: " ++ show schema))
  profile <- planField "profile" kvs >>= asStr (ctx ++ ".profile")
  unless (profile == methodProfile)
    (Left ("unexpected method.profile: " ++ profile))
  binding <- planField "binding" kvs >>= decodeIdent (ctx ++ ".binding")
  code <- planField "code" kvs >>= asArr (ctx ++ ".code")
    >>= mapM (decodeOp (ctx ++ ".code[]"))
  descriptor <- planField "descriptor" kvs >>= asStr (ctx ++ ".descriptor")
  docHash <- planField "doc_sha256" kvs >>= reqHex64 (ctx ++ ".doc_sha256")
  infos <- planField "infos" kvs >>= asArr (ctx ++ ".infos")
    >>= mapM (decodeInfo (ctx ++ ".infos[]"))
  maxLocals <- planField "max_locals" kvs >>= asInt (ctx ++ ".max_locals")
    >>= checkWord (ctx ++ ".max_locals")
  owner <- planField "owner" kvs >>= asStr (ctx ++ ".owner")
  name <- planField "name" kvs >>= asStr (ctx ++ ".name")
  srcHash <- planField "source_sha256" kvs >>= reqHex64 (ctx ++ ".source_sha256")
  pure (FinishedMethod binding owner name descriptor docHash srcHash maxLocals infos code)

decodeInfo :: String -> JVal -> Either String MethodInfo
decodeInfo ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx
    ["capture_words_full_width", "formal_arity", "incoming_r"
    , "incoming_w", "index", "kind", "name", "saved_r", "saved_w"] [] kvs
  index <- planField "index" kvs >>= asInt (ctx ++ ".index") >>= checkWord (ctx ++ ".index")
  kind <- planField "kind" kvs >>= asStr (ctx ++ ".kind") >>= parseKind (ctx ++ ".kind")
  name <- planField "name" kvs >>= reqNonempty (ctx ++ ".name")
  formalArity <- planField "formal_arity" kvs >>= asInt (ctx ++ ".formal_arity")
    >>= checkWord (ctx ++ ".formal_arity")
  incomingW <- planField "incoming_w" kvs >>= asInt (ctx ++ ".incoming_w")
    >>= checkWord (ctx ++ ".incoming_w")
  incomingR <- planField "incoming_r" kvs >>= asInt (ctx ++ ".incoming_r")
    >>= checkWord (ctx ++ ".incoming_r")
  savedW <- planField "saved_w" kvs >>= asInt (ctx ++ ".saved_w")
    >>= checkWord (ctx ++ ".saved_w")
  savedR <- planField "saved_r" kvs >>= asInt (ctx ++ ".saved_r")
    >>= checkWord (ctx ++ ".saved_r")
  fullWidth <- planField "capture_words_full_width" kvs >>= asBool (ctx ++ ".capture_words_full_width")
  pure (MethodInfo index kind name formalArity incomingW incomingR savedW savedR fullWidth)

parseKind :: String -> String -> Either String InfoKind
parseKind ctx text = case text of
  "thunk" -> Right Thunk
  "return-point" -> Right ReturnPoint
  "function" -> Right Function
  _ -> Left ("unknown info kind at " ++ ctx ++ ": " ++ text)

decodeOp :: String -> JVal -> Either String FinishedOp
decodeOp ctx val = do
  kvs <- asObj ctx val
  tag <- planField "op" kvs >>= asStr (ctx ++ ".op")
  case tag of
    "label" -> do
      checkKeys ctx ["name", "op"] [] kvs
      FLabel <$> (planField "name" kvs >>= reqNonempty (ctx ++ ".name"))
    "goto" -> do
      checkKeys ctx ["op", "target"] [] kvs
      FGoto <$> (planField "target" kvs >>= reqNonempty (ctx ++ ".target"))
    "ifne" -> do
      checkKeys ctx ["op", "target"] [] kvs
      FIfNe <$> (planField "target" kvs >>= reqNonempty (ctx ++ ".target"))
    "lload" -> FLoadWord <$> slotField ctx kvs
    "aload" -> FLoadRef <$> slotField ctx kvs
    "iload" -> FLoadInt <$> slotField ctx kvs
    "lstore" -> FStoreWord <$> slotField ctx kvs
    "astore" -> FStoreRef <$> slotField ctx kvs
    "istore" -> FStoreInt <$> slotField ctx kvs
    "ldc_int" -> do
      checkKeys ctx ["op", "value"] [] kvs
      value <- planField "value" kvs >>= asInt (ctx ++ ".value")
      unless (-2147483648 <= value && value <= 2147483647)
        (Left ("ldc_int out of int32 range at " ++ ctx))
      pure (FLdcInt (fromInteger value))
    "ldc_long" -> do
      checkKeys ctx ["op", "value"] [] kvs
      value <- planField "value" kvs >>= asInt (ctx ++ ".value")
      unless (-9223372036854775808 <= value && value <= 9223372036854775807)
        (Left ("ldc_long out of int64 range at " ++ ctx))
      pure (FLdcLong value)
    "getfield" -> uncurry3 FGetField <$> refFields ctx kvs
    "putfield" -> uncurry3 FPutField <$> refFields ctx kvs
    "checkcast" -> do
      checkKeys ctx ["class", "op"] [] kvs
      FCheckCast <$> (planField "class" kvs >>= reqNonempty (ctx ++ ".class"))
    "aaload" -> bare ctx kvs FArrayLoad
    "laload" -> bare ctx kvs FArrayLoadLong
    "iaload" -> bare ctx kvs FArrayLoadInt
    "aastore" -> bare ctx kvs FArrayStore
    "lastore" -> bare ctx kvs FArrayStoreLong
    "bastore" -> bare ctx kvs FArrayStoreByte
    "new" -> do
      checkKeys ctx ["class", "op"] [] kvs
      FNew <$> (planField "class" kvs >>= reqNonempty (ctx ++ ".class"))
    "new_word_array" -> FNewWordArray <$> arrayCountField ctx kvs
    "new_ref_array" -> FNewRefArray <$> arrayCountField ctx kvs
    "new_byte_array" -> FNewByteArray <$> arrayCountField ctx kvs
    "dup" -> bare ctx kvs FDup
    "pop" -> bare ctx kvs FPop
    "pop2" -> bare ctx kvs FPop2
    "invokespecial" -> uncurry3 FInvokeSpecial <$> refFields ctx kvs
    "invokestatic" -> uncurry3 FInvokeStatic <$> refFields ctx kvs
    "invokevirtual" -> uncurry3 FInvokeVirtual <$> refFields ctx kvs
    "invokedynamic" -> do
      checkKeys ctx ["bootstrap", "descriptor", "name", "op"] [] kvs
      bsm <- planField "bootstrap" kvs >>= reqNonempty (ctx ++ ".bootstrap")
      name <- planField "name" kvs >>= reqNonempty (ctx ++ ".name")
      desc <- planField "descriptor" kvs >>= reqNonempty (ctx ++ ".descriptor")
      pure (FInvokeDynamic bsm name desc)
    "importdynamic" -> do
      checkKeys ctx ["arity", "descriptor", "module", "op", "symbol", "unit"] [] kvs
      unit <- planField "unit" kvs >>= reqNonempty (ctx ++ ".unit")
      module_ <- planField "module" kvs >>= reqNonempty (ctx ++ ".module")
      symbol <- planField "symbol" kvs >>= reqNonempty (ctx ++ ".symbol")
      arityVal <- planField "arity" kvs >>= asInt (ctx ++ ".arity")
      unless (0 <= arityVal && arityVal <= 2147483647)
        (Left ("importdynamic arity outside int32 range at " ++ ctx))
      desc <- planField "descriptor" kvs >>= reqNonempty (ctx ++ ".descriptor")
      pure (FImportDynamic unit module_ symbol (fromInteger arityVal) desc)
    "iadd" -> bare ctx kvs FIAdd
    "i2l" -> bare ctx kvs FI2L
    "lmul" -> bare ctx kvs FLMul
    "ladd" -> bare ctx kvs FLAdd
    "lsub" -> bare ctx kvs FLSub
    "lcmp" -> bare ctx kvs FLCmp
    "land" -> bare ctx kvs FLAnd
    "lor" -> bare ctx kvs FLOr
    "lxor" -> bare ctx kvs FLXor
    "lshl" -> bare ctx kvs FLShl
    "lshr" -> bare ctx kvs FLShr
    "lushr" -> bare ctx kvs FLUShr
    "l2i" -> bare ctx kvs FL2I
    "fadd" -> bare ctx kvs FFAdd
    "dadd" -> bare ctx kvs FDAdd
    "fmul" -> bare ctx kvs FFMul
    "dmul" -> bare ctx kvs FDMul
    "fdiv" -> bare ctx kvs FFDiv
    "ddiv" -> bare ctx kvs FDDiv
    "f2d" -> bare ctx kvs FF2D
    "d2f" -> bare ctx kvs FD2F
    "fcmpg" -> bare ctx kvs FFCmpG
    "fcmpl" -> bare ctx kvs FFCmpL
    "dcmpg" -> bare ctx kvs FDCmpG
    "dcmpl" -> bare ctx kvs FDCmpL
    "ifeq" -> do
      checkKeys ctx ["op", "target"] [] kvs
      FIfEq <$> (planField "target" kvs >>= reqNonempty (ctx ++ ".target"))
    "iflt" -> do
      checkKeys ctx ["op", "target"] [] kvs
      FIfLt <$> (planField "target" kvs >>= reqNonempty (ctx ++ ".target"))
    "ireturn" -> bare ctx kvs FIReturn
    "areturn" -> bare ctx kvs FAReturn
    "lreturn" -> bare ctx kvs FLReturn
    "return" -> bare ctx kvs FReturn
    _ -> Left ("unknown method op at " ++ ctx ++ ": " ++ tag)
  where
    bare c kvs op = checkKeys c ["op"] [] kvs >> pure op
    uncurry3 f (a, b, c) = f a b c

slotField :: String -> [(String, JVal)] -> Either String Int
slotField ctx kvs = do
  checkKeys ctx ["op", "slot"] [] kvs
  slot <- planField "slot" kvs >>= asInt (ctx ++ ".slot")
  unless (0 <= slot && slot <= 65535)
    (Left ("slot out of local range at " ++ ctx))
  pure (fromInteger slot)

-- | Source-bound guest-array length: an explicit immediate, 0 (empty
-- lane) to 64 (existing bank capacity). Duplicates, unknown keys,
-- negatives and 65+ refuse at decode; no unlimited, dynamic,
-- multidimensional or arbitrary-class allocation is expressible.
arrayCountField :: String -> [(String, JVal)] -> Either String Int
arrayCountField ctx kvs = do
  checkKeys ctx ["op", "count"] [] kvs
  count <- planField "count" kvs >>= asInt (ctx ++ ".count")
  unless (0 <= count && count <= 64)
    (Left ("array count outside source-bound 0..64 at " ++ ctx))
  pure (fromInteger count)

refFields :: String -> [(String, JVal)] -> Either String (String, String, String)
refFields ctx kvs = do
  checkKeys ctx ["descriptor", "name", "op", "owner"] [] kvs
  owner <- planField "owner" kvs >>= reqNonempty (ctx ++ ".owner")
  name <- planField "name" kvs >>= reqNonempty (ctx ++ ".name")
  descriptor <- planField "descriptor" kvs >>= reqNonempty (ctx ++ ".descriptor")
  pure (owner, name, descriptor)

decodeIdent :: String -> JVal -> Either String LM.Identity
decodeIdent ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["entity", "module", "name", "ns", "unit"] ["ord", "parent"] kvs
  entity <- planField "entity" kvs >>= reqNonempty (ctx ++ ".entity")
  modul <- planField "module" kvs >>= reqNonempty (ctx ++ ".module")
  name <- planField "name" kvs >>= reqNonempty (ctx ++ ".name")
  ns <- planField "ns" kvs >>= reqNonempty (ctx ++ ".ns")
  unit <- planField "unit" kvs >>= reqNonempty (ctx ++ ".unit")
  ordVal <- case lookup "ord" kvs of
    Nothing -> pure Nothing
    Just _ -> Just <$> (planField "ord" kvs >>= asInt (ctx ++ ".ord")
      >>= checkWord32 (ctx ++ ".ord"))
  parentVal <- case lookup "parent" kvs of
    Nothing -> pure Nothing
    Just _ -> Just <$> (planField "parent" kvs >>= asStr (ctx ++ ".parent"))
  pure (LM.Identity entity unit modul name ns (fmap fromInteger ordVal) parentVal)

-- Note [B3 Finished Total Indexing]
-- Every former partial lookup ('!!', 'last', 'init', the selective
-- 'foldl'' import) funnels through the total helpers below:
-- out-of-range indices are 'Nothing' and every refusal site fails
-- closed with 'Left' instead of crashing
-- (See Note [B3 Finished Validate Perf]).

-- | Total strict left fold: the same strict accumulator discipline as
-- the former fold walks, with no partial import.
strictFoldl :: (b -> a -> b) -> b -> [a] -> b
strictFoldl f = go
  where
    go acc [] = acc
    go acc (x : xs) = let acc' = f acc x in acc' `seq` go acc' xs

-- | Total indexed lookup: negative and past-the-end indices are
-- 'Nothing' instead of a crash.
atIndex :: [a] -> Int -> Maybe a
atIndex _ i | i < 0 = Nothing
atIndex [] _ = Nothing
atIndex (y : _) 0 = Just y
atIndex (_ : ys) n = atIndex ys (n - 1)

-- | Total last-element probe: 'Nothing' on empty.
listLast :: [a] -> Maybe a
listLast = strictFoldl (\_ x -> Just x) Nothing

-- | Total init probe: 'Nothing' on empty.
listInit :: [a] -> Maybe [a]
listInit [] = Nothing
listInit xs = Just (take (length xs - 1) xs)

-- | Total trailing-element test.
endsWith :: Eq a => a -> [a] -> Bool
endsWith want xs = listLast xs == Just want

-- | Key-shape check: no duplicates, no unknowns, all required present.
checkKeys :: String -> [String] -> [String] -> [(String, JVal)] -> Either String ()
checkKeys ctx required optional kvs = checkKeysSet ctx required optional kvs

-- | Key-shape check over one 'Set': @O(N log N)@ with the same
-- first-unknown \/ first-missing diagnostics as the old scan
-- (See Note [B3 Finished Single-Pass Keys]).
checkKeysSet :: String -> [String] -> [String] -> [(String, JVal)] -> Either String ()
checkKeysSet ctx required optional kvs = do
  -- One strict pass collects the key set, the key count and the first
  -- unknown key; the required-keys probe stays (required lists are tiny
  -- closed constants) (See Note [B3 Finished Validate Perf]).
  let (keySet, keyCount, firstBad) = strictFoldl step (Set.empty, 0 :: Int, Nothing) kvs
  unless (Set.size keySet == keyCount) (Left (ctx ++ ": duplicated key"))
  case firstBad of
    Just bad -> Left (ctx ++ ": unknown key \"" ++ bad ++ "\"")
    Nothing -> Right ()
  case filter (`Set.notMember` keySet) required of
    (missing : _) -> Left (ctx ++ ": missing key \"" ++ missing ++ "\"")
    [] -> Right ()
  where
    allowedSet = Set.fromList (required ++ optional)
    step :: (Set.Set String, Int, Maybe String) -> (String, JVal) -> (Set.Set String, Int, Maybe String)
    step (seen, count, bad) (key, _) =
      let seen' = Set.insert key seen
          count' = count + 1
          bad' = case bad of
            Just _ -> bad
            Nothing -> if key `Set.member` allowedSet then Nothing else Just key
      in seen' `seq` count' `seq` bad' `seq` (seen', count', bad')

-- | Duplicate probe over a projected key in @O(N log N)@: 'True'
-- exactly when a dedup would keep every element. One strict pass with
-- no intermediate key list and no second @length@ traversal
-- (See Note [B3 Finished Validate Perf]).
hasNoDupsOnSet :: Ord b => (a -> b) -> [a] -> Bool
hasNoDupsOnSet key = go Set.empty 0
  where
    -- No signature: 'go' must stay polymorphic in the element type, and
    -- 'Set.size' pins the counter to 'Int' with no defaulting.
    go seen count [] = Set.size seen == count
    go seen count (x : xs) =
      let seen' = Set.insert (key x) seen
          count' = count + 1
      in seen' `seq` count' `seq` go seen' count' xs

-- | Fixed-arity distinctness in @O(1)@: the same verdict as
-- @length (nub [a,b,c,d]) == 4@ with no allocation at all
-- (See Note [B3 Finished Single-Pass Keys]).
allDistinct4 :: Eq a => a -> a -> a -> a -> Bool
allDistinct4 a b c d = a /= b && a /= c && a /= d && b /= c && b /= d && c /= d

-- | Branch targets grouped by kind in one strict pass: goto, ifne,
-- ifeq, iflt, each in code order with no intermediate (++) lists
-- (See Note [B3 Finished Validate Perf]).
collectTargets :: [FinishedOp] -> ([String], [String], [String], [String])
collectTargets ops =
  let (gotos, ifnes, ifeqs, iflts) = strictFoldl step ([], [], [], []) ops
  in (reverse gotos, reverse ifnes, reverse ifeqs, reverse iflts)
  where
    step (gotos, ifnes, ifeqs, iflts) op = case op of
      FGoto target -> (target : gotos, ifnes, ifeqs, iflts)
      FIfNe target -> (gotos, target : ifnes, ifeqs, iflts)
      FIfEq target -> (gotos, ifnes, target : ifeqs, iflts)
      FIfLt target -> (gotos, ifnes, ifeqs, target : iflts)
      _ -> (gotos, ifnes, ifeqs, iflts)

-- | Multiset agreement in @O(N log N)@: the same verdict as the old
-- per-element 'filter' count scan over the deduped union
-- (See Note [B3 Finished Single-Pass Keys]).
sameMultiset :: [(LM.Identity, Int, Int)] -> [(LM.Identity, Int, Int)] -> Bool
sameMultiset actual expected = countOccurrences actual == countOccurrences expected
  where
    -- Strict per-key counts: no lazy @fromListWith (+)@ accumulator chain
    -- (See Note [B3 Finished Validate Perf]).
    countOccurrences xs = strictFoldl bump Map.empty xs
    bump :: Map.Map String Int -> (LM.Identity, Int, Int) -> Map.Map String Int
    bump counts x = Map.alter inc (show x) counts
    inc :: Maybe Int -> Maybe Int
    inc Nothing = Just 1
    inc (Just n) = let m = n + 1 in m `seq` Just m

reqNonempty :: String -> JVal -> Either String String
reqNonempty ctx val = do
  text <- asStr ctx val
  unless (not (null text)) (Left ("empty string at " ++ ctx))
  pure text

reqHex64 :: String -> JVal -> Either String String
reqHex64 ctx val = do
  text <- reqNonempty ctx val
  case checkLowerHex64 ctx text of
    Left why -> Left why
    Right () -> Right text

-- | Exact carrier hash grammar: 64 lowercase hex characters. The
-- scalar-plan helper also accepts uppercase, which the mechanical
-- Java replay refuses; the finished-method carrier pins lowercase on
-- both sides without changing protected scalar-plan behavior.
checkLowerHex64 :: String -> String -> Either String ()
checkLowerHex64 ctx text =
  unless (go (0 :: Int) text)
    (Left (ctx ++ " is not 64 lowercase hex characters"))
  where
    -- One strict pass instead of the old @length@ plus @all@ scans, with
    -- identical verdicts (See Note [B3 Finished Validate Perf]).
    go 64 [] = True
    go count (c : cs)
      | isLowerHexChar c = go (count + 1) cs
      | otherwise = False
    go _ _ = False
    isLowerHexChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

asBool :: String -> JVal -> Either String Bool
asBool _ (JBool flag) = Right flag
asBool ctx _ = Left (ctx ++ ": expected a boolean")

checkWord :: String -> Integer -> Either String Int
checkWord ctx n
  | 0 <= n && n <= 65535 = Right (fromInteger n)
  | otherwise = Left ("out-of-range word at " ++ ctx ++ ": " ++ show n)

checkWord32 :: String -> Integer -> Either String Integer
checkWord32 ctx n
  | 0 <= n && n <= 2147483647 = Right n
  | otherwise = Left ("out-of-range manifest number at " ++ ctx ++ ": " ++ show n)

-- ------------------------------------------------------------ validation

-- | The frozen Fiber field triple the writer may touch, with exact
-- descriptors verified against @ghcjvm.rts.Fiber@: the word bank, the
-- reference bank, and the dispatch target.
fiberFields :: [(String, String, String)]
fiberFields =
  [ ("ghcjvm.rts.Fiber", "w", "[J")
  , ("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
  , ("ghcjvm.rts.Fiber", "next", "Lghcjvm/rts/Info;")
  ]

-- Note [Pap.ofN for sat capture]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcjvm.rts.Pap@ is @public abstract sealed@ (Wave 26A): it has no
-- public constructor, so @new Pap; dup; ...; invokespecial Pap.<init>@
-- verifies but throws @InstantiationError@ the first time it runs
-- (observed on Temurin 25 executing @CatchStmPure.jar@). The cloning
-- capture is the static factory
-- @Pap.ofN(Info desc, Info fun, long[] words, Object[] refs,
-- byte[] argReps, int arityLeft)@, the exact successor of the retired
-- constructor with identical validation and defensive copies. The
-- empty capture stays on @Pap.ofFunction@. Consequently:
--
--   * 'papOfNTriple' is admitted and the typed windows below match the
--     @ofN@ call in place of NEW\/DUP\/INVOKESPECIAL;
--   * 'refuseAbstractPap' refuses any raw @new Pap@ or @Pap.<init>@
--     so a stale emitter fails closed at validation time instead of at
--     run time.
--
-- The emitter is 'ModuleSchedSat.satCaptureOps'.

-- | The exact @Pap.ofN@ cloning-capture factory triple.
papOfNTriple :: (String, String, String)
papOfNTriple =
  ( "ghcjvm.rts.Pap", "ofN"
  , "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;" )

-- | Refuse direct construction of the abstract sealed @Pap@; see
-- Note [Pap.ofN for sat capture].
refuseAbstractPap :: String -> String -> Either String ()
refuseAbstractPap ctx cls =
  when (cls == "ghcjvm.rts.Pap")
    (Left ("ghcjvm.rts.Pap is abstract sealed; construct through Pap.ofN or Pap.ofFunction at " ++ ctx))

-- | The admitted static calls: allocation charge and Pap construction,
-- generic Apply status transfers, ApplyFrame constructors, fixed
-- pure-body JDK calls, and the ByteArray lifecycle family triples.
-- Every runtime call is bound to its exact ABI triple; generic Apply
-- and ApplyFrame calls have additional typed windows below. The
-- lifecycle triples mirror the native lowering's closed allowlist
-- exactly (allocation debits once after success; touch is a
-- reachability fence); no other static target admits.
admittedStatics :: [(String, String, String)]
admittedStatics =
  [ ("ghcjvm.rts.HeapClosureOps", "constructorSizeWords", "(Lghcjvm/rts/Info;)I")
  , ("ghcjvm.rts.AllocationCharge", "chargeAfterSuccess", "(Lghcjvm/rts/Fiber;J)V")
  , ("ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;")
  , ("ghcjvm.rts.Apply", "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
  , ("ghcjvm.rts.Apply", "applyWord", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")
  , ("ghcjvm.rts.Apply", "applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
  , ("ghcjvm.rts.RaiseOps", "raise", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
  , ("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;")
  , ("ghcjvm.rts.ApplyFrame", "word", "()Lghcjvm/rts/Info;")
  , ("ghcjvm.rts.ApplyFrame", "voidFrame", "()Lghcjvm/rts/Info;")
  -- Additive pure-body slice: the fixed JDK calls the pure adapter may
  -- emit, each verified against the JDK signature it names. No other
  -- static target admits.
  , ("java.lang.Long", "reverse", "(J)J")
  , ("java.lang.Long", "divideUnsigned", "(JJ)J")
  , ("java.lang.Long", "remainderUnsigned", "(JJ)J")
  , ("java.lang.Float", "intBitsToFloat", "(I)F")
  , ("java.lang.Float", "floatToRawIntBits", "(F)I")
  , ("java.lang.Double", "longBitsToDouble", "(J)D")
  , ("java.lang.Double", "doubleToRawLongBits", "(D)J")
  , ("java.lang.Math", "sqrt", "(D)D")
  , ("java.lang.Math", "fma", "(FFF)F")
  , ("java.lang.Math", "fma", "(DDD)D")
  -- Additive ByteArray lifecycle slice: the exact runtime triples the
  -- native lifecycle lowering emits, each verified against the
  -- runtime signature it names.
  , ("ghcjvm.rts.AllocationCharge", "newAlignedPinnedByteArrayCharged", "(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/ByteArray;")
  , ("ghcjvm.rts.ByteArrayOps", "writeWord8", "(Ljava/lang/Object;JJ)V")
  , ("ghcjvm.rts.ByteArrayOps", "copy", "(Ljava/lang/Object;JLjava/lang/Object;JJ)V")
  , ("ghcjvm.rts.ByteArrayOps", "freeze", "(Ljava/lang/Object;)Lghcjvm/rts/ByteArray;")
  , ("ghcjvm.rts.ByteArrayOps", "indexWord8", "(Ljava/lang/Object;J)J")
  , ("ghcjvm.rts.ByteArrayOps", "resize", "(Ljava/lang/Object;J)Lghcjvm/rts/ByteArray;")
  , ("ghcjvm.rts.ByteArrayOps", "sizeof", "(Ljava/lang/Object;)J")
  , ("ghcjvm.rts.Thunk", "touch", "(Ljava/lang/Object;)V")
  -- Additive small-capture thunk factory slice: the exact dynamic-thunk
  -- factories the lexical lowering emits for zero/one-capture thunks,
  -- verified against @ghcjvm.rts.Thunk.of0@\/@ofRef1@\/@ofWord1@\/
  -- @ofWord1Ref1@. Each shares the empty lane through the same
  -- constructor canonicalization as the array initializers, so no
  -- @new long[0]@\/@new Object[0]@ is retained; @of0@ is covered by
  -- the strict @Thunk(Info)@ window instead. No other Thunk entry
  -- admits here.
  , ("ghcjvm.rts.Thunk", "ofRef1", "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;")
  , ("ghcjvm.rts.Thunk", "ofWord1", "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;")
  , ("ghcjvm.rts.Thunk", "ofWord1Ref1", "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;")
  -- Additive MVar/fork scheduling slice: the exact runtime triple the
  -- MVar-sequencing spine emits for @fork#@, verified against
  -- @ghcjvm.rts.ForkOps.fork@. No other ForkOps entry admits.
  , ("ghcjvm.rts.ForkOps", "fork", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;")
  -- Additive sat-capture scheduling slice: the heap Pap descriptor
  -- factory the sat capture uses to derive the @PAP@-kind descriptor
  -- from the owned action @FUNCTION@ row name, verified against
  -- @ghcjvm.rts.Pap.descriptor@. The descriptor @Info@ is a heap
  -- object only, never an executable row; no other Pap entry admits.
  , ("ghcjvm.rts.Pap", "descriptor", "(Ljava/lang/String;)Lghcjvm/rts/Info;")
  -- See Note [Pap.ofN for sat capture]: the cloning capture factory.
  , papOfNTriple
  -- Blocking-resume frames the scheduler installs in @Fiber.next@
  -- before an MVar park, verified against @ContinueResume.frame@ and
  -- @MVarPutResume.frame@. No other frame constructor admits here.
  , ("ghcjvm.rts.ContinueResume", "frame", "()Lghcjvm/rts/Info;")
  , ("ghcjvm.rts.MVarPutResume", "frame", "()Lghcjvm/rts/Info;")
  -- Additive catch# scheduling slice: the exact compiled-handler
  -- install, verified against @CatchFrame.pushCompiled@ (CURRENT mask,
  -- handler closure, trampoline; atomic 1W3R reserve inside).
  , ("ghcjvm.rts.CatchFrame", "pushCompiled", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z")
  -- Additive STM worker slice: the exact transaction effect and retry
  -- signal the STM terminal lowerings emit, verified against
  -- @Stm.writeTVar@ (Stm.java:44, deferred write into
  -- @Fiber.currentTxn@, faults outside @atomically#@) and @Stm.retry@
  -- (Stm.java:53, marks the txn and raises @HsException.STM_RETRY@).
  -- No other Stm entry admits here; the remaining dispatch frames
  -- (@AtomicallyFrame@\/@CatchStmFrame@ pushes, @Stm.newTVar@\/
  -- @Stm.readTVarIO@) ride the owed application lanes, not this list.
  , ("ghcjvm.rts.Stm", "writeTVar", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")
  , ("ghcjvm.rts.Stm", "retry", "(Lghcjvm/rts/Fiber;)I")
  -- Additive STM application slice: the exact dispatch-frame install
  -- and action entry the direct @catchRetry#@ and @catchSTM#@
  -- application lowerings emit, verified against
  -- @CatchRetryFrame.push@ (atomic 2W4R reserve, begins the left
  -- child), @CatchStmFrame.push@ (atomic 1W4R reserve, same two-object
  -- window) and @Stm.enterNullaryAction@ (void-step entry of the
  -- action Pap through @Apply.applyVoid@). The closed bool-push role
  -- in 'checkFrameDiscipline' pins the exact window; no other frame or
  -- nesting entry admits here.
  , ("ghcjvm.rts.CatchRetryFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")
  , ("ghcjvm.rts.CatchStmFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")
  , ("ghcjvm.rts.Stm", "enterNullaryAction", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
  -- Additive STM effects slice: the exact dispatch-frame install and
  -- building-block calls the implemented atomically#/newTVar#/
  -- readTVarIO# lowerings emit, verified against
  -- @AtomicallyFrame.push@ (atomic 1W3R reserve), @Stm.newTVar@
  -- (fresh TVar for an initial value) and @Stm.readTVarIO@
  -- (transactional read outside @atomically#@, verified against
  -- @Stm.java@). The closed bool-push role in 'checkFrameDiscipline'
  -- pins the exact reserve-free atomically window while the combined
  -- atomic-entry role pins the explicit-reserve bypass entry; no other
  -- frame or nesting entry admits here.
  , ("ghcjvm.rts.AtomicallyFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z")
  , ("ghcjvm.rts.Stm", "newTVar", "(Ljava/lang/Object;)Lghcjvm/rts/TVar;")
  , ("ghcjvm.rts.Stm", "readTVarIO", "(Lghcjvm/rts/TVar;)Ljava/lang/Object;")
  -- Additive Main print slice: the exact captured-array prefix copies
  -- the lazy print-finale lowering emits at every captured-closure
  -- allocation site, verified against @HeapClosureOps.captureWords@
  -- (@([JI)[J@) and @HeapClosureOps.captureRefs@
  -- (@([Ljava/lang/Object;I)[Ljava/lang/Object;@). Only the exact
  -- captured-thunk window below may carry these calls; no other
  -- static target admits here.
  , ("ghcjvm.rts.HeapClosureOps", "captureWords", "([JI)[J")
  , ("ghcjvm.rts.HeapClosureOps", "captureRefs", "([Ljava/lang/Object;I)[Ljava/lang/Object;")
  -- Additive parked-input scheduling slice: the exact runtime
  -- triples the parked awaitPark/readerChild transfers and the
  -- parked foreign leaves emit, verified against
  -- @ghcjvm.rts.ThreadOps.status@ (atomic int[] snapshot),
  -- @ghcjvm.rts.FdWaitOps.waitRead@ (synchronous fd park),
  -- @ghcjvm.rts.FdWrite.write@ (synchronous unsafe fd write) and
  -- @ghcjvm.rts.ErrorBelchOps.errorBelch2@ (frozen belch leg).
  -- No other ThreadOps/FdWaitOps/FdWrite/ErrorBelchOps entry admits.
  , ("ghcjvm.rts.ThreadOps", "status", "(Lghcjvm/rts/ThreadId;)[I")
  , ("ghcjvm.rts.FdWaitOps", "waitRead", "(Lghcjvm/rts/Fiber;J)I")
  , ("ghcjvm.rts.FdWrite", "write", "(JLjava/lang/Object;J)J")
  , ("ghcjvm.rts.ErrorBelchOps", "errorBelch2", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V")
  -- Additive nested-data-dispatch slice: the exact runtime triples the
  -- general reentrant-worker case lane emits, verified against
  -- @ghcjvm.rts.Con.make@ (real-Info constructor allocation for boxed
  -- terminals), @ghcjvm.rts.HeapClosureOps.refField@\/@wordField@
  -- (shape-agnostic field unpacking without naming shape classes),
  -- @java.util.Objects.equals@ (reference-identity comparison for
  -- @reallyUnsafePtrEquality#@) and @java.lang.Long.compareUnsigned@
  -- (unsigned word comparisons). See Note [Nested data dispatch with
  -- multi-save resumes] in ModuleRefCaseLower. No other entry admits.
  , ("ghcjvm.rts.Con", "make", "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Con;")
  , ("ghcjvm.rts.HeapClosureOps", "refField", "(Ljava/lang/Object;I)Ljava/lang/Object;")
  , ("ghcjvm.rts.HeapClosureOps", "wordField", "(Ljava/lang/Object;I)J")
  , ("java.util.Objects", "equals", "(Ljava/lang/Object;Ljava/lang/Object;)Z")
  , ("java.lang.Long", "compareUnsigned", "(JJ)I")
  ]

-- | Module-class tables the scaffold owns, read exactly as the
-- current Codegen emits: the imported-Info array
-- (Codegen.importLoad, 4591-4595) and the static-value array
-- (Codegen static-value loader, 4691-4694 and 7801-7804). Reads of any
-- other module field refuse; writes to generated tables refuse.
-- The constructor Info array @cons@ uses manifest constructor order; source
-- replay and the collection writer's constructor context bound its indices.
admittedModuleFields :: [(String, String)]
admittedModuleFields =
  [ ("imports", "[Lghcjvm/rts/Info;")
  , ("statics", "[Ljava/lang/Object;")
  , ("cons", "[Lghcjvm/rts/Info;")
  ]

-- | The admitted virtual calls: the slice-1 resume-Info push, closed
-- frame carriers, and bounded Fiber reference-bank operations. They ride the EXISTING
-- 'FInvokeVirtual' vocabulary gated by these exact triples -- no new
-- 'FinishedOp' constructor, closed vocabulary untouched. Verified
-- against the RTS @Fiber@ methods of the same names:
-- @pushInfo(Info)@ (pre-existing),
-- @reserve(int,int)boolean@,
-- @reserveCurrentSegment(int,int)boolean@ (growth without a segment spill),
-- @reserveFailed()int@ (the untouched failure status),
-- @pushW(long)void@,
-- @popR()Object@ (the return-Info pop, always discarded with @pop@),
-- @popW()long@.
admittedVirtuals :: [(String, String, String)]
admittedVirtuals =
  [ ("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V")
  , ("ghcjvm.rts.Fiber", "reserve", "(II)Z")
  , ("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z")
  , ("ghcjvm.rts.Fiber", "reserveFailed", "()I")
  , ("ghcjvm.rts.Fiber", "pushW", "(J)V")
  , ("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V")
  , ("ghcjvm.rts.Fiber", "takeR", "(I)Ljava/lang/Object;")
  , ("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;")
  , ("ghcjvm.rts.Fiber", "popW", "()J")
  -- Additive MVar/fork scheduling slice: the exact blocking transfer
  -- triples, verified against @ghcjvm.rts.MVar.put@\/@take@ (value in
  -- @f.r[1]@, take delivers @f.r[0]@, both return the @Abi@ status for
  -- direct return). No other MVar entry admits.
  , ("ghcjvm.rts.MVar", "put", "(Lghcjvm/rts/Fiber;)I")
  , ("ghcjvm.rts.MVar", "take", "(Lghcjvm/rts/Fiber;)I")
  -- Bank live-extent: the pure stale-bank clear between the saved
  -- pushes and the admitted transfer window (never inside it).
  , ("ghcjvm.rts.Fiber", "clearResultBank", "()V")
  ]

-- | Closed frame operations governed by the reserve-before-mutation
-- accounting, untouched failure return, typed payload pushes, and
-- return-Info/word pops. The old slice-1 @pushInfo@ precedent remains
-- valid by itself; ApplyFrame's newly admitted @pushInfo@ window joins
-- this role explicitly.
frameVirtuals :: [(String, String, String)]
frameVirtuals =
  [ ("ghcjvm.rts.Fiber", "reserve", "(II)Z")
  , ("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z")
  , ("ghcjvm.rts.Fiber", "reserveFailed", "()I")
  , ("ghcjvm.rts.Fiber", "pushW", "(J)V")
  , ("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V")
  , ("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;")
  , ("ghcjvm.rts.Fiber", "popW", "()J")
  ]

-- | Structural validation of one finished method: gate shapes, label
-- discipline, slot bounds, info agreement, the runtime-reference
-- whitelist, and the join to the module's validated tables. The
-- binding must be a provided planned binding whose recorded label
-- owns the method name; unknown Java references refuse.
--
-- The Pap operand check needs the validated module context: the full
-- supplied native methods whose info declarations the call's actual
-- loaded index resolves against. A method on its own never admits a
-- Pap call into another method's info; pass the actual collection.
validateFinishedMethod :: [LM.Identity] -> [(LM.Identity, Integer)] -> [FinishedMethod] -> FinishedMethod -> Either String ()
validateFinishedMethod = validateFinishedMethodWithPrivateInfos []

-- | Private declarations are source-owned (owner, global Info index) pairs.
-- They do not turn local binders into public LinkMetadata identities.
validateFinishedMethodWithPrivateInfos :: [(LM.Identity, Integer)] -> [LM.Identity] -> [(LM.Identity, Integer)] -> [FinishedMethod] -> FinishedMethod -> Either String ()
validateFinishedMethodWithPrivateInfos = validateFinishedMethodContext [] [] [] [] []

-- | Source projection, without importing the request model. The logical entry
-- is separate from the physical resume label; private entries are never CAFs.
data LexicalMethodScope = LexicalMethodScope
  { lmsOwner :: LM.Identity
  , lmsInfo :: MethodInfo
  , lmsEntry :: Int
  , lmsPrivate :: Bool
  } deriving (Eq, Show)

-- | One incoming result binding of a scheduling-spine resume, in
-- source order. @SpineRef@ stages the incoming @f.r[0]@ value into a
-- reference local; @SpineMVar@ projects it through the existing
-- @Con$R1.r0@ window into a reference local. The list may be empty
-- when the result is dead (or VOID-erased): no store is then emitted.
data SpineIncomingBinding = SpineRef Int | SpineMVar Int
  deriving (Eq, Show)

incomingSlot :: SpineIncomingBinding -> Int
incomingSlot (SpineRef slot) = slot
incomingSlot (SpineMVar slot) = slot

-- | Source-bound scheduling-spine scope. Unlike the generic one-REF
-- resume, a spine method pops exactly the declared LIFO payload
-- locals (@smsSavedLocals@, in pop order) and binds the declared
-- incoming result bindings before the info pop. Payload locals are
-- explicit source slots (not a dense prefix): real resumes keep
-- sparse banks such as @[6]@ or @[6,8]@. @smsSavedR@ must equal the
-- vector length (which must equal the placed info's @saved_r@); the
-- scope records the live locals that may hold values.
data SpineMethodScope = SpineMethodScope
  { smsOwner :: LM.Identity
  , smsInfo :: MethodInfo
  , smsSavedR :: Int
  , smsLiveLocals :: [Int]
  , smsSavedLocals :: [Int]
  , smsIncoming :: [SpineIncomingBinding]
  } deriving (Eq, Show)

-- | Required wire profile tag for a declared spine scope, distinct
-- from the method profile. The envelope carries scopes under the
-- optional top-level @spine_scopes@ array; each record conforms to
-- the @encodeFinishedMethodValue@ conventions below.
spineScopeProfile :: String
spineScopeProfile = "mplan-spine-scope-v1"

-- | Canonical scope encoding, using the existing @PJson@ carrier in
-- the @encodeFinishedMethodValue@ key style (sorted keys, full
-- canonical binding identity, exact canonical info record).
encodeSpineMethodScope :: SpineMethodScope -> PJson
encodeSpineMethodScope scope = PObj
  [ ("binding", encodeIdent (smsOwner scope))
  , ("incoming_bindings", PArr (map encodeIncoming (smsIncoming scope)))
  , ("info", encodeInfo (smsInfo scope))
  , ("profile", PStr spineScopeProfile)
  , ("saved_r_locals", PArr (map (PInt . toInteger) (smsSavedLocals scope)))
  ]
  where
    encodeIncoming (SpineRef slot) =
      PObj [("kind", PStr "ref"), ("slot", PInt (toInteger slot))]
    encodeIncoming (SpineMVar slot) =
      PObj [("kind", PStr "mvar"), ("slot", PInt (toInteger slot))]

-- | Literal triples retain occurrence multiplicity. Constructor rows retain
-- the validated source table order and complete layouts.
validateFinishedMethodWithLexicalInfos :: [LexicalMethodScope] -> [(LM.Identity,Int,Int)] -> [LM.Constructor] -> [LM.Identity] -> [(LM.Identity,Integer)] -> [FinishedMethod] -> FinishedMethod -> Either String ()
validateFinishedMethodWithLexicalInfos scope literals constructors =
  validateFinishedMethodContext [] scope [] literals constructors []

-- | Spine methods resolve through a source-bound scope: the entry
-- info, the saved payload count, and the live locals. Methods without
-- a spine scope keep the exact generic one-REF behaviour.
validateFinishedMethodWithSpineScopes :: [SpineMethodScope] -> [(LM.Identity,Int,Int)] -> [LM.Constructor] -> [LM.Identity] -> [(LM.Identity,Integer)] -> [FinishedMethod] -> FinishedMethod -> Either String ()
validateFinishedMethodWithSpineScopes spineScopes literals constructors =
  validateFinishedMethodContext [] [] spineScopes literals constructors []

validateFinishedMethodContext :: [AlgebraicProfile] -> [LexicalMethodScope] -> [SpineMethodScope] -> [(LM.Identity,Int,Int)] -> [LM.Constructor] -> [(LM.Identity,Integer)] -> [LM.Identity] -> [(LM.Identity,Integer)] -> [FinishedMethod] -> FinishedMethod -> Either String ()
validateFinishedMethodContext algebraicProfiles scope spineScopes literals constructors privateInfos provided labelMap moduleMethods m = do
  let ctx = "method(" ++ fmOwner m ++ "." ++ fmName m ++ ")"
  unless (fmBinding m `elem` provided)
    (Left ("unresolved method binding at " ++ ctx))
  -- Method identity is the full binding plus the role/global label:
  -- the label map may carry several entries per binding (the entry
  -- label today; an allocated resume label joins the same way), and
  -- the method name must agree with ANY of them. Single-entry
  -- callers keep the exact previous behaviour, messages included.
  -- One pass over the recorded labels: presence and name agreement
  -- share the same traversal instead of a comprehension plus an 'any'
  -- scan (See Note [B3 Finished Validate Perf]).
  let (hasRecord, nameAgrees) = strictFoldl
        (\(found, agrees) (binding, label) ->
          if binding /= fmBinding m then (found, agrees)
          else (True, agrees || fmName m == "b" ++ show label))
        (False, False) labelMap
  unless hasRecord
    (Left ("method binding without a recorded label at " ++ ctx))
  unless nameAgrees
    (Left ("method name disagrees with the recorded label at " ++ ctx))
  unless (isMethodOwner (fmOwner m))
    (Left ("method.owner is not hs/<unit>/<module slash> at " ++ ctx))
  unless (isMethodName (fmName m))
    (Left ("method.name is not b<label> at " ++ ctx))
  unless (fmDescriptor m == "(Lghcjvm/rts/Fiber;)I")
    (Left ("method.descriptor is not (Lghcjvm/rts/Fiber;)I at " ++ ctx))
  unless (2 <= fmMaxLocals m)
    (Left ("method.max_locals below receiver+fiber at " ++ ctx))
  let labels = [name | FLabel name <- fmCode m]
      labelSet = Set.fromList labels
  unless (hasNoDupsOnSet id labels)
    (Left ("duplicate label at " ++ ctx))
  -- One pass collects the four branch-target groups in code order with no
  -- intermediate (++) lists; groups are still validated goto-first, so the
  -- first reported offender matches the old traversal exactly
  -- (See Note [B3 Finished Validate Perf]).
  let (gotoTargets, ifneTargets, ifeqTargets, ifltTargets) = collectTargets (fmCode m)
  mapM_ (checkTarget labelSet ctx) gotoTargets
  mapM_ (checkTarget labelSet ctx) ifneTargets
  mapM_ (checkTarget labelSet ctx) ifeqTargets
  mapM_ (checkTarget labelSet ctx) ifltTargets
  unless (not (null (fmCode m)))
    (Left ("method without code at " ++ ctx))
  let indices = map miIndex (fmInfos m)
  unless (hasNoDupsOnSet id indices)
    (Left ("duplicate info index at " ++ ctx))
  mapM_ (checkInfo ctx) (fmInfos m)
  let lexical = any (\row -> lmsOwner row == fmBinding m && fmInfos m == [lmsInfo row]) scope
      algebraic = any (\profile -> apOwner profile == fmBinding m && any (\info -> fmInfos m==[info]) (apEntryInfo profile:apPrivateInfos profile)) algebraicProfiles
  mapM_ (\op -> if (lexical || algebraic) && contextualOp m op then Right () else checkOp ctx (fmOwner m) (fmMaxLocals m) op) (fmCode m)
  checkTableWindows ctx (fmOwner m) (fmCode m)
  checkConstructorTagWindows ctx (fmCode m)
  checkIntArrayCastWindows ctx (fmCode m)
  checkTVarCastWindows ctx (fmOwner m) (fmCode m)
  checkR2ReadWindows ctx (fmMaxLocals m) (fmCode m)
  checkR1ReadWindows ctx (fmMaxLocals m) (fmCode m)
  -- Duplicate source scopes never fall back to the generic lane: two
  -- records sharing one (owner, exact info) key are ambiguous, even
  -- when their payload/local vectors differ. Absent scopes keep the
  -- exact generic one-REF behaviour below.
  let scopeKeys = [(smsOwner s, smsInfo s) | s <- spineScopes]
      -- One 'Set' over the method infos replaces the per-scope linear
      -- 'elem' scan (See Note [B3 Finished Validate Perf]).
      infoSet = Set.fromList (map show (fmInfos m))
      scopeMatches =
        [s | s <- spineScopes, smsOwner s == fmBinding m, Set.member (show (smsInfo s)) infoSet]
  unless (hasNoDupsOnSet show scopeKeys)
    (Left ("duplicate scheduling spine scope at " ++ ctx))
  unless (length scopeMatches <= 1)
    (Left ("ambiguous spine scope at " ++ ctx))
  case spineScopeFor spineScopes m of
    Just spine -> do
      checkSpineEnterWindows ctx spine (fmMaxLocals m) (fmCode m)
      checkSpinePopWindows ctx spine (fmMaxLocals m) (fmInfos m) (fmCode m)
      -- The scope-declared incoming projection already passed the exact
      -- scoped prologue above; exempt exactly its @Con$R1@ casts from
      -- the generic enter window so scoped resumes pass while stray
      -- projections still refuse there.
      checkMVarEnterWindowsExcept ctx (fmMaxLocals m) (spineMVarCastPositions spine (fmCode m)) (fmCode m)
    Nothing -> do
      -- Validated single-reference field reads ('r1ReadCastPositions')
      -- skip the generic enter window exactly like scope-declared
      -- incoming projections do; everything else keeps the exact
      -- generic refusal.
      checkMVarEnterWindowsExcept ctx (fmMaxLocals m)
        (r1ReadCastPositions (fmMaxLocals m) (fmCode m)) (fmCode m)
      unless (lexical || algebraic) (checkSavedRefPopWindows ctx (fmOwner m) (fmMaxLocals m) (fmInfos m) (fmCode m))
  checkW1ReadWindows ctx (fmMaxLocals m) (fmCode m)
  checkApplyStatusWindows ctx (fmOwner m) moduleMethods (fmCode m)
  checkRaiseStatusWindows ctx (fmCode m)
  checkApplyFrameWindows ctx (fmCode m)
  checkTakeRWindows ctx (fmMaxLocals m) (fmCode m)
  checkMVarAllocWindows ctx (fmMaxLocals m) (fmCode m)
  checkMVarTransferWindows ctx (fmMaxLocals m) (fmCode m)
  checkCatchInstallWindows ctx (fmOwner m) (fmMaxLocals m) (fmCode m)
  checkNextResumeWindows ctx (fmCode m)
  checkForkWindows ctx (fmMaxLocals m) (fmCode m)
  checkModuleUnique ctx moduleMethods
  checkPapOperand ctx (fmOwner m) moduleMethods (fmCode m)
  unless algebraic (checkFrameDiscipline ctx (fmCode m))
  if algebraic then checkAlgebraicWindows algebraicProfiles constructors moduleMethods m
    else if lexical then checkLexicalWindows scope literals constructors moduleMethods m
    else if isCapturedThunkMethod m
      then checkCaptureThunkWindows ctx privateInfos provided labelMap moduleMethods m
      else checkPrivateThunkWindows ctx privateInfos provided labelMap moduleMethods m
  where
    checkTarget known c target =
      unless (target `Set.member` known)
        (Left ("branch to undefined label at " ++ c ++ ": " ++ target))

-- | Private declarations validate by real family: closed THUNK0 rows
-- keep the existing closed-THUNK0/target-provenance rule, while
-- captured W1 rows validate through the captured-thunk gate below
-- (the same recorded-label/after-primary/unique-target provenance,
-- with the gate's capture-geometry classifier in place of the
-- closed-geometry one). The module carrier passes ALL private rows to
-- EVERY non-spine method, so an ordinary sibling shares a module
-- with captured rows; a blanket closed-only rule would refuse it.
-- Anything neither closed nor captured still refuses.
-- Publish its fresh cell to an explicit REF ApplyFrame before
-- another operation can allocate or expose a semantic safe point. Ordinary
-- public CAF entries and standalone methods refuse.
checkPrivateThunkWindows :: String -> [(LM.Identity,Integer)] -> [LM.Identity] -> [(LM.Identity,Integer)] -> [FinishedMethod] -> FinishedMethod -> Either String ()
checkPrivateThunkWindows ctx privateInfos provided labels methods method = do
  unless (hasNoDupsOnSet show privateInfos) (Left ("duplicate private Info declaration at " ++ ctx))
  mapM_ declaration privateInfos
  let code = fmCode method
      news = [i | (i,FNew cls) <- zip [0::Int ..] code, cls == thunk]
      inits = [i | (i,FInvokeSpecial cls _ _) <- zip [0::Int ..] code, cls == thunk]
  unless (inits == map (+6) news) (Left ("ordinary Thunk constructor lacks its exact allocation window at " ++ ctx))
  -- Constructor-only leaf thunks also own application frames. Their source
  -- private declaration activates the same exact reservation/straight-line gate.
  let declaredPrivate = case fmInfos method of
        [info] -> (fmBinding method,toInteger (miIndex info)) `elem` privateInfos
        _ -> False
  unless (null news && not declaredPrivate) $ do
    current <- case fmInfos method of
      [info] | closedInfo info -> Right (miIndex info)
      _ -> Left ("ordinary Thunk allocation requires a closed THUNK0 method at " ++ ctx)
    let allocations = length [() | FNew cls <- code, cls `elem` [thunk,"ghcjvm.rts.Con$W1"]]
    unless (allocations `elem` [1,2] && all (\op -> case op of
        FNew cls -> cls `elem` [thunk,"ghcjvm.rts.Con$W1"]; _ -> True) code)
      (Left ("ordinary Thunk allocation exceeds its straight-line two-REF-frame reservation maximum at " ++ ctx))
    case code of
      FLabel _ : FLoadRef 1 : FLdcInt 0 : FLdcInt reserved
        : FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z" : FIfNe target
        : FLoadRef 1 : FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
        : FIReturn : FLabel ready : _ | target == ready && reserved == 2 * allocations -> Right ()
      _ -> Left ("ordinary Thunk allocation lacks its untouched exact REF reservation at " ++ ctx)
    let calls name = length [() | FInvokeVirtual "ghcjvm.rts.Fiber" n _ <- code, n == name]
        frames = length [() | FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;" <- code]
        straight op = case op of
          FLabel{} -> False; FGoto{} -> False; FIfNe{} -> False; FIfEq{} -> False; FIfLt{} -> False
          _ -> True
    unless (calls "pushR" == allocations && calls "pushInfo" == allocations && frames == allocations
        && calls "pushW" == 0 && calls "popR" == 0 && calls "popW" == 0
        && calls "reserve" == 1 && calls "reserveCurrentSegment" == 0
        && length (filter (== FIReturn) code) == 2 && all straight (drop 10 code))
      (Left ("ordinary Thunk allocation exceeds its straight-line two-REF-frame reservation maximum or exact allocation budget at " ++ ctx))
    mapM_ (allocation current code) news
  where
    thunk = "ghcjvm.rts.Thunk"
    closedInfo info = miKind info == Thunk && miFormalArity info == 0
      && miIncomingW info == 0 && miIncomingR info == 0
      && miSavedW info == 0 && miSavedR info == 0 && not (miCaptureFullWidth info)
    declaration pair@(owner,label) = do
      unless (owner `elem` provided && pair `elem` labels && label >= 0)
        (Left ("private Info lacks an owned recorded label at " ++ ctx))
      case [n | (binding,n) <- labels, binding == owner] of
        first:rest -> unless (label > foldr min first rest)
          (Left ("private Info aliases its public primary at " ++ ctx))
        [] -> Left ("private Info has no public primary at " ++ ctx)
      case [(m,info) | m <- methods, fmBinding m == owner, info <- fmInfos m, toInteger (miIndex info) == label] of
        [(m,info)] | fmInfos m == [info] && fmName m == "b"++show label
          && miName info == fmName m && fmOwner m == fmOwner method ->
            unless (closedInfo info || isCaptureGeometry info)
              (Left ("private Info is not one declared closed THUNK0 method at " ++ ctx))
        _ -> Left ("private Info is not one declared closed THUNK0 method at " ++ ctx)
    allocation current code i = case drop i code of
      FNew cls : FDup : FLoadRef 0
        : FGetField owner "infos" "[Lghcjvm/rts/Info;" : FLdcInt target : FArrayLoad
        : FInvokeSpecial initOwner "<init>" "(Lghcjvm/rts/Info;)V" : FStoreRef slot
        : FLoadRef 1 : FLoadRef root
        : FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
        : FLoadRef 1 : FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
        : FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V" : _
          | cls == thunk && initOwner == thunk && owner == fmOwner method
          , 2 <= slot && slot < fmMaxLocals method && root == slot
          , target > current && (fmBinding method,toInteger target) `elem` privateInfos
          , isClosedPrivateTarget (fmBinding method) target -> Right ()
      _ -> Left ("ordinary Thunk allocation is not a declared private constructor with immediate REF-frame rooting at " ++ ctx)
    -- A strict @Thunk(Info)@ allocation target must resolve to a
    -- CLOSED-geometry row. Captured W1 rows are declared private for
    -- their own family, but a strict site supplies no capture arrays,
    -- so targeting one would build a cell its info row misdescribes.
    isClosedPrivateTarget owner target =
      case [(m,info) | m <- methods, fmBinding m == owner
                     , info <- fmInfos m, toInteger (miIndex info) == toInteger target] of
        [(_,info)] -> closedInfo info
        _ -> False

-- | A method belongs to the captured-word print-closure family when at
-- least one of its @Thunk@ constructions uses the captured-array
-- @(Info, words, refs)@ initializer, or when its sole info row is a
-- captured-geometry @Thunk@ (the entered inner body allocates
-- nothing: the caller stages its cell). Ordinary closed-THUNK0
-- methods use the @(Info)@ initializer and never this one, so the
-- dispatch above routes the two families apart by construction.
captureThunkInitDesc :: String
captureThunkInitDesc = "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"

isCapturedThunkMethod :: FinishedMethod -> Bool
isCapturedThunkMethod m =
  FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" captureThunkInitDesc `elem` fmCode m
  || case fmInfos m of
    [info] -> isCaptureGeometry info
    _ -> False

-- | The exact capture geometry one entered print-closure @Thunk@ row
-- keeps: formal arity 1, one word in and saved, no refs, full width.
isCaptureGeometry :: MethodInfo -> Bool
isCaptureGeometry info = miKind info == Thunk && miFormalArity info == 1
  && miIncomingW info == 1 && miIncomingR info == 0
  && miSavedW info == 1 && miSavedR info == 0
  && miCaptureFullWidth info

-- | The captured-word print-closure family may construct a
-- @Thunk(Info, words, refs)@ only through the exact captured-array
-- window the lazy print-finale lowering emits: an 8-op bank scratch
-- stage, the 5-op @HeapClosureOps.captureWords@ prefix copy, the 5-op
-- @HeapClosureOps.captureRefs@ prefix copy (18 ops before @FNew@),
-- then @FNew@\/@FDup@, the owned @infos@ window at the declared
-- private target index, and the capture initializer into local 2.
-- Every @Thunk@ initializer in an allocating method must be this
-- capture initializer (no mixing with the strict @(Info)@ initializer
-- the ordinary private-thunk lane pins); every allocation target must
-- resolve to a unique declared same-owner private @Thunk@ row with
-- the exact capture geometry (never a public, undeclared or
-- wrong-kind row); single-info private closure bodies keep the
-- straight-line transfer discipline (no reserve, push or pop, no
-- allocation in the entered inner body, at most the allocation-site
-- locals). Source provenance stays in the envelope re-derivation
-- join; this gate pins the opcode window plus target provenance.
checkCaptureThunkWindows :: String -> [(LM.Identity,Integer)] -> [LM.Identity] -> [(LM.Identity,Integer)] -> [FinishedMethod] -> FinishedMethod -> Either String ()
checkCaptureThunkWindows ctx privateInfos provided labelMap moduleMethods method = do
  let code = fmCode method
      owner = fmOwner method
      entry = fmBinding method
      news = [i | (i, FNew cls) <- zip [0 :: Int ..] code, cls == thunkClass]
      inits = [d | FInvokeSpecial cls op d <- code, cls == thunkClass, op == "<init>"]
  unless (all (== captureThunkInitDesc) inits)
    (Left ("captured-thunk method mixes thunk initializers at " ++ ctx))
  mapM_ (allocationWindow entry owner code) news
  mapM_ infoGeometry (fmInfos method)
  case fmInfos method of
    [info] | miKind info == Thunk -> do
      unless (isCaptureGeometry info)
        (Left ("captured-thunk info row disagrees with the capture geometry at " ++ ctx))
      captureDeclaration entry info
      let frame op = case op of
            FInvokeVirtual "ghcjvm.rts.Fiber" name _ ->
              name `elem` ["reserve", "reserveCurrentSegment", "pushW", "pushR", "pushInfo", "popW", "popR"]
            _ -> False
      unless (not (any frame code) && fmMaxLocals method `elem` [2, 5])
        (Left ("captured-thunk private body leaves its straight-line transfer discipline at " ++ ctx))
      unless (miName info == fmName method)
        (Left ("captured-thunk private body disagrees with its method label at " ++ ctx))
    _ -> Right ()
  where
    thunkClass = "ghcjvm.rts.Thunk"
    infoGeometry info = case miKind info of
      Thunk -> unless (isCaptureGeometry info)
        (Left ("captured-thunk info row disagrees with the capture geometry at " ++ ctx))
      _ -> Right ()
    -- The declared provenance of one captured private row: an owned
    -- recorded label after the public primary, carried by exactly one
    -- same-owner method whose sole info row is that capture-geometry
    -- @Thunk@ under the row label. Adapts the ordinary private-thunk
    -- declaration rule to the capture geometry.
    captureDeclaration entry info = do
      let target = toInteger (miIndex info)
      unless (entry `elem` provided && (entry, target) `elem` privateInfos
        && (entry, target) `elem` labelMap && target >= 0)
        (Left ("captured-thunk row lacks an owned recorded private label at " ++ ctx))
      case [n | (binding, n) <- labelMap, binding == entry] of
        first : rest -> unless (target > foldr min first rest)
          (Left ("captured-thunk row aliases its public primary at " ++ ctx))
        [] -> Left ("captured-thunk row has no public primary at " ++ ctx)
      case [m | m <- moduleMethods, fmBinding m == entry
              , target `elem` map (toInteger . miIndex) (fmInfos m)] of
        [targetMethod] -> do
          unless (fmInfos targetMethod == [info] && isCaptureGeometry info
            && miName info == fmName targetMethod
            && fmName targetMethod == "b" ++ show target
            && fmOwner targetMethod == fmOwner method)
            (Left ("captured-thunk row is not one declared capture-geometry THUNK method at " ++ ctx))
        _ -> Left ("captured-thunk row lacks a unique declared target method at " ++ ctx)
    allocationWindow entry owner code i = do
      unless (i >= 18)
        (Left ("captured-thunk allocation leaves its exact captured-array window at " ++ ctx))
      target <- case drop (i - 18) code of
        FLoadRef 1 : FGetField fc1 "w" "[J" : FLdcInt 0
          : FLoadRef 1 : FGetField fc2 "w" "[J" : FLdcInt _lane
          : FArrayLoadLong : FArrayStoreLong
          : FLoadRef 1 : FGetField fc3 "w" "[J" : FLdcInt 1
          : FInvokeStatic oc1 "captureWords" dc1 : FStoreRef 3
          : FLoadRef 1 : FGetField fc4 "r" "[Ljava/lang/Object;" : FLdcInt 0
          : FInvokeStatic oc2 "captureRefs" dc2 : FStoreRef 4
          : FNew cls : FDup
          : FLoadRef 0 : FGetField own "infos" "[Lghcjvm/rts/Info;" : FLdcInt idx
          : FArrayLoad
          : FLoadRef 3 : FLoadRef 4
          : FInvokeSpecial ic "<init>" d : FStoreRef 2 : _
            | fc1 == fiber && fc2 == fiber && fc3 == fiber && fc4 == fiber
            , oc1 == "ghcjvm.rts.HeapClosureOps" && dc1 == "([JI)[J"
            , oc2 == "ghcjvm.rts.HeapClosureOps"
            , dc2 == "([Ljava/lang/Object;I)[Ljava/lang/Object;"
            , cls == thunkClass && ic == thunkClass && d == captureThunkInitDesc
            , own == owner -> Right (toInteger idx)
        _ -> Left ("captured-thunk allocation leaves its exact captured-array window at " ++ ctx)
      captureTarget entry target
      where fiber = "ghcjvm.rts.Fiber"
    -- The allocation target provenance: the constructor target index
    -- must be the declared private capture-geometry @Thunk@ row of
    -- this same entry (never a public, undeclared or wrong-kind row).
    captureTarget entry target = do
      unless (entry `elem` provided && (entry, target) `elem` privateInfos
        && (entry, target) `elem` labelMap)
        (Left ("captured-thunk allocation targets an undeclared row at " ++ ctx))
      case [m | m <- moduleMethods, fmBinding m == entry
              , target `elem` map (toInteger . miIndex) (fmInfos m)] of
        [targetMethod] -> case [info | info <- fmInfos targetMethod
                                     , toInteger (miIndex info) == target] of
          [info] -> unless (isCaptureGeometry info && miName info == fmName targetMethod
            && fmOwner targetMethod == fmOwner method)
            (Left ("captured-thunk allocation targets a non-captured row at " ++ ctx))
          _ -> Left ("captured-thunk allocation targets an ambiguous row at " ++ ctx)
        _ -> Left ("captured-thunk allocation lacks a unique declared target method at " ++ ctx)

-- | Table-read windows: a module-table array load (the owned @infos@
-- array, @imports@, @cons@ or @statics@) must be immediately consumed by
-- @ldc@+@aaload@, exactly as the current Codegen emits. A generated
-- table array reference can therefore never survive to a later store:
-- 'aastore' targets are fiber banks (mutable scratch by design), fresh
-- objects, or values already consumed through the window — never a live
-- generated table. This is the bounded nonescape obligation: no dataflow
-- framework, just the enforced read shape plus the opcode-sensitive
-- @putfield@ ban above.
checkTableWindows :: String -> String -> [FinishedOp] -> Either String ()
checkTableWindows ctx owner = go
  where
    go [] = Right ()
    go (FGetField o n d : FLdcInt _ : FArrayLoad : rest)
      | isTable o n d = go rest
    go (FGetField o n d : _)
      | isTable o n d =
          Left ("table array escapes its read window at " ++ ctx ++ ": " ++ o ++ "." ++ n)
    go (_ : rest) = go rest
    isTable o n d =
      o == owner
        && ( (n, d) == ("infos", "[Lghcjvm/rts/Info;")
              || (n, d) `elem` admittedModuleFields
           )

-- | Bounded JVM stack typing for constructor-tag inspection. The Fiber reference
-- bank yields Object; only its immediately loaded element may be cast to Con,
-- followed by the exact Con.info and Info.tag reads. The resulting int must be
-- consumed by ireturn or istore in the same physical window. The literal bank
-- index must fit the current 64-entry Fiber.r ABI bank. FinishedMethod does not
-- carry a unique code-label-to-MethodInfo link, so this slice does not infer a
-- narrower bound from incoming_r.
checkConstructorTagWindows :: String -> [FinishedOp] -> Either String ()
checkConstructorTagWindows ctx code = mapM_ checkAt [0 .. length code - 1]
  where
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    castOwner = "ghcjvm.rts.Con"
    r2Owner = "ghcjvm.rts.Con$R2"
    r1Owner = "ghcjvm.rts.Con$R1"
    mvarOwner = "ghcjvm.rts.MVar"
    tvarOwner = "ghcjvm.rts.TVar"
    intArrayOwner = "[I"
    threadIdOwner = "ghcjvm.rts.ThreadId"
    statusCall = FInvokeStatic "ghcjvm.rts.ThreadOps" "status" "(Lghcjvm/rts/ThreadId;)[I"
    isSlotLoad j = case atIndex code j of
      Just (FLoadRef _) -> True
      _ -> False
    conInfo = FGetField castOwner "info" "Lghcjvm/rts/Info;"
    infoTag = FGetField "ghcjvm.rts.Info" "tag" "I"
    checkAt i = case drop i code of
      -- R1/R2/W1/MVar/TVar casts admit their own bounded windows below;
      -- the exact int-array restore admits its own bank-fed unpack
      -- window in 'checkIntArrayCastWindows', never the Con.info/Info.tag
      -- branch that follows.
      FCheckCast cls : _ | cls `elem` [r1Owner, r2Owner, "ghcjvm.rts.Con$W1", mvarOwner, tvarOwner, intArrayOwner] -> Right ()
      FCheckCast cls : rest | cls == threadIdOwner -> do
        unless (i >= 1 && isSlotLoad (i - 1))
          (Left ("ThreadId cast is not fed by a slot load at " ++ ctx))
        case rest of
          op : _ | op == statusCall -> Right ()
          _ -> Left ("ThreadId cast does not feed the exact ThreadOps.status call at " ++ ctx)
      FCheckCast cls : rest -> do
        unless (cls == castOwner)
          (Left ("checkcast target is not ghcjvm.rts.Con at " ++ ctx))
        unless (i >= 4 && isRefArrayLoad (i - 4))
          (Left ("constructor cast is not fed by Fiber.r array load at " ++ ctx))
        case rest of
          x : y : terminal : _ | x == conInfo && y == infoTag ->
            unless (terminal == FIReturn || isIntStore terminal)
              (Left ("constructor tag int is not consumed by ireturn or istore at " ++ ctx))
          _ -> Left ("constructor cast lacks the exact Con.info/Info.tag read window at " ++ ctx)
      FGetField o n d : _
        | (o, n, d) == (castOwner, "info", "Lghcjvm/rts/Info;") ->
            unless (i > 0 && atIndex code (i - 1) == Just (FCheckCast castOwner))
              (Left ("Con.info read is not immediately preceded by checkcast Con at " ++ ctx))
        | (o, n, d) == ("ghcjvm.rts.Info", "tag", "I") ->
            unless (i > 0 && atIndex code (i - 1) == Just conInfo)
              (Left ("Info.tag read is not immediately preceded by Con.info at " ++ ctx))
      _ -> Right ()
    isIntStore (FStoreInt _) = True
    isIntStore _ = False
    isRefArrayLoad start = case drop start code of
      FLoadRef 1 : field : FLdcInt index : FArrayLoad : _ ->
        field == rBank && 0 <= index && index < fiberRegisterCapacity
      _ -> False

-- | Bounded int-array restore across the Fiber reference-bank erasure.
-- The bank yields @Object@, so the resumed snapshot must be restored to
-- the exact @int[]@ (@[I@) before the first indexed load, or the JVM
-- verifier rejects @iaload@ on @Object@. Only the immediately loaded
-- bank element may be cast, and the cast must feed an indexed
-- @iaload@ lane (@bipush index@, @FArrayLoadInt@, with @dup@ for every
-- lane but the last). Any other array target fails closed in 'checkOp';
-- the bank feed and the indexed use fail closed here.
checkIntArrayCastWindows :: String -> [FinishedOp] -> Either String ()
checkIntArrayCastWindows ctx code = mapM_ checkAt [0 .. length code - 1]
  where
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    intArrayOwner = "[I"
    checkAt i = case drop i code of
      FCheckCast cls : rest | cls == intArrayOwner -> do
        unless (i >= 4 && isRefArrayLoad (i - 4))
          (Left ("int-array cast is not fed by Fiber.r array load at " ++ ctx))
        case rest of
          FDup : FLdcInt _ : FArrayLoadInt : _ -> Right ()
          FLdcInt _ : FArrayLoadInt : _ -> Right ()
          _ -> Left ("int-array cast does not feed indexed iaload at " ++ ctx)
      _ -> Right ()
    isRefArrayLoad start = case drop start code of
      FLoadRef 1 : field : FLdcInt index : FArrayLoad : _ ->
        field == rBank && 0 <= index && index < fiberRegisterCapacity
      _ -> False

-- | Bounded TVar cast window for the STM worker slice. The Fiber reference
-- bank yields Object; only its immediately loaded element may be cast to
-- TVar, and the cast must feed the exact @Stm.writeTVar@ static through
-- the OWN module's statics table (whose triple is verified separately
-- in 'admittedStatics'). A forged TVar reference fails closed at the JVM
-- checkcast before any transaction state is touched; TVar is never
-- tag-dispatched, so no Con.info/tag tail is required. The saved-ref
-- force-read observe feeds the second admitted shape: the stored TVar
-- payload reloads from its local through @checkcast TVar@ into exactly
-- one @Stm.readTVarIO@ call whose result is stored, directly after the
-- atom unbox (the full pop\/store\/unbox\/reload\/store shape stays pinned
-- in 'checkSavedRefPopWindows'). Without the cast the JVM stream is
-- unverifiable (Object where TVar is required), so the unguarded shape
-- refuses. S4 entry/dispatch lowerings extend this window with their own
-- reviewed shapes, never by broadening this one.
checkTVarCastWindows :: String -> String -> [FinishedOp] -> Either String ()
checkTVarCastWindows ctx owner code = mapM_ checkAt [0 .. length code - 1]
  where
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    tvarOwner = "ghcjvm.rts.TVar"
    writeTVar = FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V"
    checkAt i = case drop i code of
      FCheckCast cls : _ | cls == tvarOwner ->
        if isObserveCast i then Right () else do
          unless (i >= 4 && isRefArrayLoad (i - 4))
            (Left ("TVar cast is not fed by Fiber.r array load at " ++ ctx))
          case drop (i + 1) code of
            FLoadRef 0 : FGetField o n d : FLdcInt _ : FArrayLoad : op : _
              | (o, n, d) == (owner, "statics", "[Ljava/lang/Object;")
              , op == writeTVar -> Right ()
            _ -> Left ("TVar cast does not feed the exact Stm.writeTVar window at " ++ ctx)
      _ -> Right ()
    isObserveCast j =
      j >= 3
      && isObserveFeed (take 3 (drop (j - 3) code))
      && case drop (j + 1) code of
        FInvokeStatic o n d : FStoreRef _ : _ ->
          (o, n, d) == ("ghcjvm.rts.Stm", "readTVarIO", "(Lghcjvm/rts/TVar;)Ljava/lang/Object;")
        _ -> False
    isObserveFeed [FGetField o n d, FStoreWord _, FLoadRef _] =
      (o, n, d) == ("ghcjvm.rts.Con$W1", "w0", "J")
    isObserveFeed _ = False
    isRefArrayLoad start = case drop start code of
      FLoadRef 1 : field : FLdcInt index : FArrayLoad : _ ->
        field == rBank && 0 <= index && index < fiberRegisterCapacity
      _ -> False

-- | Bounded R2-field extraction from Fiber.r: only the literal bank
-- element may be cast to Con.R2, then exactly r0/r1:Object is stored
-- in an ordinary reference local. No reference from the carrier can
-- escape through an arbitrary cast or field read.
checkR2ReadWindows :: String -> Int -> [FinishedOp] -> Either String ()
checkR2ReadWindows ctx maxLocals code = mapM_ checkAt [0 .. length code - 1]
  where
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    r2Owner = "ghcjvm.rts.Con$R2"
    checkAt i = case drop i code of
      FCheckCast cls : _ | cls == r2Owner -> do
        unless (i >= 4 && isRefArrayLoad (i - 4))
          (Left ("R2 cast is not fed by a bounded Fiber.r array load at " ++ ctx))
        case drop (i + 1) code of
          FGetField o n "Ljava/lang/Object;" : FStoreRef slot : _
            | o == r2Owner && n `elem` ["r0", "r1"] ->
                unless (2 <= slot && slot < maxLocals)
                  (Left ("R2 field is not stored to a bounded reference local at " ++ ctx))
          _ -> Left ("R2 cast lacks the exact r0/r1 reference-local window at " ++ ctx)
      FGetField o n d : _
        | o == r2Owner && n `elem` ["r0", "r1"] && d == "Ljava/lang/Object;" ->
            unless (i > 0 && atIndex code (i - 1) == Just (FCheckCast r2Owner)
                && case drop (i + 1) code of
                  FStoreRef slot : _ -> 2 <= slot && slot < maxLocals
                  _ -> False)
              (Left ("R2 field read is outside the exact reference-local window at " ++ ctx))
      _ -> Right ()
    isRefArrayLoad start = case drop start code of
      FLoadRef 1 : field : FLdcInt index : FArrayLoad : _ ->
        field == rBank && 0 <= index && index < fiberRegisterCapacity
      _ -> False

-- | Bounded single-reference extraction from Fiber.r: only the literal bank
-- element may be cast to Con.R1, then exactly r0:Object is stored
-- in an ordinary reference local. Mirrors 'checkR2ReadWindows' for the
-- one-field MVar carrier (@Con.java@ @R1@); no reference escapes through
-- another cast, field, or descriptor.
checkR1ReadWindows :: String -> Int -> [FinishedOp] -> Either String ()
checkR1ReadWindows ctx maxLocals code = mapM_ checkAt [0 .. length code - 1]
  where
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    r1Owner = "ghcjvm.rts.Con$R1"
    checkAt i = case drop i code of
      FCheckCast cls : _ | cls == r1Owner -> do
        unless (i >= 4 && isRefArrayLoad (i - 4))
          (Left ("R1 cast is not fed by a bounded Fiber.r array load at " ++ ctx))
        case drop (i + 1) code of
          FGetField o n "Ljava/lang/Object;" : FStoreRef slot : _
            | o == r1Owner && n == "r0" ->
                unless (2 <= slot && slot < maxLocals)
                  (Left ("R1 field is not stored to a bounded reference local at " ++ ctx))
          _ -> Left ("R1 cast lacks the exact r0 reference-local window at " ++ ctx)
      FGetField o n d : _
        | o == r1Owner && n == "r0" && d == "Ljava/lang/Object;" ->
            unless (i > 0 && atIndex code (i - 1) == Just (FCheckCast r1Owner)
                && case drop (i + 1) code of
                  FStoreRef slot : _ -> 2 <= slot && slot < maxLocals
                  _ -> False)
              (Left ("R1 field read is outside the exact reference-local window at " ++ ctx))
      _ -> Right ()
    isRefArrayLoad start = case drop start code of
      FLoadRef 1 : field : FLdcInt index : FArrayLoad : _ ->
        field == rBank && 0 <= index && index < fiberRegisterCapacity
      _ -> False

-- | MVar enter: the staged constructor value reloads from @Fiber.r@,
-- casts to the single-reference carrier, unwraps @r0@ into a bounded
-- reference local, publishes that local to @Fiber.r[0]@ for the resume,
-- and returns @RETURN@. The staged object code the spine selects is a
-- single reference-local load; the publish bank is always @r[0]@. Every
-- @Con$R1@ cast must sit in this window or in a validated exemption (a
-- scope-declared incoming projection or a validated single-reference
-- field read); a stale @CONTINUE@ publish, an unpublished payload, or a
-- mismatched publish root refuses.
-- | A spine scope matches by owner binding with its entry info
-- present. Duplicate keys and multiple matches refuse explicitly at
-- the call site before this lookup; only zero matches fall back to
-- the generic one-REF resume, which then refuses multi-payload methods.
spineScopeFor :: [SpineMethodScope] -> FinishedMethod -> Maybe SpineMethodScope
spineScopeFor scopes m = case [s | s <- scopes, smsOwner s == fmBinding m, smsInfo s `elem` fmInfos m] of
  [one] -> Just one
  _ -> Nothing

-- | Spine resume entry: the method opens on the Fiber reference bank
-- and every scope-declared local fits in max_locals. Payload and
-- incoming locals must be live; owner and exact info agreement is
-- checked by the pop window below.
checkSpineEnterWindows :: String -> SpineMethodScope -> Int -> [FinishedOp] -> Either String ()
checkSpineEnterWindows ctx spine maxLocals code = do
  let saved = smsSavedR spine
      payloadLocals = smsSavedLocals spine
      incomingLocals = map incomingSlot (smsIncoming spine)
  unless (0 <= saved && saved == length payloadLocals)
    (Left ("scheduling spine saved count disagrees with its payload vector at " ++ ctx))
  unless (all (\local -> 2 <= local && local < maxLocals) (payloadLocals ++ incomingLocals)
      && all (`elem` smsLiveLocals spine) (payloadLocals ++ incomingLocals)
      && hasNoDupsOnSet id (payloadLocals ++ incomingLocals))
    (Left ("scheduling spine live locals do not cover the payload bank at " ++ ctx))
  case code of
    FLabel _ : rest -> entryRest rest
    _ -> entryRest code
  where
    popTriple = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
    entryRest (FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;" : _) = Right ()
    entryRest (FLoadRef 1 : _ : _ : FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z" : _) = Right ()
    entryRest (FLoadRef 1 : pop : FPop : _)
      | null (smsIncoming spine) && pop == popTriple = Right ()
    entryRest _ = Left ("scheduling spine resume does not open on the bank bind or stable reserve at " ++ ctx)

-- | Spine resume prologue: the declared incoming bindings stage out
-- of bank slot zero (a plain REF store or the existing @Con$R1.r0@
-- projection), then the info pop and exactly the scope-declared
-- payload pops in LIFO order. The prologue is straight-line with
-- exact positions, so no allocation, call, or safe point can sit
-- between live-locals-only values. Payload values stay in their
-- source locals: no bank republish is forced. Methods without a
-- spine scope keep the legacy one-REF windows untouched.
checkSpinePopWindows :: String -> SpineMethodScope -> Int -> [MethodInfo] -> [FinishedOp] -> Either String ()
checkSpinePopWindows ctx spine maxLocals infos code = do
  let saved = smsSavedR spine
      payloadLocals = smsSavedLocals spine
      popTriple = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      popAt = [i | (i, op) <- zip [0 :: Int ..] code, op == popTriple]
      off = case code of (FLabel _ : _) -> 1; _ -> 0
  unless (saved == length payloadLocals)
    (Left ("scheduling spine saved count disagrees with its payload vector at " ++ ctx))
  unless (miSavedR (smsInfo spine) == saved && miSavedW (smsInfo spine) == 0)
    (Left ("scheduling spine scope saved lanes disagree with its info at " ++ ctx))
  unless (infos == [smsInfo spine])
    (Left ("scheduling spine resume does not carry its scope info at " ++ ctx))
  unless (miKind (smsInfo spine) == ReturnPoint
      && miIncomingR (smsInfo spine) `elem` [0, 1])
    (Left ("scheduling spine info is not the single-incoming resume at " ++ ctx))
  unless (if miIncomingR (smsInfo spine) == 0 then null (smsIncoming spine)
          else length (smsIncoming spine) <= 2)
    (Left ("scheduling spine incoming bindings disagree with its info at " ++ ctx))
  unless (length popAt == saved + 1)
    (Left ("scheduling spine resume does not pop the info plus saved payloads at " ++ ctx))
  infoPop <- case popAt of
    firstPop : _ -> Right firstPop
    _ -> Left ("scheduling spine resume has no info pop at " ++ ctx)
  unless (infoPop > 0 && infoPop + 1 < length code
      && atIndex code (infoPop - 1) == Just (FLoadRef 1) && atIndex code (infoPop + 1) == Just FPop)
    (Left ("scheduling spine resume does not begin with its exact Info pop at " ++ ctx))
  unless (off <= infoPop - 1)
    (Left ("scheduling spine resume does not bind the incoming result once at " ++ ctx))
  let parseFrom pos = matchIncoming code rBank (smsIncoming spine) pos
  found <- case (parseFrom off, parseFrom (off + 9)) of
    (Right found@(end, _), _) | end == infoPop - 1 -> Right (off, found)
    (_, Right found@(end, _)) | end == infoPop - 1 -> do
      checkSpinePrefix ctx code off
      Right (off + 9, found)
    (Right _, _) ->
      Left ("scheduling spine incoming bind is not adjacent to the info pop at " ++ ctx)
    (_, Right _) ->
      Left ("scheduling spine incoming bind is not adjacent to the info pop at " ++ ctx)
    _ -> Left ("scheduling spine resume does not bind the incoming result once at " ++ ctx)
  let (_, (_, parsed)) = found
      declared = [(kindOf b, incomingSlot b) | b <- smsIncoming spine]
  unless (parsed == declared)
    (Left ("scheduling spine incoming result is not in a safe live local at " ++ ctx))
  let incomingLocals = map incomingSlot (smsIncoming spine)
  unless (all (\local -> 2 <= local && local < maxLocals
        && local `notElem` payloadLocals
        && local `elem` smsLiveLocals spine) incomingLocals
      && hasNoDupsOnSet id incomingLocals)
    (Left ("scheduling spine incoming result is not in a safe live local at " ++ ctx))
  mapM_ (checkPayloadPop code infoPop) (zip [0 :: Int ..] payloadLocals)
  where
    kindOf (SpineRef _) = "ref"
    kindOf (SpineMVar _) = "mvar"
    matchIncoming _ops _bank [] pos = Right (pos, [])
    matchIncoming ops bank (SpineRef _ : rest) pos
      | pos + 4 < length ops
      , atIndex ops pos == Just (FLoadRef 1)
      , atIndex ops (pos + 1) == Just bank
      , atIndex ops (pos + 2) == Just (FLdcInt 0)
      , atIndex ops (pos + 3) == Just FArrayLoad
      , Just (FStoreRef slot) <- atIndex ops (pos + 4) = do
        (end, parsed) <- matchIncoming ops bank rest (pos + 5)
        Right (end, ("ref", slot) : parsed)
    matchIncoming ops bank (SpineMVar _ : rest) pos
      | pos + 6 < length ops
      , atIndex ops pos == Just (FLoadRef 1)
      , atIndex ops (pos + 1) == Just bank
      , atIndex ops (pos + 2) == Just (FLdcInt 0)
      , atIndex ops (pos + 3) == Just FArrayLoad
      , atIndex ops (pos + 4) == Just (FCheckCast "ghcjvm.rts.Con$R1")
      , atIndex ops (pos + 5) == Just (FGetField "ghcjvm.rts.Con$R1" "r0" "Ljava/lang/Object;")
      , Just (FStoreRef slot) <- atIndex ops (pos + 6) = do
        (end, parsed) <- matchIncoming ops bank rest (pos + 7)
        Right (end, ("mvar", slot) : parsed)
    matchIncoming _ _ _ _ =
      Left ("scheduling spine incoming bind is not adjacent to the info pop at " ++ ctx)
    checkPayloadPop ops base (i, local) = do
      let p = base + 3 + 3 * i
      unless (p + 1 < length ops && atIndex ops p == Just (FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;")
          && atIndex ops (p - 1) == Just (FLoadRef 1) && atIndex ops (p + 1) == Just (FStoreRef local))
        (Left ("scheduling spine payload pop is outside its dense window at " ++ ctx))

-- | The optional exact reserve prefix abuts the incoming bind: the
-- stable current-segment call with its immediate untouched failure
-- return. No call, allocation, or status op may sit between the
-- reserve and the bind or between the bind and the info pop, so the
-- prefix is a straight-line no-safe-point region by construction.
checkSpinePrefix :: String -> [FinishedOp] -> Int -> Either String ()
checkSpinePrefix ctx code off =
  case take 9 (drop off code) of
    [FLoadRef 1, FLdcInt _, FLdcInt _,
     FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z",
     FIfNe target, FLoadRef 1,
     FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I",
     FIReturn, FLabel label] ->
      unless (target == label)
        (Left ("scheduling spine reserve failure path is not untouched at " ++ ctx))
    _ -> Left ("scheduling spine reserve prefix is not exact at " ++ ctx)

-- | Cast positions of the validated single-reference field read
-- window ('checkR1ReadWindows'): a bounded @Fiber.r@ array load feeding
-- the cast with the exact @r0@ reference-local store after it. The
-- source-driven resume projection ('resumeFieldReads' in
-- ModuleLexicalThunkMethods) emits exactly this window, so the generic
-- enter gate exempts it while stray projections still refuse there.
-- See Note [General lexical multi-way resume dispatch] in
-- ModuleLexicalThunkMethods.
r1ReadCastPositions :: Int -> [FinishedOp] -> [Int]
r1ReadCastPositions maxLocals code = [i | i <- [0 .. length code - 1], isReadCast i]
 where
  rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  r1Owner = "ghcjvm.rts.Con$R1"
  isReadCast i = case drop i code of
    FCheckCast cls : _ | cls == r1Owner -> i >= 4 && isRefArrayLoad (i - 4) && hasFieldStore (i + 1)
    _ -> False
  isRefArrayLoad start = case drop start code of
    FLoadRef 1 : field : FLdcInt index : FArrayLoad : _ ->
      field == rBank && 0 <= index && index < fiberRegisterCapacity
    _ -> False
  hasFieldStore next = case drop next code of
    FGetField o n "Ljava/lang/Object;" : FStoreRef slot : _
      | o == r1Owner && n == "r0" -> 2 <= slot && slot < maxLocals
    _ -> False

-- | Generic enter check with exact exemptions: cast positions parsed by
-- 'checkSpinePopWindows' as the scope-declared incoming projection skip
-- the generic stage/read/publish window (the scoped prologue already
-- validated them). Every other cast keeps the exact generic refusal.
checkMVarEnterWindowsExcept :: String -> Int -> [Int] -> [FinishedOp] -> Either String ()
checkMVarEnterWindowsExcept ctx maxLocals exempt code = mapM_ checkAt [0 .. length code - 1]
  where
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    r1Owner = "ghcjvm.rts.Con$R1"
    checkAt i = case drop i code of
      FCheckCast cls : _ | cls == r1Owner, i `notElem` exempt ->
        unless (i >= 9 && isEnterWindow (drop (i - 9) code))
          (Left ("R1 enter is outside the exact stage/read/publish window at " ++ ctx))
      _ -> Right ()
    isEnterWindow ops = case ops of
      FLoadRef 1 : field0 : FLdcInt stageIx : FLoadRef s : FArrayStore
        : FLoadRef 1 : field1 : FLdcInt reloadIx : FArrayLoad
        : FCheckCast cls : FGetField o n d : FStoreRef f
        : FLoadRef 1 : field2 : FLdcInt 0 : FLoadRef root : FArrayStore
        : FLdcInt 2 : FIReturn : _
        | field0 == rBank && field1 == rBank && field2 == rBank
        , 0 <= stageIx && stageIx < fiberRegisterCapacity
        , 0 <= reloadIx && reloadIx < fiberRegisterCapacity
        , stageIx == reloadIx
        , cls == r1Owner && (o, n, d) == (r1Owner, "r0", "Ljava/lang/Object;")
        , 2 <= s && s < maxLocals
        , 2 <= f && f < maxLocals && root == f -> True
      _ -> False

-- | Cast positions of the scope-declared @MVar@ incoming projections at
-- the validated prologue site (after the optional leading label and the
-- optional exact stable reserve prefix). Only casts at the exact bind
-- site the scoped prologue validated are reported: a stray projection
-- elsewhere yields no exemption and still refuses in the generic enter
-- window.
spineMVarCastPositions :: SpineMethodScope -> [FinishedOp] -> [Int]
spineMVarCastPositions spine code =
  let popTriple = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      infoPop = case [i | (i, op) <- zip [0 :: Int ..] code, op == popTriple] of
        (p : _) -> p
        _ -> -1
      off = case code of (FLabel _ : _) -> 1; _ -> 0
      lens = [if isMVar b then 7 else 5 | b <- smsIncoming spine]
      total = sum lens
      start
        | off + total == infoPop - 1 = off
        | off + 9 + total == infoPop - 1 = off + 9
        | otherwise = -1
      offsets = take (length lens) (scanl (+) 0 lens)
      castsAt s = [s + k + 4 | (k, b) <- zip offsets (smsIncoming spine), isMVar b]
      casts = if start < 0 then [] else castsAt start
  in if all (\p -> atIndex code p == Just (FCheckCast "ghcjvm.rts.Con$R1")) casts
    then casts
    else []
  where
    isMVar (SpineMVar _) = True
    isMVar _ = False

-- | A boxed single-word constructor returns in the REF bank. Extract its
-- payload only through the exact W1 cast/field window, consuming the long
-- into two ordinary local slots. This is structural carrier validation;
-- source-aware assembly must separately prove the constructor and compare
-- the complete emitted method. It does not authorize arbitrary unboxing.
checkW1ReadWindows :: String -> Int -> [FinishedOp] -> Either String ()
checkW1ReadWindows ctx maxLocals code = mapM_ checkAt [0 .. length code - 1]
  where
    w1Owner = "ghcjvm.rts.Con$W1"
    payload = FGetField w1Owner "w0" "J"
    checkAt i = case drop i code of
      FCheckCast cls : rest | cls == w1Owner -> do
        unless (i >= 4 && isRefArrayLoad (i - 4))
          (Left ("W1 cast is not fed by a bounded Fiber.r array load at " ++ ctx))
        case rest of
          field : FStoreWord slot : _ | field == payload && wordSlot slot -> Right ()
          _ -> Left ("W1 cast lacks the exact word-local read window at " ++ ctx)
      field : rest | field == payload ->
        unless (i > 0 && atIndex code (i - 1) == Just (FCheckCast w1Owner)
            && case rest of FStoreWord slot : _ -> wordSlot slot; _ -> False)
          (Left ("W1 field read is outside the exact word-local window at " ++ ctx))
      _ -> Right ()
    wordSlot slot = 2 <= slot && slot < maxLocals - 1
    isRefArrayLoad start = case drop start code of
      FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
        : FLdcInt index : FArrayLoad : _ -> 0 <= index && index < fiberRegisterCapacity
      _ -> False

-- | One saved REF may be popped only after the resume has first popped
-- its own Info. The payload is immediately copied into its source local
-- and restored to Fiber.r[0] before any other operation or call can
-- expose it as the sole Java-local root.
checkSavedRefPopWindows :: String -> String -> Int -> [MethodInfo] -> [FinishedOp] -> Either String ()
checkSavedRefPopWindows ctx owner maxLocals infos code =
  let popTriple = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      ordinaryReserve = FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
      stableReserve = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
      popAt = [i | (i, op) <- zip [0 :: Int ..] code, op == popTriple]
      savedAt = [i | i <- popAt, case drop (i + 1) code of FStoreRef _ : _ -> True; _ -> False]
      ordinaryAt = [i | (i, op) <- zip [0 :: Int ..] code, op == ordinaryReserve]
      stableAt = [i | (i, op) <- zip [0 :: Int ..] code, op == stableReserve]
      hasReserve = not (null ordinaryAt && null stableAt)
  in if null savedAt then Right () else do
    info <- case infos of
      [one] -> Right one
      _ -> Left ("saved REF resume does not have exactly one info at " ++ ctx)
    let voidIncoming = miIncomingR info == 0 && miIncomingW info == 0
        -- See Note [Nested data dispatch with multi-save resumes] in
        -- ModuleRefCaseLower: the general reentrant-worker case lane
        -- saves any number of references across a suspension, so the
        -- payload count agrees with the saved-ref claim instead of
        -- being pinned to one. Words still refuse here: word saves
        -- ride the separate word-save lane, never this one.
        nSaved = length savedAt
    unless (miKind info == ReturnPoint && miSavedW info == 0 && miSavedR info == nSaved
        && (miIncomingR info == 1 || voidIncoming))
      (Left ("saved REF pop is not the exact one-REF resume info at " ++ ctx))
    unless (length popAt == nSaved + 1)
      (Left ("saved REF resume does not have one Info pop and one payload pop at " ++ ctx))
    (infoPop, payloadPops) <- case (popAt, savedAt) of
      (firstPop : rest, stored) | rest == stored -> Right (firstPop, stored)
      _ -> Left ("saved REF resume pop order is invalid at " ++ ctx)
    unless (infoPop > 0 && infoPop + 1 < length code
        && atIndex code (infoPop - 1) == Just (FLoadRef 1)
        && atIndex code (infoPop + 1) == Just FPop)
      (Left ("saved REF resume does not begin with its exact Info pop at " ++ ctx))
    -- A wait/yield can return VOID while preserving one saved REF.
    -- It has no incoming reference to observe or force: admit only
    -- the two immediate re-rooting windows, with the same receiver,
    -- local bounds and reserve checks enforced below. With multi-save
    -- resumes every payload pop carries its own window; only the
    -- first pop keeps the legacy immediate adjacency to the Info
    -- discard, later pops just need the fiber receiver.
    let simpleRootAt p = case drop p code of
          FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;" : FStoreRef local
            : FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
            : FLdcInt 0 : FLoadRef root : FArrayStore : _ -> local == root
          FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;" : FStoreRef local
            : FLoadRef 1 : FLoadRef root
            : FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V" : _ -> local == root
          _ -> False
    when (voidIncoming && not (all simpleRootAt payloadPops))
      (Left ("VOID saved REF payload lacks its immediate local-root window at " ++ ctx))
    let checkPayload isFirst payloadPop = do
          unless (not isFirst || payloadPop == infoPop + 3)
            (Left ("saved REF payload pop lacks the Fiber receiver at " ++ ctx))
          unless (atIndex code (payloadPop - 1) == Just (FLoadRef 1))
            (Left ("saved REF payload pop lacks the Fiber receiver at " ++ ctx))
          case drop payloadPop code of
            FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;" : FStoreRef local
              : FLoadRef 1
              : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
              : FLdcInt 0 : FLoadRef root : FArrayStore : _ ->
                unless (2 <= local && local < maxLocals && root == local)
                  (Left ("saved REF payload is not restored from its bounded local root at " ++ ctx))
            -- Two-channel force resumes re-root the saved payload on the
            -- fiber operand stack (for the paired resume to pop) instead of
            -- restoring it to Fiber.r[0]: pop, store, and immediately push
            -- back the same bounded local behind the fiber receiver, with no
            -- intervening call. The payload never sits as the sole Java-local
            -- root: the first call after the pop already sees it fiber-rooted.
            FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;" : FStoreRef local
              : FLoadRef 1 : FLoadRef local'
              : FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V" : _ ->
                unless (2 <= local && local < maxLocals && local' == local)
                  (Left ("saved REF payload is not pushed back from its bounded local root at " ++ ctx))
            -- Force-read resumes observe the saved TVar through exactly one
            -- pinned Stm.readTVarIO call: pop, store, the atom unbox to a
            -- word local (no calls), then the stored TVar reloaded through
            -- checkcast TVar as the call's sole argument with the result
            -- stored. No other call may appear between the store and the
            -- observe call, and the observed TVar must be the stored payload.
            -- The cast keeps the JVM stream verifiable (Object to TVar); the
            -- unguarded shape without it refuses. The lane pins this exact
            -- shape in its own force-read checks.
            FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;" : FStoreRef local
              : FLoadRef 1
              : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
              : FLdcInt 0 : FArrayLoad
              : FCheckCast "ghcjvm.rts.Con$W1" : FGetField "ghcjvm.rts.Con$W1" "w0" "J"
              : FStoreWord _ : FLoadRef local'
              : FCheckCast "ghcjvm.rts.TVar"
              : FInvokeStatic "ghcjvm.rts.Stm" "readTVarIO" "(Lghcjvm/rts/TVar;)Ljava/lang/Object;"
              : FStoreRef _ : _ ->
                unless (2 <= local && local < maxLocals && local' == local)
                  (Left ("saved REF observe is not fed by its stored TVar payload at " ++ ctx))
            -- Force resumes carry the saved TVar in its Java local across the
            -- atom unbox and the empty-env worker capture into the guarded
            -- ref+word Apply chain: pop, store, the exact W1 unbox to a word
            -- local (no calls), the exact empty-env Pap capture in either
            -- admitted form (empty word, ref and tag arrays, the Pap
            -- descriptor static on the worker Info name, the Pap <init> with
            -- arityLeft 3, stored to the action slot; or the worker Info
            -- through the admitted Pap.ofFunction triple, stored to an
            -- action slot holding no live tv), the result-resume pushInfo,
            -- then Apply.applyRef fed by the fiber, the captured action slot
            -- and the SAME tv local. The first call that can suspend is the
            -- applyRef with the tv as an explicit operand, so the tv stays
            -- host-GC-rooted in its local throughout. Every call between the
            -- store and the reload is pinned by triple; anything else falls
            -- through to the refusal below. The guarded ref+word chain past
            -- the applyRef stays owned by the Apply status windows.
            (FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;" : FStoreRef local
              : rest)
              | isForceTvCarryTail owner maxLocals local rest -> do
                unless (2 <= local && local < maxLocals)
                  (Left ("saved REF force carry is not fed by its bounded tv local at " ++ ctx))
                checkForceTvCarryPins ctx local rest
            _ -> Left ("saved REF payload pop is outside the immediate local-root window at " ++ ctx)
    mapM_ (uncurry checkPayload) (zip (True : repeat False) payloadPops)
    when hasReserve $ case (ordinaryAt, stableAt) of
      ([], [reserveIndex]) -> do
        unless (reserveIndex < infoPop - 1)
          (Left ("saved REF pop is not after its stable reserve at " ++ ctx))
        case drop reserveIndex code of
          FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
            : FIfNe target : FLoadRef 1
            : FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
            : FIReturn : FLabel label : _ ->
              unless (target == label)
                (Left ("saved REF reserve failure path is not untouched at " ++ ctx))
          _ -> Left ("saved REF reserve lacks its immediate failure return at " ++ ctx)
      _ -> Left ("saved REF pop requires one stable current-segment reserve at " ++ ctx)

-- | Force-resume TVar carry tail: the exact op sequence the nested
-- private handler force method emits between the saved-payload store
-- and the @Apply.applyRef@ reload. The stored local is the tv; the
-- tail must hold the atom unbox of @Fiber.r[0]@ to a bounded word
-- local (no calls), the exact empty-env @Pap@ capture in either
-- admitted form (the cloning capture: empty word, ref and tag arrays
-- into pairwise-distinct bounded scratch slots, the worker @Info@
-- name through @Pap.descriptor@, the worker @Info@ through
-- @Pap.\<init\>@ with arityLeft 3, stored to a bounded action slot
-- disjoint from the scratch; or the shared-empty capture: the worker
-- @Info@ through the admitted @Pap.ofFunction@ triple, stored to a
-- bounded action slot holding no live tv), the result-resume
-- @pushInfo@, and finally @Apply.applyRef@ fed by the fiber, the
-- captured action slot and the same tv local. Only the pinned calls
-- may appear between the store and the reload (descriptor static,
-- Pap @\<init\>@ or @ofFunction@, result @pushInfo@, each matched by
-- triple); the tv bound itself is checked by the caller so the
-- refusal names the tv local. Local-flow pins (a JVM long occupies
-- two locals) are checked separately in 'checkForceTvCarryPins' so
-- each aliasing shape refuses with its own message.
isForceTvCarryTail :: String -> Int -> Int -> [FinishedOp] -> Bool
isForceTvCarryTail owner maxLocals tv rest = case rest of
  (FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    : FLdcInt 0 : FArrayLoad
    : FCheckCast "ghcjvm.rts.Con$W1" : FGetField "ghcjvm.rts.Con$W1" "w0" "J"
    : FStoreWord word
    : FLoadRef 0 : FGetField o1 n1 d1 : FLdcInt _ : FArrayLoad
    : FInvokeStatic po pn pd
    : FStoreRef action
    : FLoadRef 1 : FLoadRef 0 : FGetField o3 n3 d3 : FLdcInt resultIdx : FArrayLoad
    : FInvokeVirtual vo vn vd
    : FLoadRef 1 : FLoadRef action2 : FLoadRef tv2
    : FInvokeStatic fo fn fd : _)
    | (o1, n1, d1) == (owner, "infos", "[Lghcjvm/rts/Info;")
    , (o3, n3, d3) == (owner, "infos", "[Lghcjvm/rts/Info;")
    , (po, pn, pd) == ( "ghcjvm.rts.Pap", "ofFunction"
                      , "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;")
    , (vo, vn, vd) == ("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V")
    , (fo, fn, fd) == ( "ghcjvm.rts.Apply", "applyRef"
                      , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
    , action2 == action
    , tv2 == tv
    , tv /= action
    , resultIdx >= 0
    , 2 <= word && word < maxLocals - 1
    , 2 <= action && action < maxLocals -> True
  (FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    : FLdcInt 0 : FArrayLoad
    : FCheckCast "ghcjvm.rts.Con$W1" : FGetField "ghcjvm.rts.Con$W1" "w0" "J"
    : FStoreWord word
    : FNewWordArray 0 : FStoreRef ws
    : FNewRefArray 0 : FStoreRef rs
    : FNewByteArray 0 : FStoreRef ts
    : FLoadRef 0 : FGetField o1 n1 d1 : FLdcInt funIdx : FArrayLoad
    : FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
    : FInvokeStatic po pn pd
    : FLoadRef 0 : FGetField o2 n2 d2 : FLdcInt funIdx2 : FArrayLoad
    : FLoadRef ws2 : FLoadRef rs2 : FLoadRef ts2 : FLdcInt arity
    : FInvokeStatic qo qn qd : FStoreRef action
    : FLoadRef 1 : FLoadRef 0 : FGetField o3 n3 d3 : FLdcInt resultIdx : FArrayLoad
    : FInvokeVirtual vo vn vd
    : FLoadRef 1 : FLoadRef action2 : FLoadRef tv2
    : FInvokeStatic fo fn fd : _)
    | (o1, n1, d1) == (owner, "infos", "[Lghcjvm/rts/Info;")
    , (o2, n2, d2) == (owner, "infos", "[Lghcjvm/rts/Info;")
    , (o3, n3, d3) == (owner, "infos", "[Lghcjvm/rts/Info;")
    , (po, pn, pd) == ("ghcjvm.rts.Pap", "descriptor", "(Ljava/lang/String;)Lghcjvm/rts/Info;")
    , (qo, qn, qd) == papOfNTriple
    , (vo, vn, vd) == ("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V")
    , (fo, fn, fd) == ("ghcjvm.rts.Apply", "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
    , funIdx == funIdx2
    , ws2 == ws && rs2 == rs && ts2 == ts
    , arity == 3
    , action2 == action
    , tv2 == tv
    , resultIdx >= 0
    , 2 <= word && word < maxLocals - 1
    , all (\s -> 2 <= s && s < maxLocals) [ws, rs, ts, action]
    , allDistinct4 ws rs ts action
    , tv `notElem` [ws, rs, ts, action] -> True
  _ -> False

-- | Local-flow pins for the force-resume TVar-carry tail. The tail
-- matched by 'isForceTvCarryTail' keeps the unboxed word in its local
-- across the empty-env @Pap@ capture and the guarded @Apply@ chain, so
-- a forged scratch alias could overwrite the word before its use. The
-- pins close that window against the emitter slot plan (word long in
-- 2\/3, capture scratch\/action in 4\/5\/6\/7, tv in 8): the stored tv
-- must avoid BOTH word locals (a long occupies two slots), every
-- capture slot of the cloning form (words, refs, tags, action) must
-- avoid BOTH live long slots (the generic constructed-Pap pairwise
-- scratch check is not enough; the shared-empty form has no scratch
-- slots, only the tv-disjoint action slot), and the later
-- @Apply.applyWord@ must reload the SAME earlier unboxed word local.
-- Each shape refuses with its own message.
checkForceTvCarryPins :: String -> Int -> [FinishedOp] -> Either String ()
checkForceTvCarryPins ctx tv rest = case rest of
  (FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    : FLdcInt 0 : FArrayLoad
    : FCheckCast "ghcjvm.rts.Con$W1" : FGetField "ghcjvm.rts.Con$W1" "w0" "J"
    : FStoreWord word
    : FLoadRef 0 : FGetField _ _ _ : FLdcInt _ : FArrayLoad
    : FInvokeStatic _ _ _
    : FStoreRef action
    : FLoadRef 1 : FLoadRef 0 : FGetField _ _ _ : FLdcInt _ : FArrayLoad
    : FInvokeVirtual _ _ _
    : FLoadRef 1 : FLoadRef _ : FLoadRef tvLocal
    : FInvokeStatic _ _ _
    : FDup : FLdcInt negTwo : FIAdd : FIfEq g1 : FIReturn : FLabel g1' : FPop
    : FLoadRef 1 : FLoadRef 1 : FGetField bo bn bd : FLdcInt 0 : FArrayLoad
    : FLoadWord wordReload
    : FInvokeStatic wo wn wd : _)
    | negTwo == -2 && g1 == g1'
    , (bo, bn, bd) == ("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
    , (wo, wn, wd) == ("ghcjvm.rts.Apply", "applyWord", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")
    , tvLocal == tv
    , tv /= action -> do
        unless (tv /= word && tv /= word + 1)
          (Left ("saved REF force carry tv aliases the unboxed word locals at " ++ ctx))
        unless (wordReload == word)
          (Left ("saved REF force carry applyWord does not reload the unboxed word local at " ++ ctx))
  (FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    : FLdcInt 0 : FArrayLoad
    : FCheckCast "ghcjvm.rts.Con$W1" : FGetField "ghcjvm.rts.Con$W1" "w0" "J"
    : FStoreWord word
    : FNewWordArray 0 : FStoreRef ws
    : FNewRefArray 0 : FStoreRef rs
    : FNewByteArray 0 : FStoreRef ts
    : FLoadRef 0 : FGetField _ _ _ : FLdcInt _ : FArrayLoad
    : FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
    : FInvokeStatic _ _ _
    : FLoadRef 0 : FGetField _ _ _ : FLdcInt _ : FArrayLoad
    : FLoadRef _ : FLoadRef _ : FLoadRef _ : FLdcInt _
    : FInvokeStatic _ _ _ : FStoreRef action
    : FLoadRef 1 : FLoadRef 0 : FGetField _ _ _ : FLdcInt _ : FArrayLoad
    : FInvokeVirtual _ _ _
    : FLoadRef 1 : FLoadRef _ : FLoadRef _
    : FInvokeStatic _ _ _
    : FDup : FLdcInt negTwo : FIAdd : FIfEq g1 : FIReturn : FLabel g1' : FPop
    : FLoadRef 1 : FLoadRef 1 : FGetField bo bn bd : FLdcInt 0 : FArrayLoad
    : FLoadWord wordReload
    : FInvokeStatic wo wn wd : _)
    | negTwo == -2 && g1 == g1'
    , (bo, bn, bd) == ("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
    , (wo, wn, wd) == ("ghcjvm.rts.Apply", "applyWord", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I") -> do
        unless (tv /= word && tv /= word + 1)
          (Left ("saved REF force carry tv aliases the unboxed word locals at " ++ ctx))
        unless (all (\s -> s /= word && s /= word + 1) [ws, rs, ts, action])
          (Left ("saved REF force carry capture slot aliases the live word locals at " ++ ctx))
        unless (wordReload == word)
          (Left ("saved REF force carry applyWord does not reload the unboxed word local at " ++ ctx))
  _ -> Left ("saved REF force carry tail leaves its pinned applyWord window at " ++ ctx)

-- | Apply statuses are RTS transfer codes. They must leave the method
-- unchanged and be returned immediately, exactly as generated callers do.
-- Staged prefix applies are the single exception: a prefix 'applyRef' or
-- 'applyWord' with a source-proven Pap of formal arityLeft>1 (the
-- word-only worker2 chain of one 'applyWord', or the ref+word worker3
-- chain of 'applyRef' then 'applyWord') may guard its status through the
-- exact DUP\/LDC(-2)\/IADD\/IFEQ\/IRETURN\/LABEL\/POP window: an
-- unexpected status returns untouched while only the expected RETURN (2)
-- pops the duplicate and continues. The Pap proof is either the owned
-- 'Pap.ofFunction' window against a declared formal FUNCTION row (the
-- legacy staged shape), or the exact Handler\/NestedHandler
-- constructed-Pap staging the force methods emit: NEW 'Pap' via the
-- constructor with the descriptor 'Info' derived from the owned FUNCTION
-- worker row, empty word\/ref\/tag environments, the explicit arityLeft
-- immediate (2 for word+void, 3 for ref+word+void) and the ASTORE of the
-- action slot (never 'Pap.ofFunction'). The constructed proof ties the
-- Pap to the actual first-apply action slot, the matching worker formal
-- count, and the contiguous guarded chain tail below. The final
-- 'applyVoid' status is still returned immediately, and the generic
-- immediate-return rule stays for everything else.
checkApplyStatusWindows :: String -> String -> [FinishedMethod] -> [FinishedOp] -> Either String ()
checkApplyStatusWindows ctx owner moduleMethods code = mapM_ checkAt [0 .. length code - 1]
  where
    applyRefTriple =
      ("ghcjvm.rts.Apply", "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
    applyWordTriple =
      ("ghcjvm.rts.Apply", "applyWord", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")
    applyVoidTriple =
      ("ghcjvm.rts.Apply", "applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
    triples = [applyRefTriple, applyWordTriple, applyVoidTriple]
    papTriple = ("ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;")
    -- | The exact Handler\/NestedHandler worker-Pap constructor the force
    -- methods emit: the descriptor 'Info' derived from the owned worker
    -- row name plus the worker row itself, empty environments, the
    -- explicit arityLeft immediate and the action-slot store.
    papInitTriple = papOfNTriple
    papDescTriple =
      ("ghcjvm.rts.Pap", "descriptor", "(Ljava/lang/String;)Lghcjvm/rts/Info;")
    pushInfoTriple =
      ("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V")
    decls = [(fmOwner mm, miIndex info, miKind info, miFormalArity info)
            | mm <- moduleMethods, info <- fmInfos mm]
    guardedKind j = case drop j code of
      (FInvokeStatic o n d : FDup : FLdcInt v : FIAdd : FIfEq ok : FIReturn : FLabel ok' : FPop : _)
        | (o, n, d) `elem` triples, v == -2, ok == ok' -> Just (o, n, d)
      _ -> Nothing
    guardedChain = [(j, t) | j <- [0 .. length code - 1], Just t <- [guardedKind j]]
    -- | Constructed-Pap staging sites: the 22-op @Pap.ofN@ window with its
    -- action-slot store position, arityLeft immediate and worker row. The
    -- descriptor row and the worker row are the same owned infos entry
    -- (the descriptor is derived from the worker row name), the
    -- environments are empty, and the stored arrays are the ones the
    -- constructor consumes. An unrelated Pap elsewhere never proves a
    -- chain on its own: the tail match below ties the store to the
    -- actual first-apply action slot.
    constructedPaps =
      [(i + 21, action, arity, funIdx)
      | i <- [0 .. length code - 1]
      , Just (action, arity, funIdx) <- [constructedAt i]]
    -- | Shared-empty-env Pap staging sites: the 6-op ofFunction window
    -- the empty-sat lowering emits (action infos load prefix feeding
    -- the admitted ofFunction triple, stored to the action slot). No
    -- env arrays, no FNew, no clone: the canonical empty environment
    -- is shared. The recorded arityLeft immediate of the cloning
    -- window does not exist here; the worker row declaration supplies
    -- the formal instead, and the identical contiguous Apply tail
    -- below proves the chain. An unrelated ofFunction call elsewhere
    -- never proves a chain on its own: the tail match ties the store
    -- to the actual first-apply action slot, and the whole-method
    -- absence of any cloning construction mirrors the cloning path's
    -- uniqueness guard.
    sharedEmptyPaps =
      [(i + 5, action, funIdx)
      | i <- [0 .. length code - 1]
      , Just (action, funIdx) <- [sharedEmptyAt i]]
    sharedEmptyAt i = case drop i code of
      (FLoadRef 0 : FGetField o n d : FLdcInt funIdx : FArrayLoad
        : FInvokeStatic po pn pd : FStoreRef action : _)
        | (o, n, d) == (owner, "infos", "[Lghcjvm/rts/Info;")
        , (po, pn, pd) == papTriple
        , action >= 2 -> Just (action, funIdx)
      _ -> Nothing
    constructedAt i = case drop i code of
      (FNewWordArray 0 : FStoreRef ws
        : FNewRefArray 0 : FStoreRef rs
        : FNewByteArray 0 : FStoreRef ts
        : FLoadRef 0 : FGetField o1 n1 d1 : FLdcInt descIdx : FArrayLoad
        : FGetField oName nName dName : FInvokeStatic po pn pd
        : FLoadRef 0 : FGetField o2 n2 d2 : FLdcInt funIdx : FArrayLoad
        : FLoadRef ws' : FLoadRef rs' : FLoadRef ts' : FLdcInt arity
        : FInvokeStatic qo qn qd : FStoreRef action : _)
        | (o1, n1, d1) == (owner, "infos", "[Lghcjvm/rts/Info;")
        , (o2, n2, d2) == (owner, "infos", "[Lghcjvm/rts/Info;")
        , (oName, nName, dName) == ("ghcjvm.rts.Info", "name", "Ljava/lang/String;")
        , (po, pn, pd) == papDescTriple
        , (qo, qn, qd) == papInitTriple
        , descIdx == funIdx
        , ws' == ws && rs' == rs && ts' == ts
        , all (>= 2) [ws,rs,ts,action]
        , allDistinct4 ws rs ts action -> Just (action, arity, funIdx)
      _ -> Nothing
    workerFormal funIdx =
      case [(k, a) | (o', idx, k, a) <- decls, o' == owner, idx == funIdx] of
        [(Function, a)] -> Just a
        _ -> Nothing
    -- | The exact Apply-chain tail from one constructed-Pap store: the
    -- owned resume pushInfo, then the arityLeft-2 [word] or arityLeft-3
    -- [ref,word] prefix applies with exact guards, the actual actionSlot
    -- feeding the FIRST apply, Fiber.r[0] staging every subsequent apply
    -- from the prior one, and the final applyVoid returned immediately
    -- at the end of the method. No overwrite or call may sit between the
    -- store and the first stage or between stages: the tail is
    -- contiguous. Returns the covered guarded-apply positions.
    chainCover s action arity
      | arity == 2 = case drop (s + 1) code of
          (FLoadRef 1 : FLoadRef 0 : FGetField o n d : FLdcInt _ : FArrayLoad
            : FInvokeVirtual po pn pd
            : FLoadRef 1 : FLoadRef action' : FLoadWord _
            : FInvokeStatic wo wn wd
            : FDup : FLdcInt v : FIAdd : FIfEq g : FIReturn : FLabel g' : FPop
            : FLoadRef 1 : FLoadRef 1 : FGetField ro rn rd : FLdcInt 0 : FArrayLoad
            : FInvokeStatic vo vn vd : FIReturn : [])
            | (o, n, d) == (owner, "infos", "[Lghcjvm/rts/Info;")
            , (po, pn, pd) == pushInfoTriple
            , action' == action
            , (wo, wn, wd) == applyWordTriple
            , v == -2 && g == g'
            , (ro, rn, rd) == ("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
            , (vo, vn, vd) == applyVoidTriple -> Just [(s + 10, applyWordTriple)]
          _ -> Nothing
      | arity == 3 = case drop (s + 1) code of
          (FLoadRef 1 : FLoadRef 0 : FGetField o n d : FLdcInt _ : FArrayLoad
            : FInvokeVirtual po pn pd
            : FLoadRef 1 : FLoadRef action' : FLoadRef _
            : FInvokeStatic fo fn fd
            : FDup : FLdcInt v1 : FIAdd : FIfEq g1 : FIReturn : FLabel g1' : FPop
            : FLoadRef 1 : FLoadRef 1 : FGetField bo bn bd : FLdcInt 0 : FArrayLoad
            : FLoadWord _
            : FInvokeStatic wo wn wd
            : FDup : FLdcInt v2 : FIAdd : FIfEq g2 : FIReturn : FLabel g2' : FPop
            : FLoadRef 1 : FLoadRef 1 : FGetField co cn cd : FLdcInt 0 : FArrayLoad
            : FInvokeStatic vo vn vd : FIReturn : [])
            | (o, n, d) == (owner, "infos", "[Lghcjvm/rts/Info;")
            , (po, pn, pd) == pushInfoTriple
            , action' == action
            , (fo, fn, fd) == applyRefTriple
            , v1 == -2 && g1 == g1'
            , (bo, bn, bd) == ("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
            , (wo, wn, wd) == applyWordTriple
            , v2 == -2 && g2 == g2'
            , (co, cn, cd) == ("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
            , (vo, vn, vd) == applyVoidTriple ->
                Just [(s + 10, applyRefTriple), (s + 24, applyWordTriple)]
          _ -> Nothing
      | otherwise = Nothing
    validChainCover = concat
      [ cover
      | (s, action, arity, funIdx) <- constructedPaps
      , length [() | FNew cls <- code, cls == "ghcjvm.rts.Pap"] == 0
      , length [() | FInvokeStatic o n d <- code, (o,n,d) == papInitTriple] == 1
      , Just formal <- [workerFormal funIdx]
      , formal == arity
      , arity == 2 || arity == 3
      , Just cover <- [chainCover s action arity]
      ]
      ++ concat
      [ cover
      | (s, action, funIdx) <- sharedEmptyPaps
      , length [() | FNew cls <- code, cls == "ghcjvm.rts.Pap"] == 0
      , length [() | FInvokeStatic o n d <- code, (o,n,d) == papInitTriple] == 0
      , Just arity <- [workerFormal funIdx]
      , arity == 2 || arity == 3
      , Just cover <- [chainCover s action arity]
      ]
    -- An ofFunction Pap must be the actual first target, not merely
    -- an unrelated construction elsewhere in the method. Every later
    -- application consumes the Pap returned in r[0] by its predecessor.
    legacyFirst j triple need
      | j < 7 = False
      | otherwise = case take 8 (drop (j - 7) code) of
          [FLoadRef 1, FLoadRef 0, FGetField o n d, FLdcInt idx,
            FArrayLoad, FInvokeStatic po pn pd, value, FInvokeStatic ao an ad] ->
              (o, n, d) == (owner, "infos", "[Lghcjvm/rts/Info;")
              && (po, pn, pd) == papTriple && (ao, an, ad) == triple
              && workerFormal idx == Just need
              && (if triple == applyWordTriple then wordValue value else refValue value)
          _ -> False
    wordValue (FLoadWord _) = True
    wordValue (FLdcLong _) = True
    wordValue _ = False
    refValue (FLoadRef _) = True
    refValue _ = False
    legacySecond first second = second == first + 14 &&
      case take 7 (drop (first + 8) code) of
        [FLoadRef 1, FLoadRef 1, FGetField o n d, FLdcInt 0,
          FArrayLoad, value, FInvokeStatic ao an ad] ->
            (o, n, d) == ("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
            && wordValue value && (ao, an, ad) == applyWordTriple
        _ -> False
    legacyVoid lastStage = case drop (lastStage + 8) code of
      [FLoadRef 1, FLoadRef 1, FGetField o n d, FLdcInt 0,
        FArrayLoad, FInvokeStatic ao an ad, FIReturn] ->
          (o, n, d) == ("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
          && (ao, an, ad) == applyVoidTriple
      _ -> False
    validLegacyCover = case guardedChain of
      [(j, t)] | t == applyWordTriple, legacyFirst j t 2, legacyVoid j -> [(j,t)]
      [(j, t), (k, u)] | t == applyRefTriple, u == applyWordTriple,
        legacyFirst j t 3, legacySecond j k, legacyVoid k -> [(j,t),(k,u)]
      _ -> []
    checkAt i = case drop i code of
      FInvokeStatic o n d : rest | (o, n, d) `elem` triples -> case rest of
        FIReturn : _ -> Right ()
        FDup : FLdcInt v : FIAdd : FIfEq ok : FIReturn : FLabel ok' : FPop : _
          | v == -2, ok == ok' -> checkStagedPrefix (o, n, d) i
        _ -> Left ("Apply status is not returned immediately at " ++ ctx)
      _ -> Right ()
    checkStagedPrefix triple i = do
      unless (triple == applyRefTriple || triple == applyWordTriple)
        (Left ("Apply staged guard does not continue through applyVoid at " ++ ctx))
      let kinds = map snd guardedChain
      unless (kinds == [applyWordTriple] || kinds == [applyRefTriple, applyWordTriple])
        (Left ("Apply staged prefix is not the worker2 or worker3 chain at " ++ ctx))
      unless ((i, triple) `elem` validChainCover || (i, triple) `elem` validLegacyCover)
        (Left ("Apply staged Pap target/arity or continuation disagrees with its closed chain at " ++ ctx))

-- | The terminal raise bridge returns the existing RTS transfer status.
-- It must not be discarded or replaced by a normal-return status.
checkRaiseStatusWindows :: String -> [FinishedOp] -> Either String ()
checkRaiseStatusWindows ctx code = mapM_ checkAt [0 .. length code - 1]
  where
    checkAt i = case drop i code of
      FInvokeStatic "ghcjvm.rts.RaiseOps" "raise" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" : rest ->
        case rest of
          FIReturn : _ -> Right ()
          _ -> Left ("Raise status is not returned immediately at " ++ ctx)
      _ -> Right ()

-- | ApplyFrame values may only be passed straight to Fiber.pushInfo
-- with the exact Fiber receiver. This also marks the push as part of
-- the reserve-before-frame-push discipline.
checkApplyFrameWindows :: String -> [FinishedOp] -> Either String ()
checkApplyFrameWindows ctx code = mapM_ checkAt [0 .. length code - 1]
  where
    triples =
      [ ("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;")
      , ("ghcjvm.rts.ApplyFrame", "word", "()Lghcjvm/rts/Info;")
      , ("ghcjvm.rts.ApplyFrame", "voidFrame", "()Lghcjvm/rts/Info;")
      ]
    checkAt i = case drop i code of
      FInvokeStatic o n d : rest | (o, n, d) `elem` triples ->
        unless (i > 0 && atIndex code (i - 1) == Just (FLoadRef 1)
            && case rest of
              FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V" : _ -> True
              _ -> False)
          (Left ("ApplyFrame value is outside the exact Fiber.pushInfo window at " ++ ctx))
      _ -> Right ()

-- | takeR is a physical register read, not an operand-stack pop. Its
-- only admitted shape is Fiber receiver, literal in-range index, call,
-- and immediate reference-local store.
checkTakeRWindows :: String -> Int -> [FinishedOp] -> Either String ()
checkTakeRWindows ctx maxLocals code = mapM_ checkAt [0 .. length code - 1]
  where
    triple = ("ghcjvm.rts.Fiber", "takeR", "(I)Ljava/lang/Object;")
    checkAt i = case drop i code of
      FInvokeVirtual o n d : _ | (o, n, d) == triple -> case drop (i - 2) code of
        FLoadRef 1 : FLdcInt index : FInvokeVirtual o' n' d' : FStoreRef slot : _
          | (o', n', d') == triple
              && 0 <= index && index < fiberRegisterCapacity
              && 2 <= slot && slot < maxLocals -> Right ()
        _ -> Left ("takeR is outside the exact bounded register read window at " ++ ctx)
      _ -> Right ()

-- | MVar allocation for @newMVar#@: @new@, @dup@, the exact void
-- @MVar.\<init\>@, a bounded reference-local store, then the stored
-- local published to @Fiber.r[0]@ for the resume with a @RETURN@
-- word return (a @CONTINUE@ here would re-enter the stale @f.next@).
-- The bank publish runs off the stored local, so no scratch slot is
-- needed. Every @new MVar@ and every @MVar.\<init\>@ call must sit in
-- this window. This pins the constructor shape only; no guest
-- allocation counter is invented here.
-- | Additive catch# scheduling slice: the compiled-handler install
-- is the exact pushCompiled window — fiber receiver, owned infos
-- trampoline load, bounded handler local, CURRENT mask read, the
-- call, the same-label success branch, and the untouched
-- reserve-failure return. A constant mask, a wrong receiver, or a
-- rewritten failure branch refuses here, not at execution.
checkCatchInstallWindows :: String -> String -> Int -> [FinishedOp] -> Either String ()
checkCatchInstallWindows ctx owner maxLocals code = mapM_ checkAt [0 .. length code - 1]
  where
    pushCompiled = ("ghcjvm.rts.CatchFrame", "pushCompiled", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z")
    checkAt i = case drop i code of
      FInvokeStatic o n d : _ | (o, n, d) == pushCompiled ->
        unless (i >= 8 && isInstallWindow (drop (i - 8) code))
          (Left ("catch pushCompiled install is outside its exact window at " ++ ctx))
      _ -> Right ()
    isInstallWindow ops = case ops of
      FLoadRef 1
        : FLoadRef 0 : FGetField o "infos" "[Lghcjvm/rts/Info;" : FLdcInt ix : FArrayLoad
        : FLoadRef handler
        : FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "mask" "I"
        : FInvokeStatic o2 n2 d2
        : FIfNe ok : FLoadRef 1
        : FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
        : FIReturn : FLabel okAgain : _
        | o == owner && ix >= 0 && 2 <= handler && handler < maxLocals
          && (o2, n2, d2) == pushCompiled && ok == okAgain -> True
      _ -> False

checkMVarAllocWindows :: String -> Int -> [FinishedOp] -> Either String ()
checkMVarAllocWindows ctx maxLocals code = mapM_ checkAt [0 .. length code - 1]
  where
    mvar = "ghcjvm.rts.MVar"
    initOp = FInvokeSpecial mvar "<init>" "()V"
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    checkAt i = case drop i code of
      FNew cls : rest | cls == mvar ->
        unless (isAllocWindow rest)
          (Left ("MVar allocation is outside the exact constructor window at " ++ ctx))
      FInvokeSpecial o n d : _ | (o, n, d) == (mvar, "<init>", "()V") ->
        unless (i >= 2 && atIndex code (i - 2) == Just (FNew mvar) && isAllocWindow (drop (i - 1) code))
          (Left ("MVar constructor is outside the exact allocation window at " ++ ctx))
      _ -> Right ()
    isAllocWindow rest = case rest of
      FDup : op : FStoreRef slot : FLoadRef 1 : field : FLdcInt 0 : FLoadRef root
        : FArrayStore : FLdcInt 2 : FIReturn : _
        | op == initOp && field == rBank
        , 2 <= slot && slot < maxLocals && root == slot -> True
      _ -> False

-- | Blocking MVar transfers: the installed blocking resume, the
-- staged banks, the receiver-local cast, the Fiber receiver, the exact
-- @put@\/@take@ triple, and the exact status conversion. @take@
-- installs @ContinueResume@, @put@ installs @MVarPutResume@, both in
-- @Fiber.next@ before any staging; the call returns @CONTINUE@ on
-- immediate success or @BLOCK@ on park. @BLOCK@ (and any nonzero
-- status) returns untouched with nothing after the call but the
-- return; @CONTINUE@ converts to @RETURN@ so dispatch pops to the
-- caller's frame instead of re-entering the consumed resume. The
-- object and value code the spine selects are single reference-local
-- loads; the conversion label is writer-selected but must be the
-- immediately following label. Every @put@\/@take@ call and every
-- @checkcast MVar@ must sit in these windows; a stale @CONTINUE@
-- publish, an unconsumed status, or a rewritten terminal refuses.
checkMVarTransferWindows :: String -> Int -> [FinishedOp] -> Either String ()
checkMVarTransferWindows ctx maxLocals code = mapM_ checkAt [0 .. length code - 1]
  where
    mvar = "ghcjvm.rts.MVar"
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    putTriple = (mvar, "put", "(Lghcjvm/rts/Fiber;)I")
    takeTriple = (mvar, "take", "(Lghcjvm/rts/Fiber;)I")
    putResume = ("ghcjvm.rts.MVarPutResume", "frame", "()Lghcjvm/rts/Info;")
    takeResume = ("ghcjvm.rts.ContinueResume", "frame", "()Lghcjvm/rts/Info;")
    nextPut = FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
    checkAt i = case drop i code of
      FInvokeVirtual o n d : _ | (o, n, d) == putTriple ->
        unless (i >= 16 && isPutWindow (drop (i - 16) code))
          (Left ("MVar put is outside the exact bank-stage window at " ++ ctx))
      FInvokeVirtual o n d : _ | (o, n, d) == takeTriple ->
        unless (i >= 6 && isTakeWindow (drop (i - 6) code))
          (Left ("MVar take is outside the exact receiver window at " ++ ctx))
      FCheckCast cls : _ | cls == mvar ->
        unless ((i >= 14 && isPutWindow (drop (i - 14) code))
            || (i >= 4 && isTakeWindow (drop (i - 4) code)))
          (Left ("MVar cast is outside the exact transfer window at " ++ ctx))
      _ -> Right ()
    isPutWindow ops = case ops of
      FLoadRef 1 : FInvokeStatic ro rn rd : putNext
        : FLoadRef 1 : field0 : FLdcInt 0 : FLoadRef ms : FArrayStore
        : FLoadRef 1 : field1 : FLdcInt 1 : FLoadRef vs : FArrayStore
        : FLoadRef msAgain : FCheckCast cls : FLoadRef 1
        : FInvokeVirtual o n d : FDup : FIfEq lbl : FIReturn : FLabel lblAgain
        : FPop : FLdcInt 2 : FIReturn : _
        | (ro, rn, rd) == putResume && putNext == nextPut
        , field0 == rBank && field1 == rBank && cls == mvar && (o, n, d) == putTriple
        , 2 <= ms && ms < maxLocals && msAgain == ms
        , 2 <= vs && vs < maxLocals
        , lbl == lblAgain -> True
      _ -> False
    isTakeWindow ops = case ops of
      FLoadRef 1 : FInvokeStatic ro rn rd : takeNext
        : FLoadRef ms : FCheckCast cls : FLoadRef 1
        : FInvokeVirtual o n d : FDup : FIfEq lbl : FIReturn : FLabel lblAgain
        : FPop : FLdcInt 2 : FIReturn : _
        | (ro, rn, rd) == takeResume && takeNext == nextPut
        , cls == mvar && (o, n, d) == takeTriple && 2 <= ms && ms < maxLocals
        , lbl == lblAgain -> True
      _ -> False

-- | Blocking-resume placement: in a method that calls @put@\/@take@,
-- every @Fiber.next@ write must be the exact selected resume frame
-- installed before the blocking call, never an arbitrary info. Methods
-- without a transfer call keep the pre-existing @next@ discipline
-- (owned infos-table publishes) untouched.
checkNextResumeWindows :: String -> [FinishedOp] -> Either String ()
checkNextResumeWindows ctx code
  | not (any isTransferInvoke code) = Right ()
  | otherwise = mapM_ checkAt [0 .. length code - 1]
  where
    nextPut = FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
    resumes =
      [ ("ghcjvm.rts.ContinueResume", "frame", "()Lghcjvm/rts/Info;")
      , ("ghcjvm.rts.MVarPutResume", "frame", "()Lghcjvm/rts/Info;")
      ]
    isTransferInvoke (FInvokeVirtual o n d) =
      (o, n, d) == ("ghcjvm.rts.MVar", "put", "(Lghcjvm/rts/Fiber;)I")
        || (o, n, d) == ("ghcjvm.rts.MVar", "take", "(Lghcjvm/rts/Fiber;)I")
    isTransferInvoke _ = False
    checkAt i = case drop i code of
      FPutField fo fn fd : _ | FPutField fo fn fd == nextPut ->
        unless (i >= 2 && atIndex code (i - 2) == Just (FLoadRef 1)
            && case atIndex code (i - 1) of Just op -> isResumeFrame op; Nothing -> False)
          (Left ("Fiber.next write is outside the exact resume-frame window at " ++ ctx))
      _ -> Right ()
    isResumeFrame (FInvokeStatic o n d) = (o, n, d) `elem` resumes
    isResumeFrame _ = False

-- | @fork#@: the Fiber receiver, one action-closure local load, the
-- exact @ForkOps.fork@ triple, a bounded handle store, then the handle
-- published to @Fiber.r[0]@ for the resume with a @RETURN@ word
-- return. Never blocks. Every @fork@ call must sit in this window.
checkForkWindows :: String -> Int -> [FinishedOp] -> Either String ()
checkForkWindows ctx maxLocals code = mapM_ checkAt [0 .. length code - 1]
  where
    forkTriple =
      ("ghcjvm.rts.ForkOps", "fork", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;")
    rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
    checkAt i = case drop i code of
      FInvokeStatic o n d : _ | (o, n, d) == forkTriple ->
        unless (i >= 2 && isForkWindow (drop (i - 2) code))
          (Left ("fork is outside the exact spawn window at " ++ ctx))
      _ -> Right ()
    isForkWindow ops = case ops of
      FLoadRef 1 : FLoadRef action : FInvokeStatic o n d : FStoreRef result
        : FLoadRef 1 : field : FLdcInt 0 : FLoadRef root : FArrayStore
        : FLdcInt 2 : FIReturn : _
        | (o, n, d) == forkTriple && field == rBank
        , 2 <= action && action < maxLocals
        , 2 <= result && result < maxLocals && root == result -> True
      _ -> False

-- | Module info uniqueness: every declared info belongs to exactly one
-- @(module owner, index)@ declaration across the supplied native
-- methods. Duplicates refuse even when identical: the declaration
-- would be ambiguous.
checkModuleUnique :: String -> [FinishedMethod] -> Either String ()
checkModuleUnique ctx methods = do
  let decls = [(fmOwner mm, miIndex info) | mm <- methods, info <- fmInfos mm]
  unless (hasNoDupsOnSet id decls)
    (Left ("duplicate module info declaration at " ++ ctx))

-- | Pap operand binding: every @Pap.ofFunction@ call must be
-- immediately preceded by the owned @infos@ read window whose loaded
-- index is the call's actual argument, and that index must resolve to
-- a declared positive-arity @FUNCTION@ info in the validated module
-- context collected from the actual supplied native methods. An
-- unrelated declared function never admits the call; a missing index,
-- a non-@FUNCTION@ or formal-0 target, a duplicate declaration, and a
-- non-adjacent or non-@infos@ argument all refuse. This is the same
-- bounded-window discipline as 'checkTableWindows': no dataflow
-- framework, just the enforced call shape plus the declaration
-- lookup.
checkPapOperand :: String -> String -> [FinishedMethod] -> [FinishedOp] -> Either String ()
checkPapOperand ctx owner moduleMethods = go
  where
    decls = [(fmOwner mm, miIndex info, miKind info, miFormalArity info)
            | mm <- moduleMethods, info <- fmInfos mm]
    go [] = Right ()
    go (FGetField o n d : FLdcInt i : FArrayLoad : FInvokeStatic po pn pd : rest)
      | (po, pn, pd) == papTriple = do
          unless (o == owner && n == "infos" && d == "[Lghcjvm/rts/Info;")
            (Left ("ofFunction argument is not an owned info at " ++ ctx))
          case [(k, a) | (o', idx, k, a) <- decls, o' == owner, idx == i] of
            [(Function, arity)] | arity >= 1 -> go rest
            [(_, _)] ->
              Left ("ofFunction target is not a declared formal function at " ++ ctx)
            [] -> Left ("ofFunction target is not a declared info at " ++ ctx)
            _ -> Left ("ofFunction target is declared more than once at " ++ ctx)
    go (FInvokeStatic po pn pd : _)
      | (po, pn, pd) == papTriple =
          Left ("ofFunction without a preceding owned info load at " ++ ctx)
    go (_ : rest) = go rest
    papTriple = ("ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;")

-- | Role-local discipline for the closed frame carriers. Fires only
-- when a method carries one of the five new carriers, so pure bodies,
-- tail wrappers and the slice-1 @pushInfo@ precedent validate exactly
-- as before: the legacy pushInfo-only trigger boundary stays
-- preserved. Entry and resume validate by ROLE, never by same-method
-- aggregate counts: the genuine entry reserves and pushes with no
-- pops, while the genuine resume pops with no reserve, so no
-- same-method push\/pop balance can hold for either dispatched
-- method.
--
-- An entry-role method (carries @reserve@) must show exactly one
-- @reserve@ positioned before the first fiber push
-- (reserve-before-mutation), with every @reserveFailed@ returned
-- untouched (immediately followed by @ireturn@). A resume-role method
-- (carries a return-Info or word pop) must show the PopInfo shape:
-- every @popR@ discarded with @pop@. A frame carrier satisfying
-- neither role gate -- a push without reserve, or a failure report
-- without reserve -- refuses: neither is ever a valid method on its
-- own. Saved-layout, Info and
-- callsite-geometry agreement across the pair is the collection
-- join's job against the native-resolved pair, never a method-local
-- count.
checkFrameDiscipline :: String -> [FinishedOp] -> Either String ()
checkFrameDiscipline ctx code
  | hasBoolPush && hasReserve && isAtomicSinglePush = checkCombinedAtomicEntryRole
  | hasBoolPush = checkBoolPushRole
  | not (any isFrameInvoke code) = Right ()
  | hasApplicationPush && not hasReserve =
      Left ("application frame push without a reserve at " ++ ctx)
  | hasReserve = do
      checkEntryRole
      when hasPops checkResumeRole
  | hasPops = checkResumeRole
  | otherwise = Left ("frame carrier without a reserve or pop role at " ++ ctx)
  where
    indexed = zip ([0 :: Int ..]) code
    at triple = [i | (i, FInvokeVirtual o n d) <- indexed, (o, n, d) == triple]
    reserveTriple = ("ghcjvm.rts.Fiber", "reserve", "(II)Z")
    stableReserveTriple = ("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z")
    failedTriple = ("ghcjvm.rts.Fiber", "reserveFailed", "()I")
    pushWTriple = ("ghcjvm.rts.Fiber", "pushW", "(J)V")
    pushRTriple = ("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V")
    pushInfoTriple = ("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V")
    popRTriple = ("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;")
    popWTriple = ("ghcjvm.rts.Fiber", "popW", "()J")
    reserveAt = at reserveTriple ++ at stableReserveTriple
    failedAt = at failedTriple
    applyFrameTriples =
      [ ("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;")
      , ("ghcjvm.rts.ApplyFrame", "word", "()Lghcjvm/rts/Info;")
      , ("ghcjvm.rts.ApplyFrame", "voidFrame", "()Lghcjvm/rts/Info;")
      ]
    pushAt = at pushWTriple ++ at pushRTriple ++ at pushInfoTriple
    popRAt = at popRTriple
    popWAt = at popWTriple
    hasReserve = not (null reserveAt)
    hasPops = not (null popRAt) || not (null popWAt)
    isFrameInvoke (FInvokeVirtual o n d) = (o, n, d) `elem` frameVirtuals
    isFrameInvoke op@(FInvokeStatic _ _ _) = isApplyFrame op
    isFrameInvoke _ = False
    isApplyFrame (FInvokeStatic o n d) = (o, n, d) `elem` applyFrameTriples
    isApplyFrame _ = False
    hasApplicationPush = not (null (at pushRTriple)) || any isApplyFrame code
    -- | Closed bool-push role for the STM-family dispatch frames. Fires
    -- only when the method carries exactly the application-push install
    -- the STM application lowerings emit; every legacy reserve\/pop
    -- refusal above and below is untouched. The window is closed: the
    -- fiber plus one-or-more owned @Pap@ operand windows, exactly one
    -- frame-push static, the @IfNe@ success edge, the untouched
    -- @reserveFailed@ failure return, and the success edge re-entering
    -- the SAME first @Pap@ action through @Stm.enterNullaryAction@.
    -- The sat lane generalizes the operand to a captured-action slot
    -- load behind a bind\/capture prologue; the Pap windows keep their
    -- generic 'checkPapOperand' admission (owned infos load, declared
    -- FUNCTION target). This role only pins operand identity (first
    -- operand re-entered, never a swapped sibling), the install count
    -- pinned by the push triple (two objects for the two-object
    -- pushes, one for @AtomicallyFrame.push@), a straight-line
    -- prologue, and no raw pushes, pops or second entry call.
    boolPushTriples =
      [ ("ghcjvm.rts.CatchRetryFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")
      , ("ghcjvm.rts.CatchStmFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")
      , ("ghcjvm.rts.AtomicallyFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z")
      ]
    enterTriple = ("ghcjvm.rts.Stm", "enterNullaryAction", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
    papTriple = ("ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;")
    boolPushAt = [i | (i, FInvokeStatic o n d) <- indexed, (o, n, d) `elem` boolPushTriples]
    hasBoolPush = not (null boolPushAt)
    atomicPushTriple =
      ("ghcjvm.rts.AtomicallyFrame", "push"
      , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z")
    newTVarTriple =
      ("ghcjvm.rts.Stm", "newTVar", "(Ljava/lang/Object;)Lghcjvm/rts/TVar;")
    isAtomicSinglePush = case boolPushAt of
      [p] -> case drop p code of
        (FInvokeStatic o n d : _) -> (o, n, d) == atomicPushTriple
        _ -> False
      _ -> False
    checkBoolPushRole = do
      unless (length boolPushAt == 1)
        (Left ("bool frame push is not exactly one install at " ++ ctx))
      unless (null reserveAt)
        (Left ("bool frame push carries an explicit reserve at " ++ ctx))
      unless (null pushAt && null popRAt && null popWAt)
        (Left ("bool frame push carries raw push or pop effects at " ++ ctx))
      unless (length failedAt == 1)
        (Left ("bool frame push lacks exactly one reserve_failed return at " ++ ctx))
      unless (length [() | FInvokeStatic o n d <- code, (o, n, d) == enterTriple] == 1)
        (Left ("bool frame push carries more than its entry call at " ++ ctx))
      p <- case boolPushAt of
        [p'] -> Right p'
        _ -> Left ("bool frame push is not exactly one install at " ++ ctx)
      pushTriple <- case drop p code of
        (FInvokeStatic o n d : _) -> Right (o, n, d)
        _ -> Left ("bool frame push install is not a frame-push static at " ++ ctx)
      let wantOps = case pushTriple of
            (_, _, "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z") -> 1 :: Int
            _ -> 2 :: Int
      (operandsRev, prefix) <- parsePushOperands wantOps (reverse (take p code))
      let operands = reverse operandsRev
      -- The receiver Fiber rides immediately before the operand
      -- windows; a wrong or missing receiver refuses identically to a
      -- malformed operand, and only the entry prologue ahead of it is
      -- checked for straight-line shape.
      prologue <- case prefix of
        (FLabel _ : middle) -> case reverse middle of
          (FLoadRef 1 : revPrologue) -> Right (reverse revPrologue)
          _ -> Left ("bool frame push prefix lacks the exact fiber receiver at " ++ ctx)
        _ -> Left ("bool frame push prefix is not a labeled entry prologue at " ++ ctx)
      mapM_ forbidPrologueControl prologue >> Right ()
      success <- case drop p code of
        (FInvokeStatic _ _ _ : FIfNe ok : FLoadRef 1 : FInvokeVirtual o n d : FIReturn : FLabel ok' : FLoadRef 1 : rest)
          | (o, n, d) == failedTriple && ok == ok' -> Right rest
        _ -> Left ("bool frame push lacks its exact install-failure edge at " ++ ctx)
      -- Operands and actions ride 'Either': 'Left' a complete owned
      -- Pap window, 'Right' a captured-action slot. No new datatype.
      (action, afterAction) <- case success of
        (FLoadRef 0 : FGetField _ "infos" "[Lghcjvm/rts/Info;" : FLdcInt _ : FArrayLoad : FInvokeStatic po pn pd : rest)
          | (po, pn, pd) == papTriple -> Right (Left (take 5 success) :: Either [FinishedOp] Int, rest)
        (FLoadRef slot : rest) | slot >= 2 -> Right (Right slot :: Either [FinishedOp] Int, rest)
        _ -> Left ("bool frame push success edge re-enters neither a Pap nor a slot action at " ++ ctx)
      case afterAction of
        [FInvokeStatic eo en ed, FIReturn] | (eo, en, ed) == enterTriple -> Right ()
        _ -> Left ("bool frame push success edge does not re-enter through enterNullaryAction at " ++ ctx)
      firstOp <- case operands of
        (first : _) -> Right first
        _ -> Left ("bool frame push carries no frame operand at " ++ ctx)
      case (firstOp, action) of
        (Left w, Left w') | w == w' -> Right ()
        (Right s, Right s') | s == s' -> Right ()
        _ -> Left ("bool frame push success edge does not re-enter the first frame operand at " ++ ctx)
      unless (length (papWindows code) == papOperandCount operands + papActionCount action)
        (Left ("bool frame push carries a stray Pap window at " ++ ctx))
    parsePushOperands :: Int -> [FinishedOp] -> Either String ([Either [FinishedOp] Int], [FinishedOp])
    parsePushOperands 0 revOps = Right ([], reverse revOps)
    parsePushOperands count revOps = case revOps of
      (FInvokeStatic po pn pd : FArrayLoad : FLdcInt idx : FGetField fo fn fd : FLoadRef 0 : rest)
        | (po, pn, pd) == papTriple -> do
            (ops, prefix) <- parsePushOperands (count - 1) rest
            Right (Left [FLoadRef 0, FGetField fo fn fd, FLdcInt idx, FArrayLoad, FInvokeStatic po pn pd] : ops, prefix)
      (FLoadRef slot : rest) | slot >= 2 -> do
        (ops, prefix) <- parsePushOperands (count - 1) rest
        Right (Right slot : ops, prefix)
      _ -> Left ("bool frame push operand is neither a Pap window nor a slot action at " ++ ctx)
    forbidPrologueControl op = case op of
      FLabel _ -> Left ("bool frame push prologue carries control flow at " ++ ctx)
      FGoto _ -> Left ("bool frame push prologue carries control flow at " ++ ctx)
      FIfNe _ -> Left ("bool frame push prologue carries control flow at " ++ ctx)
      FIfEq _ -> Left ("bool frame push prologue carries control flow at " ++ ctx)
      FIfLt _ -> Left ("bool frame push prologue carries control flow at " ++ ctx)
      FIReturn -> Left ("bool frame push prologue carries control flow at " ++ ctx)
      FAReturn -> Left ("bool frame push prologue carries control flow at " ++ ctx)
      FReturn -> Left ("bool frame push prologue carries control flow at " ++ ctx)
      _ -> Right ()
    papOperandCount = length . filter isPap
      where
        isPap (Left _) = True
        isPap _ = False
    papActionCount (Left _) = 1
    papActionCount _ = 0
    papWindows ops =
      [ take 5 (drop j ops)
      | (j, FLoadRef 0) <- zip [0 :: Int ..] ops
      , case drop j ops of
          (FLoadRef 0 : FGetField _ "infos" "[Lghcjvm/rts/Info;" : FLdcInt _ : FArrayLoad : FInvokeStatic po pn pd : _)
            | (po, pn, pd) == papTriple -> True
          _ -> False
      ]
    -- | Combined atomic-entry role for the STM bypass entry: one
    -- explicit outer-continuation reserve with the exact @(0,1)@
    -- payload-free or @(0,2)@ saved-payload word\/ref budget and its
    -- untouched @reserveFailed@ return, the exact
    -- saved-payload\/owned-resume @Info@ install, then exactly one
    -- @AtomicallyFrame.push@ bool install with its own atomic reserve
    -- (the push failure edge returns @reserveFailed@ untouched) and the
    -- success edge re-entering the SAME slot action or @Pap@ window
    -- through @Stm.enterNullaryAction@. The @(0,2)@ variant admits
    -- exactly one TVar save (@FLoadRef 1, FLoadRef tvSlot, pushR@)
    -- between the outer reserve-failure edge and @pushInfo@, where the
    -- saved slot must equal the slot stored from the method's single
    -- @Stm.newTVar@ call result; every other check stays identical
    -- (exactly one ordinary outer reserve, two untouched
    -- @reserveFailed@ returns, one resume @pushInfo@, no other raw
    -- push\/pop, exactly one @AtomicallyFrame.push@ plus one
    -- @Stm.enterNullaryAction@ re-entering the SAME slot action or
    -- @Pap@ window, labeled control-flow-free capture prologue). Only
    -- @AtomicallyFrame.push@ with an explicit reserve reaches this
    -- role, so the reserve-free bool-push role above and its
    -- byte-identical 'explicit reserve refuses' negative for the
    -- sibling dispatch frames are untouched. A @Fiber.reserve@
    -- failure surfaces through @reserveFailed@ (RAISE\/FAULT), never
    -- as a resumable yield: both failure edges return immediately.
    checkCombinedAtomicEntryRole = do
      unless (length boolPushAt == 1)
        (Left ("combined atomic entry carries more than one frame push at " ++ ctx))
      unless (length reserveAt == 1 && length (at reserveTriple) == 1)
        (Left ("combined atomic entry outer reserve is not exactly one at " ++ ctx))
      unless (null popRAt && null popWAt)
        (Left ("combined atomic entry carries raw pop effects at " ++ ctx))
      r <- case reserveAt of
        [r'] -> Right r'
        _ -> Left ("combined atomic entry outer reserve is not exactly one at " ++ ctx)
      (resLabel, budget) <- case drop (r - 3) code of
        (FLoadRef 1 : FLdcInt 0 : FLdcInt w : FInvokeVirtual o n d : FIfNe res
          : FLoadRef 1 : FInvokeVirtual o2 n2 d2 : FIReturn : FLabel res' : _)
          | (o, n, d) == reserveTriple
          , (o2, n2, d2) == failedTriple
          , res == res'
          , w == 1 || w == 2 -> Right (res, w)
        _ -> Left ("combined atomic entry outer reserve lacks its exact budget and failure edge at " ++ ctx)
      case budget of
        1 -> unless (null (at pushWTriple) && null (at pushRTriple))
          (Left ("combined atomic entry carries raw push effects at " ++ ctx))
        _ -> do
          unless (null (at pushWTriple))
            (Left ("combined atomic entry carries raw push effects at " ++ ctx))
          unless (length (at pushRTriple) == 1)
            (Left ("combined atomic entry carries raw push effects at " ++ ctx))
      unless (length (at pushInfoTriple) == 1)
        (Left ("combined atomic entry resume install is not exactly one pushInfo at " ++ ctx))
      unless (not (any isApplyFrame code))
        (Left ("combined atomic entry carries an ApplyFrame push at " ++ ctx))
      unless (length failedAt == 2)
        (Left ("combined atomic entry lacks its outer and push reserve_failed returns at " ++ ctx))
      unless (length [() | FInvokeStatic o n d <- code, (o, n, d) == enterTriple] == 1)
        (Left ("combined atomic entry carries more than its entry call at " ++ ctx))
      savedSlot <- case budget of
        1 -> Right Nothing
        _ -> case [i | (i, FInvokeStatic o n d) <- indexed, (o, n, d) == newTVarTriple] of
          [i] | i < r - 3 -> case drop (i + 1) code of
            (FStoreRef slot : _) | slot >= 2 -> Right (Just slot)
            _ -> Left ("combined atomic entry TVar save lacks its exact newTVar store at " ++ ctx)
          _ -> Left ("combined atomic entry TVar save lacks its exact newTVar store at " ++ ctx)
      case take (r - 3) code of
        (FLabel _ : middle) -> mapM_ forbidPrologueControl middle
        _ -> Left ("combined atomic entry prefix is not a labeled entry prologue at " ++ ctx)
      (action, afterAction) <- case drop (r + 1) code of
        (FIfNe res2 : FLoadRef 1 : FInvokeVirtual o2 n2 d2 : FIReturn : FLabel res2'
          : FLoadRef 1 : rest1)
          | res2 == resLabel
          , res2' == resLabel
          , (o2, n2, d2) == failedTriple -> do
              afterSave <- case (budget, savedSlot) of
                (1, _) -> Right rest1
                (_, Just slot) -> case rest1 of
                  (FLoadRef slot' : FInvokeVirtual qo qn qd : FLoadRef 1 : rest')
                    | slot' == slot
                    , (qo, qn, qd) == pushRTriple -> Right rest'
                  _ -> Left ("combined atomic entry TVar save is outside its exact window at " ++ ctx)
                _ -> Left ("combined atomic entry TVar save is outside its exact window at " ++ ctx)
              case afterSave of
                (FLoadRef 0 : FGetField _ fn fd : FLdcInt _ : FArrayLoad
                  : FInvokeVirtual po pn pd : FLoadRef 1 : operand)
                  | (fn, fd) == ("infos", "[Lghcjvm/rts/Info;")
                  , (po, pn, pd) == pushInfoTriple ->
                      case operand of
                        (FLoadRef s : FInvokeStatic qo qn qd : rest)
                          | (qo, qn, qd) == atomicPushTriple, s >= 2 -> Right (Right s, rest)
                        (FLoadRef 0 : FGetField go gn gd : FLdcInt gi : FArrayLoad
                          : FInvokeStatic ao an ad : FInvokeStatic qo qn qd : rest)
                          | (ao, an, ad) == papTriple
                          , (qo, qn, qd) == atomicPushTriple
                          , (gn, gd) == ("infos", "[Lghcjvm/rts/Info;") ->
                              Right (Left [FLoadRef 0, FGetField go gn gd, FLdcInt gi
                                          , FArrayLoad, FInvokeStatic ao an ad], rest)
                        _ -> Left ("combined atomic entry bool install lacks its exact fiber and action at " ++ ctx)
                _ -> Left ("combined atomic entry resume install is outside its exact window at " ++ ctx)
        _ -> Left ("combined atomic entry resume install is outside its exact window at " ++ ctx)
      case afterAction of
        (FIfNe ok : FLoadRef 1 : FInvokeVirtual fo2 fn2 fd2 : FIReturn : FLabel ok'
          : FLoadRef 1 : reentry)
          | ok == ok'
          , (fo2, fn2, fd2) == failedTriple -> case reentry of
              (FLoadRef s' : FInvokeStatic eo en ed : FIReturn : [])
                | (eo, en, ed) == enterTriple -> case action of
                    Right s | s' == s -> Right ()
                    _ -> Left ("combined atomic entry success edge does not re-enter the first frame operand at " ++ ctx)
              (FLoadRef 0 : FGetField go gn gd : FLdcInt gi : FArrayLoad
                : FInvokeStatic po2 pn2 pd2 : FInvokeStatic eo en ed : FIReturn : [])
                | (po2, pn2, pd2) == papTriple
                , (gn, gd) == ("infos", "[Lghcjvm/rts/Info;")
                , (eo, en, ed) == enterTriple -> case action of
                    Left w
                      | w == [FLoadRef 0, FGetField go gn gd, FLdcInt gi
                             , FArrayLoad, FInvokeStatic po2 pn2 pd2] -> Right ()
                    _ -> Left ("combined atomic entry success edge does not re-enter the first frame operand at " ++ ctx)
              _ -> Left ("combined atomic entry success edge does not re-enter through enterNullaryAction at " ++ ctx)
        _ -> Left ("combined atomic entry bool install lacks its exact push failure edge at " ++ ctx)
    checkEntryRole = do
      unless (length reserveAt == 1)
        (Left ("frame reserve is not exactly one reserve before mutation at " ++ ctx))
      unless (null pushAt || case reserveAt of [r] -> all (r <) pushAt; _ -> False)
        (Left ("frame reserve does not precede the first push at " ++ ctx))
      unless (not (null failedAt))
        (Left ("frame reserve without a reserve_failed return at " ++ ctx))
      mapM_ checkFailed failedAt
    checkResumeRole = mapM_ checkPop popRAt
    checkFailed i = case drop (i + 1) code of
      (FIReturn : _) -> Right ()
      _ -> Left ("frame reserve_failed is not returned untouched at " ++ ctx)
    checkPop i = case drop (i + 1) code of
      (FPop : _) -> Right ()
      (FStoreRef _ : _) -> Right ()
      _ -> Left ("frame popR is not discarded with pop at " ++ ctx)

-- | Owner shape mirroring the scalar plan gate: @hs/@ prefix, no
-- dots, longer than the prefix. One strict pass with no @take 3@
-- allocation and no separate @notElem@\/@length@ traversals, with
-- identical verdicts (See Note [B3 Finished Validate Perf]).
isMethodOwner :: String -> Bool
isMethodOwner ('h' : 's' : '/' : rest) = not (null rest) && all (/= '.') rest
isMethodOwner _ = False

-- | Method names are @b@ plus a canonical block label. One strict pass
-- with identical verdicts (See Note [B3 Finished Validate Perf]).
isMethodName :: String -> Bool
isMethodName ('b' : first : rest) = isLabelChar first && all isLabelChar rest
isMethodName _ = False

-- | Labels are ASCII alphanumerics plus @_@ and @$@, matching the
-- mechanical Java replay: 'Data.Char.isAlphaNum' admits Unicode, which
-- the writer refuses, so the carrier pins the ASCII subset here.
isLabelChar :: Char -> Bool
isLabelChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '_' || c == '$'

checkInfo :: String -> MethodInfo -> Either String ()
checkInfo ctx info = do
  let ictx = ctx ++ ".info(" ++ show (miIndex info) ++ ")"
  unless (miIndex info >= 0) (Left ("negative info index at " ++ ictx))
  unless (not (null (miName info))) (Left ("empty info name at " ++ ictx))
  mapM_ (nonNegative ictx)
    [ ("formal_arity", miFormalArity info)
    , ("incoming_w", miIncomingW info)
    , ("incoming_r", miIncomingR info)
    , ("saved_w", miSavedW info)
    , ("saved_r", miSavedR info)
    ]
  where
    nonNegative c (key, n) =
      unless (n >= 0) (Left ("negative " ++ key ++ " at " ++ c))

checkOp :: String -> String -> Int -> FinishedOp -> Either String ()
checkOp ctx owner maxLocals op = case op of
  FLabel name -> unless (validLabel name) (Left ("bad label at " ++ ctx))
  FGoto _ -> Right ()
  FIfNe _ -> Right ()
  FLoadWord slot -> slotOk slot
  FLoadRef slot -> slotOk slot
  FLoadInt slot -> slotOk slot
  FStoreWord slot -> slotOk slot
  FStoreRef slot -> slotOk slot
  FStoreInt slot -> slotOk slot
  FLdcInt _ -> Right ()
  FLdcLong _ -> Right ()
  FGetField o n d -> checkField False o n d
  FPutField o n d -> checkField True o n d
  -- TVar is a transaction cell, not a constructor: it is admitted here
  -- only as a cast target, while 'checkTVarCastWindows' carries the
  -- exact feed/use window for the STM slice. The exact int-array
  -- target is admitted here only for the bank-erasure restore, while
  -- 'checkIntArrayCastWindows' carries its bounded feed/use window.
  FCheckCast cls -> unless (cls `elem` ["ghcjvm.rts.Con", "ghcjvm.rts.Con$R1", "ghcjvm.rts.Con$R2", "ghcjvm.rts.Con$W1", "ghcjvm.rts.MVar", "ghcjvm.rts.TVar", "ghcjvm.rts.ThreadId", "[I"])
    (Left ("checkcast target is not an admitted constructor at " ++ ctx))
  FArrayLoad -> Right ()
  FArrayLoadLong -> Right ()
  FArrayLoadInt -> Right ()
  FArrayStore -> Right ()
  FArrayStoreLong -> Right ()
  FArrayStoreByte -> Right ()
  FNew cls -> do
    refuseAbstractPap ctx cls
    checkRtsClass cls
  FNewWordArray count -> arrayCountOk count
  FNewRefArray count -> arrayCountOk count
  FNewByteArray count -> arrayCountOk count
  FDup -> Right ()
  FPop -> Right ()
  FPop2 -> Right ()
  FInvokeSpecial o n d -> do
    unless (n == "<init>") (Left ("invokespecial target is not <init> at " ++ ctx))
    unless (endsWith 'V' d)
      (Left ("invokespecial descriptor is not a void method at " ++ ctx))
    refuseAbstractPap ctx o
    checkRtsClass o
  FInvokeStatic o n d ->
    unless ((o, n, d) `elem` admittedStatics)
      (Left ("unlisted static call at " ++ ctx ++ ": " ++ o ++ "." ++ n ++ " " ++ d))
  FInvokeVirtual o n d ->
    unless ((o, n, d) `elem` admittedVirtuals)
      (Left ("unlisted virtual call at " ++ ctx ++ ": " ++ o ++ "." ++ n))
  -- | Wave 18 fast path: unknown-apply @invokedynamic@ sites stay on
  -- the exact @ApplyBootstrap@ allowlist with their matching
  -- call-site descriptor (ADR 0012 §1a), shared with the emitter via
  -- 'ModuleFastPathMethods'; a drift refuses here instead of
  -- emitting a shape the loader rejects.
  FInvokeDynamic bsm name desc ->
    unless ((bsm, name, desc) `elem` admittedIndySites)
      (Left ("unlisted invokedynamic site at " ++ ctx ++ ": " ++ bsm ++ "." ++ name ++ " " ++ desc))
  -- | Wave 18 cross-module @$direct@ @invokedynamic@ sites stay on
  -- the exact @ImportBootstrap@ coordinates with an admitted scalar
  -- lane descriptor (ADR 0012 §1c), shared with the emitter via
  -- 'ModuleFastPathMethods'; a drift refuses here instead of
  -- emitting a shape the loader rejects.
  FImportDynamic unit module_ symbol arity desc ->
    unless (importSiteOk unit module_ symbol arity desc)
      (Left ("unlisted importdynamic site at " ++ ctx ++ ": " ++ unit ++ "." ++ module_ ++ "." ++ symbol ++ " " ++ show arity ++ " " ++ desc))
  FIAdd -> Right ()
  FI2L -> Right ()
  FLMul -> Right ()
  FLAdd -> Right ()
  FLSub -> Right ()
  FLCmp -> Right ()
  FLAnd -> Right ()
  FLOr -> Right ()
  FLXor -> Right ()
  FLShl -> Right ()
  FLShr -> Right ()
  FLUShr -> Right ()
  FL2I -> Right ()
  FFAdd -> Right ()
  FDAdd -> Right ()
  FFMul -> Right ()
  FDMul -> Right ()
  FFDiv -> Right ()
  FDDiv -> Right ()
  FF2D -> Right ()
  FD2F -> Right ()
  FFCmpG -> Right ()
  FFCmpL -> Right ()
  FDCmpG -> Right ()
  FDCmpL -> Right ()
  FIfEq _ -> Right ()
  FIfLt _ -> Right ()
  FIReturn -> Right ()
  FAReturn -> Right ()
  FLReturn -> Right ()
  FReturn -> Right ()
  where
    slotOk slot =
      unless (0 <= slot && slot < maxLocals)
        (Left ("slot outside max_locals at " ++ ctx ++ ": " ++ show slot))
    arrayCountOk count =
      unless (0 <= count && count <= 64)
        (Left ("array count outside source-bound 0..64 at " ++ ctx ++ ": " ++ show count))
    validLabel name = not (null name) && all isLabelChar name
    checkField isPut o n d
      | not isPut && (o, n, d) == ("ghcjvm.rts.Fiber", "mask", "I") = Right ()
      | (o, n, d) == ("ghcjvm.rts.Fiber", "mask", "I") =
          Left ("putfield to the Fiber mask is refused at " ++ ctx)
      | (o, n, d) `elem` fiberFields = Right ()
      | isPut && o `elem` ["ghcjvm.rts.Con", "ghcjvm.rts.Info"] =
          Left ("putfield to Con or Info is refused at " ++ ctx ++ ": " ++ o ++ "." ++ n)
      | isPut = Left ("putfield to a generated table is refused at " ++ ctx ++ ": " ++ o ++ "." ++ n)
      | (o, n, d) == ("ghcjvm.rts.Con", "info", "Lghcjvm/rts/Info;") = Right ()
      | (o, n, d) == ("ghcjvm.rts.Info", "tag", "I") = Right ()
      | (o, n, d) == ("ghcjvm.rts.Info", "name", "Ljava/lang/String;") = Right ()
      | o == "ghcjvm.rts.Con$R2"
          && (n, d) `elem` [("r0", "Ljava/lang/Object;"), ("r1", "Ljava/lang/Object;")] = Right ()
      | (o, n, d) == ("ghcjvm.rts.Con$R1", "r0", "Ljava/lang/Object;") = Right ()
      | (o, n, d) == ("ghcjvm.rts.Con$W1", "w0", "J") = Right ()
      | o == owner && n == "infos" && d == "[Lghcjvm/rts/Info;" = Right ()
      | o == owner && (n, d) `elem` admittedModuleFields = Right ()
      | otherwise = Left ("unlisted field at " ++ ctx ++ ": " ++ o ++ "." ++ n)
    checkRtsClass cls =
      unless (cls == owner || "ghcjvm.rts." `isPrefixOf` cls)
        (Left ("class outside ghcjvm.rts at " ++ ctx ++ ": " ++ cls))

-- Contextual operations are never admitted by the default validator.
contextualOp :: FinishedMethod -> FinishedOp -> Bool
contextualOp m op = op == FGetField (fmOwner m) "bodyLiterals" "[Ljava/lang/Object;"
  || op `elem` [wordCopy, refCopy]

wordCopy, refCopy :: FinishedOp
wordCopy = FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J"
refCopy = FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;"

-- | This accelerator has one fallible reservation while incoming state is
-- intact, then a bounded straight-line region with no semantic safe point.
-- Source replay separately proves every operand and local's lexical meaning.
checkLexicalWindows :: [LexicalMethodScope] -> [(LM.Identity,Int,Int)] -> [LM.Constructor] -> [FinishedMethod] -> FinishedMethod -> Either String ()
checkLexicalWindows = checkLexicalWindowsWithParents DispatchResumeFlow [Thunk,Function]

-- Note [Post-dispatch algebraic arm slices]
--
-- The algebraic resume proves its own tag dispatch at the method head:
-- 'checkAlgebraicWindows' matches the exact source tag window first,
-- then splits the two arms off the dispatch labels itself and validates
-- the Leaf arm ('checkLeaf') and the Branch arm separately. The Branch
-- continuation therefore reaches the shared carrier gates already
-- dispatched: it carries its own reservation, the incoming pop, the
-- source-order field extraction and a straight-line body ending in its
-- terminal transfer, but no second dispatch window. Re-entering the
-- shared gates ('checkLexicalWindowsWithParents') with the straight-arm
-- flow keeps every budget, pop, literal, allocation and copy proof for
-- the slice while refusing a second window demand that no valid slice
-- can satisfy (real two-way programs such as the recursive 'Tree'
-- height resume otherwise decline with 'member dispatch shape').
-- A genuine member-anchored resume still carries its own window and
-- keeps the two-way dispatch rule bit for bit, so genuinely malformed
-- dispatch shapes keep failing closed. The replay mirrors this split:
-- its algebraic resume check owns the dispatch words while the lexical
-- member-dispatch gate only ever admits undispatched resumes.
--
-- Member resumes enter through their member function, so FUNCTION parents
-- are admitted alongside the original THUNK rule. Entry-body resumes
-- whose entry is the owner entry itself (the primary) take the same
-- tag-dispatch shape for multi-way cases; resumes entered through a
-- nested member or entry thunk keep the straight-line rule below, so a
-- member dispatch through a thunk-kind parent still refuses. The new
-- algebraic branch calls the parents variant only after splitting and
-- validating its own tag dispatcher.
-- See Note [Post-dispatch algebraic arm slices]. See Note [General
-- lexical multi-way resume dispatch] in ModuleLexicalThunkMethods.
--
-- | Which resume flow one validated carrier slice must satisfy.
-- 'DispatchResumeFlow' is the genuine member-anchored resume carrying
-- its own tag dispatch; 'StraightArmFlow' is a post-dispatch arm slice
-- that is already dispatched and must run straight into its terminal
-- transfer instead (see Note [Post-dispatch algebraic arm slices]).
data CarrierResumeFlow = DispatchResumeFlow | StraightArmFlow
  deriving (Eq, Show)
checkLexicalWindowsWithParents :: CarrierResumeFlow -> [InfoKind] -> [LexicalMethodScope] -> [(LM.Identity,Int,Int)] -> [LM.Constructor] -> [FinishedMethod] -> FinishedMethod -> Either String ()
checkLexicalWindowsWithParents flow parentKinds scope literals constructors methods m = do
  row <- one "method source scope" [r | r <- scope, lmsOwner r == fmBinding m, fmInfos m == [lmsInfo r]]
  unless (hasNoDupsOnSet show [(lmsOwner r,miIndex (lmsInfo r)) | r <- scope])
    (bad "duplicate lexical scope")
  mapM_ (\r -> do
    target <- one "source physical method" [x | x <- methods, fmBinding x == lmsOwner r, fmInfos x == [lmsInfo r]]
    unless (fmName target == "b" ++ show (miIndex (lmsInfo r))) (bad "source method label")) scope
  let info = lmsInfo row
      virtual name desc = FInvokeVirtual "ghcjvm.rts.Fiber" name desc
      count op = length (filter (== op) code)
      popsR = count (virtual "popR" "()Ljava/lang/Object;")
      popsW = count (virtual "popW" "()J")
      pushW = count (virtual "pushW" "(J)V")
      pushR = count (virtual "pushR" "(Ljava/lang/Object;)V")
      pushInfo = count (virtual "pushInfo" "(Lghcjvm/rts/Info;)V")
      isResume = miKind info == ReturnPoint
      reserve = virtual (if isResume then "reserveCurrentSegment" else "reserve") "(II)Z"
  case take 10 code of
    [FLabel entry,FLoadRef 1,FLdcInt w,FLdcInt r,call,FIfNe success,FLoadRef 1,failed,FIReturn,FLabel ready] ->
      unless (entry == fmName m && call == reserve && success == ready
        && failed == virtual "reserveFailed" "()I" && bounded w && bounded r
        && w == pushW && r == pushR + pushInfo) (bad "reservation budget/prefix")
    _ -> bad "reservation prefix"
  unless (count (virtual "reserve" "(II)Z") + count (virtual "reserveCurrentSegment" "(II)Z") == 1
    && listLast code == Just FIReturn) (bad "reservation count/tail")
  if isResume then do
    unless (miIncomingW info == 0 && miIncomingR info == 1 && miFormalArity info == 1
      && not (miCaptureFullWidth info)) (bad "resume incoming geometry")
    parent <- one "resume logical entry" [r | r <- scope, lmsOwner r == lmsOwner row,
      miIndex (lmsInfo r) == lmsEntry row, miKind (lmsInfo r) `elem` parentKinds]
    unless (miIndex (lmsInfo parent) < miIndex info) (bad "resume precedes entry")
    rest <- prefix [FLoadRef 1,virtual "popR" "()Ljava/lang/Object;",FPop] (drop 10 code)
    (refSlots,afterRefs) <- popLocals False (miSavedR info) rest
    (wordSlots,afterWords) <- popLocals True (miSavedW info) afterRefs
    unless (popsR == miSavedR info + 1 && popsW == miSavedW info
      && hasNoDupsOnSet id (refSlots ++ concatMap (\n->[n,n+1]) wordSlots))
      (bad "mixed saved lanes overlap/count")
    -- A tag dispatch is justified by the body that owns the case: a
    -- member FUNCTION parent, or the owner entry itself (a Thunk-kind
    -- non-private scope row, i.e. the primary). Entry resumes without a
    -- dispatch window keep the straight rule above bit for bit; a resume
    -- whose entry is a nested member or entry thunk keeps it too, so a
    -- member dispatch through a thunk-kind parent still refuses. See
    -- Note [General lexical multi-way resume dispatch] in
    -- ModuleLexicalThunkMethods.
    if flow == DispatchResumeFlow && miKind (lmsInfo parent) == Function
      then checkMemberResumeFlow afterWords
      else if flow == DispatchResumeFlow && miKind (lmsInfo parent) == Thunk && not (lmsPrivate parent)
        then case matchDispatch afterWords of
          Just (tags, arms) -> checkDispatchArms tags arms
          Nothing -> checkStraightFlow
        else checkStraightFlow
  else if miKind info == Thunk then do
    unless (miFormalArity info == miIncomingW info + miIncomingR info
      && miIncomingW info == miSavedW info && miIncomingR info == miSavedR info
      && miCaptureFullWidth info == (miIncomingW info /= 0) && popsR == 0 && popsW == 0)
        (bad "thunk capture geometry")
    checkStraightFlow
  else if miKind info == Function then do
    -- Private member entries stage formals then physical captures from
    -- the explicit banks and run straight-line into a terminal
    -- transfer; suspensions become their own resume methods, so the
    -- entry region keeps the straight-line rule. Formals are all
    -- lifted, hence every formal is counted in the incoming REF bank.
    unless (lmsPrivate row && lmsEntry row == miIndex info
      && 1 <= miFormalArity info && miFormalArity info <= 64
      && miSavedW info == 0 && miSavedR info == 0
      && not (miCaptureFullWidth info)
      && miIncomingR info >= miFormalArity info
      && miIncomingW info + miIncomingR info >= miFormalArity info
      && popsR == 0 && popsW == 0)
        (bad "member entry geometry")
    checkStraightFlow
  else bad "entry body kind is not a source entry"
  let actualLiterals = [(fmBinding m,miIndex info,index) |
        (i,FGetField _ "bodyLiterals" _) <- indexed,
        FLdcInt index : _ <- [drop (i+1) code]]
      expectedLiterals = [x | x@(owner,label,_) <- literals, owner == fmBinding m, label == miIndex info]
  unless (length actualLiterals == length expectedLiterals && sameMultiset actualLiterals expectedLiterals) (bad "literal occurrence inventory")
  mapM_ checkLiteral [(i,op) | (i,op@(FGetField _ "bodyLiterals" _)) <- indexed]
  allocations <- mapM checkArrayCtor [(i,o) | (i,FInvokeSpecial o "<init>" d) <- indexed,
    o `elem` ["ghcjvm.rts.Thunk","ghcjvm.rts.Con$ConN"], d == arrayCtor]
  -- Zero-capture @Thunk(Info)@ constructions share the runtime's canonical
  -- empty lanes (see the lowering's strict window): each must sit in the
  -- exact 7-op new\/dup\/infos-load\/init shape below, targeting a
  -- declared private zero-capture @Thunk@ scope row after the current
  -- method's own row.
  strictThunks <- mapM checkStrictThunk
    [i | (i,FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" d) <- indexed, d == strictThunkCtor]
  -- Small-capture @Thunk.ofRef1@\/@ofWord1@\/@ofWord1Ref1@ factories
  -- share the empty lane through the admitted triple (other @Thunk@
  -- statics, such as @touch@, keep their own gates and never reach
  -- the matcher below). Reference values stage through the method
  -- scratch slot, so the array-slot discipline below exempts exactly
  -- the verified staging positions the matcher returns.
  factoryStages <- fmap concat $ mapM checkFactoryThunk
    [(i,name,desc) | (i,FInvokeStatic "ghcjvm.rts.Thunk" name desc) <- indexed
    , name `elem` ["ofRef1","ofWord1","ofWord1Ref1"]]
  let consumed = concatMap (\i->[i-15,i-10]) allocations
      copies = [i | (i,op) <- indexed, op == wordCopy || op == refCopy]
  unless (List.sort consumed == copies) (bad "copied array escapes constructor")
  let arraySlots = [(slot,i) | (i,op) <- indexed, op == wordCopy || op == refCopy,
        FStoreRef slot : _ <- [drop (i+1) code]]
      allowedLoads = concatMap (\i->[i-2,i-1]) allocations
  mapM_ (\(i,op) -> case op of
    FLoadRef slot | slot `elem` map fst arraySlots -> unless (i `elem` allowedLoads || (slot,i) `elem` factoryStages) (bad "copied array escape")
    FStoreRef slot | slot `elem` map fst arraySlots -> unless ((slot,i-1) `elem` arraySlots || (slot,i) `elem` factoryStages) (bad "copied array overwrite")
    FNew cls -> do
      unless (cls `elem` "ghcjvm.rts.Thunk" : "ghcjvm.rts.Con$ConN" : map fst directPairs)
        (bad "unadmitted allocation class")
      when (cls `elem` ["ghcjvm.rts.Thunk","ghcjvm.rts.Con$ConN"])
        (unless (i+8 `elem` allocations || i+6 `elem` strictThunks) (bad "unjoined allocation"))
      when (cls `notElem` ["ghcjvm.rts.Thunk","ghcjvm.rts.Con$ConN"])
        (checkDirectCtor i cls)
    FInvokeSpecial cls "<init>" d -> unless ((cls,d) `elem` allowedCtors) (bad "constructor descriptor")
    _ -> Right ()) indexed
  where
    code = fmCode m
    indexed = zip [0::Int ..] code
    bad detail = Left ("lexical carrier " ++ detail ++ " at " ++ fmName m)
    one _ [x] = Right x
    one detail _ = bad detail
    bounded n = 0 <= n && n <= 64
    local word n = 2 <= n && n + (if word then 1 else 0) < fmMaxLocals m
    straight op = case op of
      FLabel _ -> False
      FGoto _ -> False
      FIfNe _ -> False
      FIfEq _ -> False
      FIfLt _ -> False
      FAReturn -> False
      _ -> True
    allowedCall (i,op) = case op of
      FInvokeVirtual owner name _ -> owner == "ghcjvm.rts.Fiber" && name `elem`
        ["reserve","reserveCurrentSegment","reserveFailed","pushR","pushW","pushInfo","popR","popW","takeR"]
      FInvokeStatic owner name _
        | owner == "ghcjvm.rts.Apply" -> name `elem` ["applyRef","applyWord","applyVoid"] && i == length code - 2
        | otherwise -> (owner,name) `elem` [("ghcjvm.rts.HeapClosureOps","captureWords"),("ghcjvm.rts.HeapClosureOps","captureRefs"),
          ("ghcjvm.rts.ApplyFrame","ref"),("ghcjvm.rts.ApplyFrame","word"),("ghcjvm.rts.ApplyFrame","voidFrame"),
          ("ghcjvm.rts.HeapClosureOps","constructorSizeWords"),("ghcjvm.rts.AllocationCharge","chargeAfterSuccess"),
          ("ghcjvm.rts.Thunk","ofRef1"),("ghcjvm.rts.Thunk","ofWord1"),("ghcjvm.rts.Thunk","ofWord1Ref1")]
      _ -> True
    checkStraightFlow =
      unless (length (filter (== FIReturn) code) == 2 && all straight (drop 10 code) && all allowedCall (zip [0::Int ..] code))
        (bad "non-straight allocation region")
    -- | Tag dispatch over the delivered constructor: the exact tag
    -- window the lowering pins once, then one straight
    -- transfer-ending segment per arm. Two-way member dispatches are
    -- the two-arm instance; entry-body multi-way dispatches (two or
    -- more data arms with an optional trailing DEFAULT fallthrough)
    -- share the same window and arm discipline. Only reachable when
    -- the tail past the saved-bank pops matches the dispatch window;
    -- every other resume keeps the straight rule above bit for bit.
    -- See Note [General lexical multi-way resume dispatch] in
    -- ModuleLexicalThunkMethods.
    checkMemberResumeFlow tailOps = case matchDispatch tailOps of
      Just (tags, arms) -> checkDispatchArms tags arms
      Nothing -> bad "member dispatch shape"
    checkDispatchArms tags arms =
      unless (all (`elem` [toInteger (LM.ctorTag c) | c <- constructors]) tags
        && hasNoDupsOnSet id tags
        && length arms == length tags + 1
        && hasNoDupsOnSet id (map fst arms)
        && all (straightSegment . snd) arms
        && all endsTransfer (map snd arms)
        && length (filter (== FIReturn) code) == 1 + length arms
        && all allowedDispatch (zip [0::Int ..] code)) (bad "member dispatch region")
    -- matchDispatch parses the flat dispatch the lowering pins:
    -- the tag window, one compare per data arm in source order,
    -- an optional goto to the fallthrough, then the arm segments
    -- in source order. Returns the compared tags alongside the
    -- (label, segment) arms; the last arm is the untargeted
    -- fallthrough (the final data arm, or the trailing DEFAULT).
    matchDispatch ops = do
      (slot, afterLoad) <- tagLoad ops
      let (compared, afterCompares) = compareChain slot afterLoad
      (gotoTarget, afterGoto) <- gotoTail afterCompares
      armList <- armSegments afterGoto
      matchArms compared gotoTarget armList
    tagLoad (FLoadRef 1:FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;":FLdcInt 0:FArrayLoad:
      FCheckCast "ghcjvm.rts.Con":FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;":
      FGetField "ghcjvm.rts.Info" "tag" "I":FStoreInt s:rest) = Just (s, rest)
    tagLoad _ = Nothing
    compareChain s (FLoadInt s2:FI2L:FLdcLong tag:FLCmp:FIfEq arm:rest) | s2 == s =
      let (compared, tail_) = compareChain s rest in ((tag, arm) : compared, tail_)
    compareChain _ rest = ([], rest)
    gotoTail (FGoto target : FLabel first : rest) | target /= first = Just (Just target, FLabel first : rest)
    gotoTail rest@(FLabel _ : _) = Just (Nothing, rest)
    gotoTail _ = Nothing
    armSegments (FLabel first : rest) = case break isLabel rest of
      (segment, remaining) | not (null segment) -> case remaining of
        [] -> Just [(first, segment)]
        _ : _ -> case armSegments remaining of
          Just arms -> Just ((first, segment) : arms)
          Nothing -> Nothing
      _ -> Nothing
    armSegments _ = Nothing
    matchArms compared gotoTarget arms
      | length compared >= 1
      , length arms == length compared + 1
      , listInit (map fst arms) == Just (map snd compared)
      , maybe False (`notElem` map snd compared) (listLast (map fst arms))
      , hasNoDupsOnSet id (map fst arms)
      , gotoTargetOk gotoTarget arms
      , not (any (hasTagLoad . snd) arms) =
        Just (map fst compared, arms)
      | otherwise = Nothing
    gotoTargetOk (Just target) arms = listLast (map fst arms) == Just target
    gotoTargetOk Nothing _ = True
    hasTagLoad segment = or [isTagLoadStart tail_ | tail_ <- List.tails segment]
    isTagLoadStart (FLoadRef 1:FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;":FLdcInt 0:FArrayLoad:
      FCheckCast "ghcjvm.rts.Con":FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;":
      FGetField "ghcjvm.rts.Info" "tag" "I":FStoreInt _:_) = True
    isTagLoadStart _ = False
    straightSegment segment = not (null segment) && all straight segment
    isLabel (FLabel _) = True
    isLabel _ = False
    endsTransfer segment = listLast segment == Just FIReturn
    allowedDispatch (i, op) = case op of
      FInvokeStatic owner name _
        | owner == "ghcjvm.rts.Apply" -> name `elem` ["applyRef", "applyWord", "applyVoid"]
          && i + 1 < length code && atIndex code (i + 1) == Just FIReturn
      _ -> allowedCall (i, op)
    prefix expected xs = if take (length expected) xs == expected then Right (drop (length expected) xs) else bad "saved prefix"
    popLocals _ 0 xs = Right ([],xs)
    popLocals word n xs | bounded n = case xs of
      FLoadRef 1 : FInvokeVirtual "ghcjvm.rts.Fiber" name desc : store : rest
        | (name,desc) == (if word then ("popW","()J") else ("popR","()Ljava/lang/Object;")) -> do
          slot <- case store of
            FStoreWord s | word && local True s -> Right s
            FStoreRef s | not word && local False s -> Right s
            _ -> bad "saved local store"
          (slots,tailOps) <- popLocals word (n-1) rest
          Right (slot:slots,tailOps)
      _ -> bad "saved bank pop"
    popLocals _ _ _ = bad "saved bank bounds"
    checkLiteral (i,field) = case drop (i-1) code of
      FLoadRef 0 : f : FLdcInt index : FArrayLoad : FStoreRef slot : _
        | i > 0 && f == field && field == FGetField (fmOwner m) "bodyLiterals" "[Ljava/lang/Object;"
          && index >= 0 && local False slot -> Right ()
      _ -> bad "literal window"
    arrayCtor = "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"
    -- | The zero-capture @Thunk(Info)@ initializer: both lanes
    -- canonicalize to the runtime's shared @EMPTY_WORDS@\/@EMPTY_REFS@,
    -- so the lowering emits no capture call and no empty array.
    strictThunkCtor = "(Lghcjvm/rts/Info;)V"
    allowedCtors = ("ghcjvm.rts.Thunk",arrayCtor) : ("ghcjvm.rts.Thunk",strictThunkCtor)
      : ("ghcjvm.rts.Con$ConN",arrayCtor) : directPairs
    -- | One zero-capture @Thunk(Info)@ construction must sit in the exact
    -- strict window the lowering emits: @FNew@\/@FDup@, the owned @infos@
    -- load of a declared private zero-capture @Thunk@ scope row after the
    -- current method's own row, then the strict initializer. Anything else
    -- (a non-private, public-primary, wrong-geometry or forward-missing
    -- target, or a stray strict initializer outside the window) refuses.
    checkStrictThunk j = case drop (j-6) code of
      FNew cls : FDup : FLoadRef 0 : FGetField owner "infos" "[Lghcjvm/rts/Info;" : FLdcInt target
        : FArrayLoad : _
          | j >= 6 && cls == "ghcjvm.rts.Thunk" && owner == fmOwner m && target >= 0 -> do
            targetRow <- one "strict thunk target"
              [row | row <- scope, lmsPrivate row, lmsOwner row == fmBinding m
              , miIndex (lmsInfo row) == target, miKind (lmsInfo row) == Thunk]
            unless (target > current && zeroCapture (lmsInfo targetRow))
              (bad "strict thunk target geometry")
            Right j
      _ -> bad "strict thunk window"
      where current = case fmInfos m of [info] -> miIndex info; _ -> -1
    zeroCapture info = miKind info == Thunk && miFormalArity info == 0
      && miIncomingW info == 0 && miIncomingR info == 0
      && miSavedW info == 0 && miSavedR info == 0 && not (miCaptureFullWidth info)
    -- | Small-capture @Thunk.ofRef1@\/@ofWord1@\/@ofWord1Ref1@
    -- constructions share the empty lane through the admitted factory
    -- triple instead of the captured-array window: the owned @infos@
    -- load of a declared private Thunk scope row after the current
    -- method's own row whose incoming geometry matches the factory
    -- lanes, reference values staged through one ref scratch slot,
    -- word values as single local loads. Anything else (a wrong lane
    -- count, an unstaged reference, a non-load word value, or a stray
    -- factory call outside the window) refuses.
    checkFactoryThunk (j,name,desc)
      | (name,desc) == ("ofRef1","(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;") =
        case drop (j-6) code of
          FStoreRef tr : FLoadRef 0 : FGetField owner "infos" "[Lghcjvm/rts/Info;" : FLdcInt target
            : FArrayLoad : FLoadRef tr' : _
              | j >= 6 && owner == fmOwner m && target >= 0 && tr == tr' && local False tr -> do
                checkFactoryTarget 0 1 target
                Right [(tr,j-6),(tr,j-1)]
          _ -> bad "thunk factory window"
      | (name,desc) == ("ofWord1","(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;") =
        case drop (j-5) code of
          FLoadRef 0 : FGetField owner "infos" "[Lghcjvm/rts/Info;" : FLdcInt target
            : FArrayLoad : FLoadWord slot : _
              | j >= 5 && owner == fmOwner m && target >= 0 && local True slot -> do
                checkFactoryTarget 1 0 target
                Right []
          _ -> bad "thunk factory window"
      | (name,desc) == ("ofWord1Ref1","(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;") =
        case drop (j-7) code of
          FStoreRef tr : FLoadRef 0 : FGetField owner "infos" "[Lghcjvm/rts/Info;" : FLdcInt target
            : FArrayLoad : FLoadWord slot : FLoadRef tr' : _
              | j >= 7 && owner == fmOwner m && target >= 0 && tr == tr' && local False tr && local True slot -> do
                checkFactoryTarget 1 1 target
                Right [(tr,j-7),(tr,j-1)]
          _ -> bad "thunk factory window"
      | otherwise = bad "unadmitted thunk factory"
    checkFactoryTarget w r target = do
      targetRow <- one "factory thunk target"
        [row | row <- scope, lmsPrivate row, lmsOwner row == fmBinding m
        , miIndex (lmsInfo row) == target, miKind (lmsInfo row) == Thunk]
      unless (target > currentFactory && miIncomingW (lmsInfo targetRow) == w
        && miIncomingR (lmsInfo targetRow) == r)
        (bad "factory thunk target geometry")
      where currentFactory = case fmInfos m of [info] -> miIndex info; _ -> -1
    -- | Direct constructor shapes derived from the typed constructor
    -- table, mirroring the lowering's shape map
    -- (ModuleLexicalThunkMethods.shape): only int/lifted-only rows
    -- project a direct class/descriptor pair, and only those pairs
    -- admit an allocation. Rows with other representations, and field
    -- counts outside the six direct shapes, stay on the captured-array
    -- Con$ConN carrier whose own window already ties target and layout.
    -- One 'Set' serves the membership probe below: each
    -- constructor is classified once instead of re-scanned per
    -- window (See Note [B3 Finished Single-Pass Keys]).
    directPairSet = Set.fromList
      [(cls,d) | c <- constructors, all (`elem` ["int","lifted"]) (LM.ctorFieldReps c)
      , let (cls,d) = directShape
              (length (filter (=="int") (LM.ctorFieldReps c)))
              (length (filter (=="lifted") (LM.ctorFieldReps c)))
      , cls /= "ghcjvm.rts.Con$ConN"]
    directPairs = Set.toList directPairSet
    directShape :: Int -> Int -> (String,String)
    directShape 0 0 = ("ghcjvm.rts.Con$C0","(Lghcjvm/rts/Info;)V")
    directShape 1 0 = ("ghcjvm.rts.Con$W1","(Lghcjvm/rts/Info;J)V")
    directShape 2 0 = ("ghcjvm.rts.Con$W2","(Lghcjvm/rts/Info;JJ)V")
    directShape 0 1 = ("ghcjvm.rts.Con$R1","(Lghcjvm/rts/Info;Ljava/lang/Object;)V")
    directShape 0 2 = ("ghcjvm.rts.Con$R2","(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V")
    directShape 1 1 = ("ghcjvm.rts.Con$W1R1","(Lghcjvm/rts/Info;JLjava/lang/Object;)V")
    directShape _ _ = ("ghcjvm.rts.Con$ConN",arrayCtor)
    -- | Direct-shape allocations sit in the exact lowering window:
    -- new/dup, the cons-table load of a typed constructor row whose
    -- derived pair matches the allocated class, then straight value
    -- operands into the matching <init>. The surrounding charge window
    -- stays under the unchanged straight-line and call gates.
    checkDirectCtor i cls = case drop (i+1) code of
      FDup : FLoadRef 0 : FGetField o "cons" "[Lghcjvm/rts/Info;" : FLdcInt target : FArrayLoad : rest
        | o == fmOwner m
        , Just ctor <- atIndex constructors target ->
          let reps = LM.ctorFieldReps ctor
              want = directShape (length (filter (=="int") reps)) (length (filter (=="lifted") reps))
          in if all (`elem` ["int","lifted"]) reps && Set.member want directPairSet && fst want == cls
            then case break isCtorInit rest of
              (values, FInvokeSpecial got "<init>" d : _)
                | got == cls && (got,d) == want && all straight values -> Right ()
              _ -> bad "direct constructor transfer"
            else bad "direct constructor target"
      _ -> bad "direct constructor window"
    isCtorInit (FInvokeSpecial _ "<init>" _) = True
    isCtorInit _ = False
    checkArrayCtor (i,cls) = case drop (i-18) code of
      FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "w" "[J" : FLdcInt w : wc : FStoreRef ws :
        FLoadRef 1 : FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;" : FLdcInt r : rc : FStoreRef rs :
        FNew fresh : FDup : FLoadRef 0 : FGetField owner table "[Lghcjvm/rts/Info;" : FLdcInt target : FArrayLoad :
        FLoadRef wl : FLoadRef rl : FInvokeSpecial called "<init>" d : FStoreRef result : _
          | i >= 18 && bounded w && bounded r && wc == wordCopy && rc == refCopy
            && fresh == cls && called == cls && d == arrayCtor && owner == fmOwner m
            && ws == wl && rs == rl && ws /= rs && all (local False) [ws,rs,result] -> do
            if cls == "ghcjvm.rts.Thunk" then do
              targetRow <- one "private constructor target" [row | row <- scope, lmsPrivate row,
                lmsOwner row == fmBinding m, miIndex (lmsInfo row) == target, miKind (lmsInfo row) == Thunk]
              unless (table == "infos" && target > current && miIncomingW (lmsInfo targetRow) == w
                && miIncomingR (lmsInfo targetRow) == r) (bad "capture prefix/forward target")
            else do
              unless (table == "cons") (bad "constructor index")
              ctor <- case atIndex constructors target of
                Just found -> Right found
                Nothing -> bad "constructor index"
              let reps = LM.ctorFieldReps ctor
              unless (all (`elem` ["int","lifted"]) reps && length (filter (=="int") reps) == w
                && length (filter (=="lifted") reps) == r) (bad "constructor prefix/layout")
            Right i
      _ -> bad "captured array constructor window"
      where current = case fmInfos m of [info] -> miIndex info; _ -> -1

-- Source-derived primitive context, independent of the request model and its
-- typed paths. No branch arm becomes an Info or a public binding.
data AlgebraicProfile = AlgebraicProfile
  { apOwner :: LM.Identity
  , apEntryInfo :: MethodInfo
  , apPrivateInfos :: [MethodInfo]
  , apBranchIndex :: Int
  } deriving (Eq,Show)

validateFinishedMethodWithAlgebraicInfos :: [AlgebraicProfile] -> [LM.Constructor] -> [LM.Identity] -> [(LM.Identity,Integer)] -> [FinishedMethod] -> FinishedMethod -> Either String ()
validateFinishedMethodWithAlgebraicInfos profiles constructors = validateFinishedMethodContext profiles [] [] [] constructors []

checkAlgebraicWindows :: [AlgebraicProfile] -> [LM.Constructor] -> [FinishedMethod] -> FinishedMethod -> Either String ()
checkAlgebraicWindows profiles constructors methods method=do
 profile<-one "source profile" [p | p<-profiles,apOwner p==fmBinding method,any (\i->fmInfos method==[i]) (apEntryInfo p:apPrivateInfos p)]
 let entry=apEntryInfo profile
     base=miIndex entry
     allInfos=entry:apPrivateInfos profile
     scope=[LexicalMethodScope (apOwner profile) info (if miKind info==ReturnPoint then base else miIndex info) (miKind info==Thunk) | info<-allInfos]
 unless (entry==MethodInfo base Function ("b"++show base) 1 0 1 0 0 False
   && apBranchIndex profile `elem` [0,1]
   && apPrivateInfos profile==[MethodInfo (base+1) ReturnPoint ("b"++show (base+1)) 1 0 1 0 0 False
     ,MethodInfo (base+2) Thunk ("b"++show (base+2)) 2 0 2 0 2 False
     ,MethodInfo (base+3) Thunk ("b"++show (base+3)) 1 0 1 0 1 False
     ,MethodInfo (base+4) Thunk ("b"++show (base+4)) 1 0 1 0 1 False]) (bad "source Info geometry")
 mapM_ (\info->do
   found<-one "complete singleton source method" [m | m<-methods,fmBinding m==apOwner profile,fmInfos m==[info]]
   unless (fmName found=="b"++show (miIndex info)) (bad "source method label")) allInfos
 current<-one "current singleton Info" (fmInfos method)
 case miKind current of
   Function->unless (fmCode method==[FLabel (fmName method)]++reservation "reserve" 0 1 "lexical_reserved"
     ++[FLoadRef 1]++infoLoad (base+1)++[FInvokeVirtual fiber_ "pushInfo" "(Lghcjvm/rts/Info;)V",FLdcInt 1,FIReturn])
       (bad "entry must publish one source case continuation before ENTER")
   Thunk->do
     let targets=thunkTargets (fmCode method)
         news=[cls | FNew cls<-fmCode method]
     unless (if miIncomingR current==2 then targets==[base+3,base+4] && news==replicate 2 "ghcjvm.rts.Thunk" else null targets && null news)
       (bad "private allocation sites do not match source lexical ownership")
     checkLexicalWindowsWithParents DispatchResumeFlow [Function] scope [] constructors methods method
     if miIncomingR current==1 then
       unless (takeLast 13 (fmCode method)==publishTail base && null [() | FInvokeStatic "ghcjvm.rts.Apply" _ _<-fmCode method])
         (bad "private saturated tail transfer")
       else unless (null [() | FPutField _ _ _<-fmCode method]) (bad "unexpected private transfer field")
   ReturnPoint->do
     let branchIndex=apBranchIndex profile
         leafLabel=armName (1-branchIndex)
         branchLabel=armName branchIndex
     -- The dispatch long is the source-derived single-lifted-field constructor
     -- tag, never a spelled constant: a renamed 1-field/2-field shape keeps its
     -- own distinct tags while a missing, duplicated, or colliding tag refuses.
     leafTag<-case [LM.ctorTag c | c<-constructors,LM.ctorFieldReps c==["lifted"]] of
       [tag]->Right (toInteger tag)
       _->bad "single-field source constructor tag is missing or duplicated"
     (tagSlot,body)<-case fmCode method of
       FLabel entryName:FLoadRef 1:FGetField f "r" "[Ljava/lang/Object;":FLdcInt 0:FArrayLoad:
         FCheckCast "ghcjvm.rts.Con":FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;":
         FGetField "ghcjvm.rts.Info" "tag" "I":FStoreInt slot_:FLoadInt slotAgain:FI2L:FLdcLong tag:FLCmp:FIfEq leaf:FGoto branch:rest
           | entryName==fmName method && f==fiber_ && slot_==slotAgain && local slot_ && tag==leafTag && leaf==leafLabel && branch==branchLabel -> Right (slot_,rest)
       _->bad "tag dispatch must precede frame mutation"
     let firstLabel=armName 0;secondLabel=armName 1
     (first,second)<-case body of
       FLabel firstName:rest | firstName==firstLabel->case break (==FLabel secondLabel) rest of
         (left,FLabel _:right)->Right (left,right)
         _->bad "second source arm is missing"
       _->bad "arm order is not source alternative order"
     let (leafOps,branchOps)=if branchIndex==0 then (second,first) else (first,second)
     checkLeaf leafOps
     let branchMethod=method{fmCode=FLabel (fmName method):branchOps}
     unless (thunkTargets branchOps==[base+2] && [cls | FNew cls<-branchOps]==["ghcjvm.rts.Thunk","ghcjvm.rts.Con$W1"])
       (bad "Branch allocation sites do not match source lexical ownership")
     case drop 13 (fmCode branchMethod) of
       FLoadRef 1:FGetField f "r" "[Ljava/lang/Object;":FLdcInt 0:FArrayLoad:FCheckCast "ghcjvm.rts.Con$R2":
         FGetField "ghcjvm.rts.Con$R2" "r0" "Ljava/lang/Object;":FStoreRef left:
         FLoadRef 1:FGetField f2 "r" "[Ljava/lang/Object;":FLdcInt 0:FArrayLoad:FCheckCast "ghcjvm.rts.Con$R2":
         FGetField "ghcjvm.rts.Con$R2" "r1" "Ljava/lang/Object;":FStoreRef right:_
           | f==fiber_ && f2==fiber_ && local left && local right && left/=right->Right ()
       _->bad "Branch fields must be extracted in source order from the live incoming R0"
     -- The Branch continuation is already dispatched above: re-enter the
     -- shared gates for its own budget, pops, literals and allocations,
     -- but keep the straight-arm rule instead of demanding a second
     -- dispatch window. See Note [Post-dispatch algebraic arm slices].
     checkLexicalWindowsWithParents StraightArmFlow [Function] scope [] constructors methods branchMethod
     unless (null [() | FPutField _ _ _<-branchOps] && tagSlot>=2) (bad "branch transfer changed")
 where
 code=fmCode method
 thunkTargets operations=[target | (i,FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" _) <- zip [0::Int ..] operations
   ,FLdcInt target:_ <- [drop (i-4) operations],i>=4]
 bad detail=Left ("algebraic carrier "++detail++" at "++fmName method)
 one _ [x]=Right x
 one detail _=bad detail
 local slot_=2<=slot_ && slot_<fmMaxLocals method
 fiber_="ghcjvm.rts.Fiber"
 infoLoad index=[FLoadRef 0,FGetField (fmOwner method) "infos" "[Lghcjvm/rts/Info;",FLdcInt index,FArrayLoad]
 consLoad index=[FLoadRef 0,FGetField (fmOwner method) "cons" "[Lghcjvm/rts/Info;",FLdcInt index,FArrayLoad]
 reservation helper words_ refs ready=[FLoadRef 1,FLdcInt words_,FLdcInt refs,FInvokeVirtual fiber_ helper "(II)Z",FIfNe ready
   ,FLoadRef 1,FInvokeVirtual fiber_ "reserveFailed" "()I",FIReturn,FLabel ready]
 armName :: Int -> String
 armName index="tree_alt"++show index
 takeLast n xs=drop (length xs-n) xs
 publishTail base=case takeLast 13 code of
   actual@[FLoadRef 1,FGetField f "r" "[Ljava/lang/Object;",FLdcInt 0,FLoadRef value,FArrayStore,
     FLoadRef 1,FLoadRef 0,FGetField owner "infos" "[Lghcjvm/rts/Info;",FLdcInt target,FArrayLoad,
     FPutField f2 "next" "Lghcjvm/rts/Info;",FLdcInt 0,FIReturn]
       | f==fiber_ && f2==fiber_ && owner==fmOwner method && target==base && local value -> actual
   _->[]
 checkLeaf ops=case ops of
   FLoadRef 1:FInvokeVirtual f "popR" "()Ljava/lang/Object;":FPop:FNew "ghcjvm.rts.Con$W1":FDup:
     FLoadRef 0:FGetField owner "cons" "[Lghcjvm/rts/Info;":FLdcInt index:FArrayLoad:FLdcLong payload:
     FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V":FStoreRef target:rest
       | f==fiber_ && owner==fmOwner method && local target -> do
         unless (index>=0 && isIntCtor (atIndex constructors index)
           && negate (2^(63::Int))<=payload && payload<2^(63::Int)) (bad "Leaf constructor descriptor/payload")
         let charge=[FLoadRef 1]++consLoad index++[FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I",FI2L,FLdcLong 8,FLMul
               ,FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"]
         scratch<-case drop (length charge) rest of FLoadRef 1:FLdcInt 0:FInvokeVirtual _ "takeR" _:FStoreRef value:_->Right value;_->bad "Leaf clear window"
         let clear=concat [[FLoadRef 1,FLdcInt n,FInvokeVirtual fiber_ "takeR" "(I)Ljava/lang/Object;",FStoreRef scratch] | n<-[0..63]]
             publish=[FLoadRef 1,FGetField fiber_ "r" "[Ljava/lang/Object;",FLdcInt 0,FLoadRef target,FArrayStore,FLdcInt 2,FIReturn]
         unless (local scratch && scratch/=target && rest==charge++clear++publish) (bad "Leaf must pop/box/charge/publish/RETURN without extra reserve")
   _->bad "Leaf allocation/return window"
 intCon=LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing
 -- | Total pinned integer-constructor probe: only the exact I# row admits.
 isIntCtor (Just c)=LM.ctorId c==intCon && LM.ctorTag c==1 && LM.ctorFieldReps c==["int"]
 isIntCtor Nothing=False
