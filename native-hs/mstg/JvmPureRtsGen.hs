-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell embedded RTS classes for the MSTG JVM backend.
--
-- Emits the @bridge\/rt@ runtime support classes as @ClassFile v69@
-- bytes with no @java@, @javac@, or subprocess use ('INV-COMP-006'):
-- 'pureRtsClasses' carries @(binary-name, bytes)@ pairs and
-- 'rtsSelfCheck' re-validates magic, version, and @StackMapTable@
-- presence per class in pure Haskell.
--
-- Member contract (fixed; backend call emission targets these exact
-- names and descriptors):
--
-- * @Thunk@: @int state@, @Object value@, @protected Thunk()V@,
--   @abstract Object compute()Ljava\/lang\/Object;@,
--   @static Object force(Object)@ (WHNF loop, @ACC_SYNCHRONIZED@
--   0-\>1-\>2 state machine, @RuntimeException \"<<loop>>\"@ on
--   re-entry), @static int forceCount()I@ (call counter).
-- * @Fun@: @abstract int arity()I@,
--   @abstract Object apply(Object[])@.
-- * @Pap extends Fun@: @Fun fn@, @Object[] captured@, the
--   concatenating @Pap@ constructor, @arity@ clamped at zero, and the
--   under-\/exact-\/over @apply@ dispatcher.
-- * @ConData@: @int tag@, @Object[] objs@, @long[] longs@,
--   @double[] doubles@ plus the full constructor.
-- * @Tuple2\/3\/4@: @Object@ fields plus the full constructor.
-- * @MutVar@: @volatile Object value@ plus the wrapping constructor.
-- * @ByteArr@: @byte[] bytes@ allocated with @newarray@.
-- * @Tuple2@\/@Tuple3@\/@Tuple4@: shared unboxed-tuple carriers
--   with @Object@ fields @f0@.. (wider arities ride @Object[]@).
-- * @HsArr@: @Object[] arr@ backing @Array#@\/@SmallArray#@\/
--   @MutableArray#@ (elements boxed; the backend unboxes per result rep).
-- * @HsMVar@: @Object val@ cell backing @MVar#@ take\/put.
-- * @HsTVar@: @Object val@ cell backing @TVar#@ (STM commit is a stub).
-- * @HsWeak@: @Object key\/val\/fin@ backing @Weak#@ (never finalized).
-- * @HsStable@: @long h@ handle backing @StablePtr#@\/@StableName#@.
-- * @HsBigNat@: @byte[] digits@ backing @BigNat@ literals.
-- * @HsExn extends RuntimeException@: @Object payload@ plus a
--   @fillInStackTrace@ that returns @this@.
--
-- Foreign @ccall@\/@primcall@ sites need no RTS class: each site
-- lowers inline to an argument-evaluating stub returning the type
-- default (dynamic calls use the same stub shape).
module JvmPureRtsGen
  ( pureRtsClasses
  , rtsSelfCheck
  , pureRtsMembers
  , pureRtsMemberFor
  ) where

import Data.Bits (shiftR, (.&.))
import Data.Char (ord)
import Data.List (sortOn)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- Public surface
-- ---------------------------------------------------------------------------

-- | Embedded RTS classes as @(binary-name, class-bytes)@ pairs with
-- @/@ separators. Total: a class that fails to assemble is omitted
-- here and reported as @False@ by 'rtsSelfCheck'.
pureRtsClasses :: [(String, BS.ByteString)]
pureRtsClasses = [(name, bytes) | (name, Right bytes) <- assembled]

-- | Pure-Haskell self check per class: magic @0xCAFEBABE@, version
-- @v69@ (@minor 0@, @major 69@), and @StackMapTable@ presence for the
-- classes whose methods branch (@Thunk@, @Pap@). @False@ marks a
-- class that failed to assemble or failed a check.
rtsSelfCheck :: [(String, Bool)]
rtsSelfCheck = [(name, checkClass name res) | (name, res) <- assembled]

-- ---------------------------------------------------------------------------
-- Class table
-- ---------------------------------------------------------------------------

thunkCls, funCls, papCls, conCls :: String
thunkCls = "bridge/rt/Thunk"
funCls = "bridge/rt/Fun"
papCls = "bridge/rt/Pap"
conCls = "bridge/rt/ConData"

objCls, objDesc, objArrDesc :: String
objCls = "java/lang/Object"
objDesc = "Ljava/lang/Object;"
objArrDesc = "[Ljava/lang/Object;"

funDesc :: String
funDesc = "Lbridge/rt/Fun;"

rtExnCls :: String
rtExnCls = "java/lang/RuntimeException"

arraycopyDesc :: String
arraycopyDesc = "(Ljava/lang/Object;ILjava/lang/Object;II)V"

-- | @(this-class, super-class, access, fields, methods)@ per
-- emitted class: the single spec table both byte assembly and
-- 'pureRtsMembers' derive from, so the declared member contract
-- can never drift from the emitted descriptors.
classSpecs :: [(String, String, Int, [FieldSpec], [AsmMethod])]
classSpecs =
  [ (thunkCls, objCls, 0x0421, thunkFields, thunkMethods)
  , (funCls, objCls, 0x0421, [], funMethods)
  , (papCls, funCls, 0x0021, papFields, papMethods)
  , (conCls, objCls, 0x0021, conFields, [conCtor])
  , ("bridge/rt/Tuple2", objCls, 0x0021, tuple2Fields, [tupleCtor "bridge/rt/Tuple2" 2])
  , ("bridge/rt/Tuple3", objCls, 0x0021, tuple3Fields, [tupleCtor "bridge/rt/Tuple3" 3])
  , ("bridge/rt/Tuple4", objCls, 0x0021, tuple4Fields, [tupleCtor "bridge/rt/Tuple4" 4])
  , ("bridge/rt/MutVar", objCls, 0x0021, mutFields, [mutCtor])
  , ("bridge/rt/ByteArr", objCls, 0x0021, byteFields, [byteCtor])
  , ("bridge/rt/HsArr", objCls, 0x0021, hsArrFields, [hsArrCtor])
  , ("bridge/rt/HsMVar", objCls, 0x0021, hsCellFields, [hsCellCtor "bridge/rt/HsMVar"])
  , ("bridge/rt/HsTVar", objCls, 0x0021, hsCellFields, [hsCellCtor "bridge/rt/HsTVar"])
  , ("bridge/rt/HsWeak", objCls, 0x0021, hsWeakFields, [hsWeakCtor])
  , ("bridge/rt/HsStable", objCls, 0x0021, hsStableFields, [hsStableCtor])
  , ("bridge/rt/HsBigNat", objCls, 0x0021, hsBigNatFields, [hsBigNatCtor])
  , ("bridge/rt/HsExn", rtExnCls, 0x0021, hsexnFields, hsexnMethods)
  ]

assembled :: [(String, Either String BS.ByteString)]
assembled =
  [ (name, assembleClass name super access fields methods)
  | (name, super, access, fields, methods) <- classSpecs
  ]

-- | @(owner, name, descriptor)@ of every field and method the
-- emitted @bridge\/rt@ classes declare, derived from 'classSpecs'
-- (the same specs the assembler consumes). This is the bridge
-- spelling of the member contract: 'JvmRtsAbi' pins every
-- @bridge\/rt@ member reference found in emitted bytes against
-- this table, just as production references are pinned against
-- @JvmRtsAbi.productionRtsMembers@ (@ghcjvm\/rts\/@ descriptors).
-- See Note [Production Member Alignment] in 'JvmRtsAbi'.
pureRtsMembers :: [(String, String, String)]
pureRtsMembers =
  [ (cls, fname, fdesc)
  | (cls, _, _, fields, _) <- classSpecs
  , (fname, fdesc, _) <- fields
  ]
  ++ [ (cls, amName m, amDesc m)
     | (cls, _, _, _, methods) <- classSpecs
     , m <- methods
     ]

-- | Descriptor of one declared bridge member, by owner and name.
-- Refuses unknown owners\/names instead of guessing a spelling.
pureRtsMemberFor :: String -> String -> Either String String
pureRtsMemberFor owner name =
  case [d | (o, n, d) <- pureRtsMembers, o == owner, n == name] of
    (d : _) -> Right d
    [] -> Left ("unknown bridge/rt member: " ++ owner ++ "." ++ name)

-- ---------------------------------------------------------------------------
-- Member definitions
-- ---------------------------------------------------------------------------

-- | @(name, descriptor, access-flags)@.
type FieldSpec = (String, String, Int)

thunkFields :: [FieldSpec]
thunkFields =
  [ ("state", "I", 0x0001)
  , ("value", objDesc, 0x0001)
  , ("forceCounter", "I", 0x000A)
  ]

thunkMethods :: [AsmMethod]
thunkMethods =
  [ mkMethod "<init>" "()V" 0x0004 1 [VRef]
      [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V", OReturn ]
  , mkAbstract "compute" ("()" ++ objDesc) 0x0401
  , mkMethod "force" ("(" ++ objDesc ++ ")" ++ objDesc) 0x0029 4 [VRef, VCls thunkCls, VInt, VRef] thunkForceOps
  , mkMethod "forceCount" "()I" 0x0009 0 []
      [ OGetStatic thunkCls "forceCounter" "I", OIReturn ]
  ]

-- | @force@: synchronized WHNF loop over @state@ 0-\>1-\>2.
thunkForceOps :: [Op]
thunkForceOps =
  [ OGetStatic thunkCls "forceCounter" "I", OConstInt 1, OIAdd
  , ODup, OPutStatic thunkCls "forceCounter" "I", OPop
  , OLabel "loop"
  , OLoadRef 0, OInstanceOf thunkCls, OIfEq "done"
  , OLoadRef 0, OCheckCast thunkCls, OStoreRef 1
  , OLoadRef 1, OGetField thunkCls "state" "I", OStoreInt 2
  , OLoadInt 2, OConstInt 2, OIfIcmp CEq "st2"
  , OLoadInt 2, OIfNe "st1"
  , OLoadRef 1, OConstInt 1, OPutField thunkCls "state" "I"
  , OLoadRef 1, OInvokeVirtual thunkCls "compute" ("()" ++ objDesc), OStoreRef 3
  , OLoadRef 1, OLoadRef 3, OPutField thunkCls "value" objDesc
  , OLoadRef 1, OConstInt 2, OPutField thunkCls "state" "I"
  , OLoadRef 3, OStoreRef 0
  , OGoto "loop"
  , OLabel "st2"
  , OLoadRef 1, OGetField thunkCls "value" objDesc, OStoreRef 0
  , OGoto "loop"
  , OLabel "st1"
  , ONew rtExnCls, ODup, OLdcString "<<loop>>"
  , OInvokeSpecial rtExnCls "<init>" "(Ljava/lang/String;)V"
  , OAthrow
  , OLabel "done"
  , OLoadRef 0, OAReturn
  ]

funMethods :: [AsmMethod]
funMethods =
  [ mkMethod "<init>" "()V" 0x0001 1 [VRef]
      [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V", OReturn ]
  , mkAbstract "arity" "()I" 0x0401
  , mkAbstract "apply" ("(" ++ objArrDesc ++ ")" ++ objDesc) 0x0401
  ]

papFields :: [FieldSpec]
papFields =
  [ ("fn", funDesc, 0x0001)
  , ("captured", objArrDesc, 0x0001)
  ]

papMethods :: [AsmMethod]
papMethods =
  [ mkMethod "<init>" ("(" ++ funDesc ++ objArrDesc ++ ")V") 0x0001 3 [VRef, VRef, VRef]
      [ OLoadRef 0, OInvokeSpecial funCls "<init>" "()V"
      , OLoadRef 0, OLoadRef 1, OPutField papCls "fn" funDesc
      , OLoadRef 0, OLoadRef 2, OPutField papCls "captured" objArrDesc
      , OReturn
      ]
  , mkMethod "arity" "()I" 0x0001 2 [VCls papCls, VInt] papArityOps
  , mkMethod "apply" ("(" ++ objArrDesc ++ ")" ++ objDesc) 0x0001 12 papApplyLocals papApplyOps
  ]

-- | Slots: 0 @this@, 1 @args@, 2 @newLen@, 3 @full@, 4 @fnArity@,
-- 5 @head\/tmp@, 6 @r@, 7 @rest@, 8 @f@, 9 @k@, 10 @n@, 11 @chunk@.
papApplyLocals :: [VType]
papApplyLocals =
  [ VCls papCls, VCls objArrDesc, VInt, VCls objArrDesc, VInt
  , VCls objArrDesc, VRef, VCls objArrDesc, VCls funCls, VInt, VInt, VCls objArrDesc
  ]

-- | @arity@ answers the remaining count clamped at zero:
-- @max(0, fn.arity - captured.length)@. (The track brief writes
-- @min(0, ...)@; taken literally that pins every non-negative
-- remainder to zero, so the clamp is the intended reading.)
papArityOps :: [Op]
papArityOps =
  [ OLoadRef 0, OGetField papCls "fn" funDesc
  , OInvokeVirtual funCls "arity" "()I"
  , OLoadRef 0, OGetField papCls "captured" objArrDesc, OArrayLength
  , OISub, OStoreInt 1
  , OLoadInt 1, OIfGeZ "pos"
  , OConstInt 0, OIReturn
  , OLabel "pos", OLoadInt 1, OIReturn
  ]

-- | @apply@ concatenates @captured ++ args@: under-application grows
-- a new @Pap@, exact application delegates through @Thunk.force@,
-- and over-application chains @force@\/@apply@ while the result is a
-- @Fun@ with arguments left, else throws.
papApplyOps :: [Op]
papApplyOps =
  [ OLoadRef 0, OGetField papCls "captured" objArrDesc, OArrayLength
  , OLoadRef 1, OArrayLength, OIAdd, OStoreInt 2
  , OLoadInt 2, OANewArray objCls, OStoreRef 3
  , OLoadRef 0, OGetField papCls "captured" objArrDesc, OConstInt 0
  , OLoadRef 3, OConstInt 0
  , OLoadRef 0, OGetField papCls "captured" objArrDesc, OArrayLength
  , OInvokeStatic "java/lang/System" "arraycopy" arraycopyDesc
  , OLoadRef 1, OConstInt 0, OLoadRef 3
  , OLoadRef 0, OGetField papCls "captured" objArrDesc, OArrayLength
  , OLoadRef 1, OArrayLength
  , OInvokeStatic "java/lang/System" "arraycopy" arraycopyDesc
  , OLoadRef 0, OGetField papCls "fn" funDesc
  , OInvokeVirtual funCls "arity" "()I", OStoreInt 4
  , OLoadRef 3, OArrayLength, OLoadInt 4, OIfIcmp CGe "notUnder"
  , ONew papCls, ODup, OLoadRef 0, OGetField papCls "fn" funDesc, OLoadRef 3
  , OInvokeSpecial papCls "<init>" ("(" ++ funDesc ++ objArrDesc ++ ")V"), OAReturn
  , OLabel "notUnder"
  , OLoadRef 3, OArrayLength, OLoadInt 4, OIfIcmp CNe "over"
  , OLoadRef 0, OGetField papCls "fn" funDesc, OLoadRef 3
  , OInvokeVirtual funCls "apply" ("(" ++ objArrDesc ++ ")" ++ objDesc)
  , OInvokeStatic thunkCls "force" ("(" ++ objDesc ++ ")" ++ objDesc), OAReturn
  , OLabel "over"
  , OLoadInt 4, OANewArray objCls, OStoreRef 5
  , OLoadRef 3, OConstInt 0, OLoadRef 5, OConstInt 0, OLoadInt 4
  , OInvokeStatic "java/lang/System" "arraycopy" arraycopyDesc
  , OLoadRef 0, OGetField papCls "fn" funDesc, OLoadRef 5
  , OInvokeVirtual funCls "apply" ("(" ++ objArrDesc ++ ")" ++ objDesc)
  , OInvokeStatic thunkCls "force" ("(" ++ objDesc ++ ")" ++ objDesc), OStoreRef 6
  , OLoadRef 3, OArrayLength, OLoadInt 4, OISub, OANewArray objCls, OStoreRef 7
  , OLoadRef 3, OLoadInt 4, OLoadRef 7, OConstInt 0, OLoadRef 7, OArrayLength
  , OInvokeStatic "java/lang/System" "arraycopy" arraycopyDesc
  , OLabel "loop"
  , OLoadRef 7, OArrayLength, OIfNe "more"
  , OLoadRef 6, OAReturn
  , OLabel "more"
  , OLoadRef 6, OInstanceOf funCls, OIfEq "err"
  , OLoadRef 6, OCheckCast funCls, OStoreRef 8
  , OLoadRef 8, OInvokeVirtual funCls "arity" "()I", OStoreInt 9
  , OLoadInt 9, OIfLeZ "err"
  , OLoadInt 9, OLoadRef 7, OArrayLength, OIfIcmp CLe "takeK"
  , OLoadRef 7, OArrayLength, OStoreInt 10, OGoto "haveN"
  , OLabel "takeK", OLoadInt 9, OStoreInt 10
  , OLabel "haveN"
  , OLoadInt 10, OANewArray objCls, OStoreRef 11
  , OLoadRef 7, OConstInt 0, OLoadRef 11, OConstInt 0, OLoadInt 10
  , OInvokeStatic "java/lang/System" "arraycopy" arraycopyDesc
  , OLoadRef 8, OLoadRef 11
  , OInvokeVirtual funCls "apply" ("(" ++ objArrDesc ++ ")" ++ objDesc)
  , OInvokeStatic thunkCls "force" ("(" ++ objDesc ++ ")" ++ objDesc), OStoreRef 6
  , OLoadRef 7, OArrayLength, OLoadInt 10, OISub, OANewArray objCls, OStoreRef 5
  , OLoadRef 7, OLoadInt 10, OLoadRef 5, OConstInt 0, OLoadRef 5, OArrayLength
  , OInvokeStatic "java/lang/System" "arraycopy" arraycopyDesc
  , OLoadRef 5, OStoreRef 7
  , OGoto "loop"
  , OLabel "err"
  , ONew rtExnCls, ODup, OLdcString "over-applied Pap"
  , OInvokeSpecial rtExnCls "<init>" "(Ljava/lang/String;)V"
  , OAthrow
  ]

conFields :: [FieldSpec]
conFields =
  [ ("tag", "I", 0x0001)
  , ("objs", objArrDesc, 0x0001)
  , ("longs", "[J", 0x0001)
  , ("doubles", "[D", 0x0001)
  ]

conCtor :: AsmMethod
conCtor = mkMethod "<init>" ("(I" ++ objArrDesc ++ "[J[D)V") 0x0001 5
  [VRef, VInt, VRef, VRef, VRef]
  [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"
  , OLoadRef 0, OLoadInt 1, OPutField conCls "tag" "I"
  , OLoadRef 0, OLoadRef 2, OPutField conCls "objs" objArrDesc
  , OLoadRef 0, OLoadRef 3, OPutField conCls "longs" "[J"
  , OLoadRef 0, OLoadRef 4, OPutField conCls "doubles" "[D"
  , OReturn
  ]

tuple2Fields, tuple3Fields, tuple4Fields :: [FieldSpec]
tuple2Fields = tupleFields 2
tuple3Fields = tupleFields 3
tuple4Fields = tupleFields 4

tupleFields :: Int -> [FieldSpec]
tupleFields n = [("f" ++ show i, objDesc, 0x0001) | i <- [0 .. n - 1]]

-- | Tuple constructor of @n@ @Object@ parameters.
tupleCtor :: String -> Int -> AsmMethod
tupleCtor cls n = mkMethod "<init>" desc 0x0001 (n + 1) locals ops
  where
    desc = "(" ++ concat (replicate n objDesc) ++ ")V"
    locals = replicate (n + 1) VRef
    ops = [OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"]
      ++ concat
        [ [OLoadRef 0, OLoadRef (i + 1), OPutField cls ("f" ++ show i) objDesc]
        | i <- [0 .. n - 1]
        ]
      ++ [OReturn]

mutFields :: [FieldSpec]
mutFields = [("value", objDesc, 0x0041)]

mutCtor :: AsmMethod
mutCtor = mkMethod "<init>" ("(" ++ objDesc ++ ")V") 0x0001 2 [VRef, VRef]
  [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"
  , OLoadRef 0, OLoadRef 1, OPutField "bridge/rt/MutVar" "value" objDesc
  , OReturn
  ]

byteFields :: [FieldSpec]
byteFields = [("bytes", "[B", 0x0001)]

byteCtor :: AsmMethod
byteCtor = mkMethod "<init>" "([B)V" 0x0001 2 [VRef, VRef]
  [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"
  , OLoadRef 0, OLoadRef 1, OPutField "bridge/rt/ByteArr" "bytes" "[B"
  , OReturn
  ]

hsArrFields :: [FieldSpec]
hsArrFields = [("arr", objArrDesc, 0x0001)]

hsArrCtor :: AsmMethod
hsArrCtor = mkMethod "<init>" ("(" ++ objArrDesc ++ ")V") 0x0001 2 [VRef, VRef]
  [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"
  , OLoadRef 0, OLoadRef 1, OPutField "bridge/rt/HsArr" "arr" objArrDesc
  , OReturn
  ]

hsCellFields :: [FieldSpec]
hsCellFields = [("val", objDesc, 0x0001)]

hsCellCtor :: String -> AsmMethod
hsCellCtor _cls = mkMethod "<init>" "()V" 0x0001 1 [VRef]
  [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"
  , OReturn
  ]

hsWeakFields :: [FieldSpec]
hsWeakFields =
  [ ("key", objDesc, 0x0001)
  , ("val", objDesc, 0x0001)
  , ("fin", objDesc, 0x0001)
  ]

hsWeakCtor :: AsmMethod
hsWeakCtor = mkMethod "<init>" desc 0x0001 4 (replicate 4 VRef) ops
  where
    desc = "(" ++ objDesc ++ objDesc ++ objDesc ++ ")V"
    ops = [OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"]
      ++ concat
        [ [OLoadRef 0, OLoadRef (i + 1), OPutField "bridge/rt/HsWeak" field objDesc]
        | (i, field) <- zip [0 ..] ["key", "val", "fin"]
        ]
      ++ [OReturn]

hsStableFields :: [FieldSpec]
hsStableFields = [("h", "I", 0x0001)]

hsStableCtor :: AsmMethod
hsStableCtor = mkMethod "<init>" "(I)V" 0x0001 2 [VRef, VRef]
  [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"
  , OLoadRef 0, OLoadInt 1, OPutField "bridge/rt/HsStable" "h" "I"
  , OReturn
  ]

hsBigNatFields :: [FieldSpec]
hsBigNatFields = [("digits", "[B", 0x0001)]

hsBigNatCtor :: AsmMethod
hsBigNatCtor = mkMethod "<init>" "([B)V" 0x0001 2 [VRef, VRef]
  [ OLoadRef 0, OInvokeSpecial objCls "<init>" "()V"
  , OLoadRef 0, OLoadRef 1, OPutField "bridge/rt/HsBigNat" "digits" "[B"
  , OReturn
  ]

hsexnFields :: [FieldSpec]
hsexnFields = [("payload", objDesc, 0x0001)]

hsexnMethods :: [AsmMethod]
hsexnMethods =
  [ mkMethod "<init>" ("(" ++ objDesc ++ ")V") 0x0001 2 [VRef, VRef]
      [ OLoadRef 0, OInvokeSpecial rtExnCls "<init>" "()V"
      , OLoadRef 0, OLoadRef 1, OPutField "bridge/rt/HsExn" "payload" objDesc
      , OReturn
      ]
  , mkMethod "fillInStackTrace" "()Ljava/lang/Throwable;" 0x0001 1 [VRef]
      [ OLoadRef 0, OAReturn ]
  ]

-- ---------------------------------------------------------------------------
-- Self check
-- ---------------------------------------------------------------------------

checkClass :: String -> Either String BS.ByteString -> Bool
checkClass name (Right bytes) =
  hasMagic bytes && hasVersion bytes && (not (needsSMT name) || hasSMT bytes)
checkClass _ (Left _) = False

-- | Only the branching classes must carry @StackMapTable@.
needsSMT :: String -> Bool
needsSMT name = name == thunkCls || name == papCls

hasMagic :: BS.ByteString -> Bool
hasMagic bytes = BS.take 4 bytes == BS.pack [0xCA, 0xFE, 0xBA, 0xBE]

hasVersion :: BS.ByteString -> Bool
hasVersion bytes = BS.take 4 (BS.drop 4 bytes) == BS.pack [0, 0, 0, 69]

-- | Needle for the 'StackMapTable' presence check (pure ASCII, so
-- byte comparison is exact).
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'.
smtNeedle :: BS.ByteString
smtNeedle = BS.pack (map (fromIntegral . ord) "StackMapTable")

hasSMT :: BS.ByteString -> Bool
hasSMT = BS.isInfixOf smtNeedle

-- ---------------------------------------------------------------------------
-- Minimal assembler
-- ---------------------------------------------------------------------------

-- | Verification types tracked for @StackMapTable@ frames.
data VType = VInt | VRef | VCls String deriving (Eq, Show)

-- | Raw JVM ops used by the emitter.
data Op
  = OLabel String
  | OGoto String
  | OIfEq String | OIfNe String
  | OIfGeZ String | OIfLeZ String
  | OIfIcmp Cmp String
  | OLoadInt Int | OStoreInt Int
  | OLoadRef Int | OStoreRef Int
  | OConstInt Int
  | OLdcString String
  | OIAdd | OISub
  | ODup | OPop
  | OArrayLength
  | OANewArray String
  | ONewArrayRaw Word8
  | OAALoad | OAAStore
  | OGetField String String String
  | OPutField String String String
  | OGetStatic String String String
  | OPutStatic String String String
  | OInvokeStatic String String String
  | OInvokeVirtual String String String
  | OInvokeSpecial String String String
  | ONew String | OCheckCast String | OInstanceOf String
  | OAthrow
  | OAReturn | OIReturn | OReturn
  deriving (Eq, Show)

data Cmp = CEq | CNe | CLt | CLe | CGe deriving (Eq, Show)

-- | Constant pool entries.
data Cp
  = CpUtf8 String
  | CpClass Int
  | CpString Int
  | CpNameAndType Int Int
  | CpFieldref Int Int
  | CpMethodref Int Int
  deriving (Eq, Ord, Show)

-- | Pool builder: interned entries plus index assignment.
newtype Pool = Pool { unPool :: Map.Map Cp Int } deriving (Show)

emptyPool :: Pool
emptyPool = Pool Map.empty

intern :: Cp -> Pool -> (Int, Pool)
intern entry (Pool mapping) = case Map.lookup entry mapping of
  Just idx -> (idx, Pool mapping)
  Nothing -> let idx = Map.size mapping + 1 in (idx, Pool (Map.insert entry idx mapping))

-- | Assembled method: code ops plus locals and stack depth info.
data AsmMethod = AsmMethod
  { amName :: String
  , amDesc :: String
  , amAccess :: Int
  , amMaxLocals :: Int
  , amLocals :: [VType]
  , amOps :: [Op]
  } deriving (Show)

mkMethod :: String -> String -> Int -> Int -> [VType] -> [Op] -> AsmMethod
mkMethod name desc access maxLocals locals ops =
  AsmMethod name desc access maxLocals locals ops

-- | Abstract method: no code is emitted, only the declaration.
mkAbstract :: String -> String -> Int -> AsmMethod
mkAbstract name desc access = AsmMethod name desc access 0 [] []

-- | Byte writers.
putU2 :: Int -> [Word8]
putU2 n =
  [ fromIntegral ((n `shiftR` 8) .&. 0xFF)
  , fromIntegral (n .&. 0xFF)
  ]

putU4 :: Int -> [Word8]
putU4 n =
  [ fromIntegral ((n `shiftR` 24) .&. 0xFF)
  , fromIntegral ((n `shiftR` 16) .&. 0xFF)
  , fromIntegral ((n `shiftR` 8) .&. 0xFF)
  , fromIntegral (n .&. 0xFF)
  ]

putUtf8Body :: String -> [Word8]
putUtf8Body = concatMap encodeChar
  where
    encodeChar c =
      let n = ord c
      in if n < 0x80 then [fromIntegral n]
        else if n < 0x800
          then [fromIntegral (0xC0 + (n `shiftR` 6)), fromIntegral (0x80 + (n .&. 0x3F))]
          else [ fromIntegral (0xE0 + (n `shiftR` 12))
               , fromIntegral (0x80 + ((n `shiftR` 6) .&. 0x3F))
               , fromIntegral (0x80 + (n .&. 0x3F)) ]

-- | One laid-out chunk: optional label, bytes (branches carry a zero
-- placeholder patched after layout), stack delta, and branch targets.
data Chunk = Chunk
  { chunkLabel :: Maybe String
  , chunkBytes :: [Word8]
  , chunkDelta :: Int
  , chunkTargets :: [String]
  , chunkFalls :: Bool
  } deriving (Show)

-- | Count single-word argument slots in a method descriptor.
descArgCount :: String -> Int
descArgCount desc = countArgs (takeWhile (/= ')') (drop 1 desc)) 0
  where
    countArgs [] acc = acc
    countArgs ('L' : rest) acc = countArgs (drop 1 (dropWhile (/= ';') rest)) (acc + 1)
    countArgs ('[' : rest) acc = countArgs (dropWhile (== '[') rest) acc
    countArgs (_ : rest) acc = countArgs rest (acc + 1)

returnsValue :: String -> Bool
returnsValue desc = case dropWhile (/= ')') desc of
  (')' : 'V' : _) -> False
  _ -> True

encodeOp :: Op -> Pool -> Either String (Chunk, Pool)
encodeOp op pool = case op of
  OLabel name -> Right (Chunk (Just name) [] 0 [] True, pool)
  OGoto target -> Right (Chunk Nothing [0xA7, 0, 0] 0 [target] False, pool)
  OIfEq target -> Right (Chunk Nothing [0x99, 0, 0] (-1) [target] True, pool)
  OIfNe target -> Right (Chunk Nothing [0x9A, 0, 0] (-1) [target] True, pool)
  OIfGeZ target -> Right (Chunk Nothing [0x9C, 0, 0] (-1) [target] True, pool)
  OIfLeZ target -> Right (Chunk Nothing [0x9E, 0, 0] (-1) [target] True, pool)
  OIfIcmp kind target ->
    let opcode = case kind of
          CEq -> 0x9F
          CNe -> 0xA0
          CLt -> 0xA1
          CGe -> 0xA2
          CLe -> 0xA4
    in Right (Chunk Nothing [opcode, 0, 0] (-2) [target] True, pool)
  OLoadInt slot -> do
    bytes <- shortOrWide 0x1A 0x15 slot
    Right (Chunk Nothing bytes 1 [] True, pool)
  OStoreInt slot -> do
    bytes <- shortOrWide 0x3B 0x36 slot
    Right (Chunk Nothing bytes (-1) [] True, pool)
  OLoadRef slot -> do
    bytes <- shortOrWide 0x2A 0x19 slot
    Right (Chunk Nothing bytes 1 [] True, pool)
  OStoreRef slot -> do
    bytes <- shortOrWide 0x4B 0x3A slot
    Right (Chunk Nothing bytes (-1) [] True, pool)
  OConstInt n
    | n == -1 -> Right (Chunk Nothing [0x02] 1 [] True, pool)
    | n >= 0 && n <= 5 -> Right (Chunk Nothing [0x03 + fromIntegral n] 1 [] True, pool)
    | n >= -128 && n <= 127 ->
        Right (Chunk Nothing [0x10, fromIntegral (n `mod` 256)] 1 [] True, pool)
    | otherwise ->
        Right (Chunk Nothing [0x11, fromIntegral ((n `shiftR` 8) .&. 0xFF)
                             , fromIntegral (n .&. 0xFF)] 1 [] True, pool)
  OLdcString text -> do
    let (utfIdx, pool1) = intern (CpUtf8 text) pool
        (strIdx, pool2) = intern (CpString utfIdx) pool1
    if strIdx > 255
      then Left "rts-gen refuses: constant pool index overflow on ldc"
      else Right (Chunk Nothing [0x12, fromIntegral strIdx] 1 [] True, pool2)
  OIAdd -> Right (Chunk Nothing [0x60] (-1) [] True, pool)
  OISub -> Right (Chunk Nothing [0x64] (-1) [] True, pool)
  ODup -> Right (Chunk Nothing [0x59] 1 [] True, pool)
  OPop -> Right (Chunk Nothing [0x57] (-1) [] True, pool)
  OArrayLength -> Right (Chunk Nothing [0xBE] 0 [] True, pool)
  OANewArray cls -> do
    (bytes, pool1) <- classRef 0xBD cls pool
    Right (Chunk Nothing bytes 0 [] True, pool1)
  ONewArrayRaw atype -> Right (Chunk Nothing [0xBC, atype] 0 [] True, pool)
  OAALoad -> Right (Chunk Nothing [0x32] (-1) [] True, pool)
  OAAStore -> Right (Chunk Nothing [0x53] (-3) [] True, pool)
  OGetField owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB4 owner name desc pool
    Right (Chunk Nothing bytes 0 [] True, pool1)
  OPutField owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB5 owner name desc pool
    Right (Chunk Nothing bytes (-2) [] True, pool1)
  OGetStatic owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB2 owner name desc pool
    Right (Chunk Nothing bytes 1 [] True, pool1)
  OPutStatic owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB3 owner name desc pool
    Right (Chunk Nothing bytes (-1) [] True, pool1)
  OInvokeStatic owner name desc -> do
    (bytes, pool1) <- methodRef 0xB8 owner name desc pool
    let delta = (if returnsValue desc then 1 else 0) - descArgCount desc
    Right (Chunk Nothing bytes delta [] True, pool1)
  OInvokeVirtual owner name desc -> do
    (bytes, pool1) <- methodRef 0xB6 owner name desc pool
    let delta = (if returnsValue desc then 1 else 0) - descArgCount desc - 1
    Right (Chunk Nothing bytes delta [] True, pool1)
  OInvokeSpecial owner name desc -> do
    (bytes, pool1) <- methodRef 0xB7 owner name desc pool
    let delta = (if returnsValue desc then 1 else 0) - descArgCount desc - 1
    Right (Chunk Nothing bytes delta [] True, pool1)
  ONew cls -> do
    (bytes, pool1) <- classRef 0xBB cls pool
    Right (Chunk Nothing bytes 1 [] True, pool1)
  OCheckCast cls -> do
    (bytes, pool1) <- classRef 0xC0 cls pool
    Right (Chunk Nothing bytes 0 [] True, pool1)
  OInstanceOf cls -> do
    (bytes, pool1) <- classRef 0xC1 cls pool
    Right (Chunk Nothing bytes 0 [] True, pool1)
  OAthrow -> Right (Chunk Nothing [0xBF] (-1) [] False, pool)
  OAReturn -> Right (Chunk Nothing [0xB0] (-1) [] False, pool)
  OIReturn -> Right (Chunk Nothing [0xAC] (-1) [] False, pool)
  OReturn -> Right (Chunk Nothing [0xB1] 0 [] False, pool)
  where
    -- Total slot encoding: oversized slots fail closed with 'Left'
    -- (INV-QUAL-004: no 'error' bottoms). Reachable slots encode exactly
    -- as before (slots 0-3 short, the rest wide).
    shortOrWide :: Int -> Word8 -> Int -> Either String [Word8]
    shortOrWide _ _ slot | slot > 255 =
      Left "rts-gen refuses: local slot overflow"
    shortOrWide base _ slot | slot < 4 = Right [fromIntegral (base + slot)]
    shortOrWide _ wide slot = Right [wide, fromIntegral slot]

-- | Intern @(owner, name, descriptor)@ and encode a field access.
fieldRef :: Word8 -> String -> String -> String -> Pool -> Either String ([Word8], Pool)
fieldRef opcode owner name desc pool =
  let (oIdx, p1) = intern (CpUtf8 owner) pool
      (nIdx, p2) = intern (CpUtf8 name) p1
      (dIdx, p3) = intern (CpUtf8 desc) p2
      (cIdx, p4) = intern (CpClass oIdx) p3
      (tIdx, p5) = intern (CpNameAndType nIdx dIdx) p4
      (rIdx, p6) = intern (CpFieldref cIdx tIdx) p5
  in Right (opcode : putU2 rIdx, p6)

-- | Intern @(owner, name, descriptor)@ and encode a method invocation.
methodRef :: Word8 -> String -> String -> String -> Pool -> Either String ([Word8], Pool)
methodRef opcode owner name desc pool =
  let (oIdx, p1) = intern (CpUtf8 owner) pool
      (nIdx, p2) = intern (CpUtf8 name) p1
      (dIdx, p3) = intern (CpUtf8 desc) p2
      (cIdx, p4) = intern (CpClass oIdx) p3
      (tIdx, p5) = intern (CpNameAndType nIdx dIdx) p4
      (rIdx, p6) = intern (CpMethodref cIdx tIdx) p5
  in Right (opcode : putU2 rIdx, p6)

-- | Intern a class name and encode a single-operand type instruction.
classRef :: Word8 -> String -> Pool -> Either String ([Word8], Pool)
classRef opcode cls pool =
  let (oIdx, p1) = intern (CpUtf8 cls) pool
      (cIdx, p2) = intern (CpClass oIdx) p1
  in Right (opcode : putU2 cIdx, p2)

-- ---------------------------------------------------------------------------
-- Layout, StackMapTable, and class emission
-- ---------------------------------------------------------------------------

-- | Static type effect of one op: values popped and pushed.
opEffect :: Op -> (Int, [VType])
opEffect op = case op of
  OLabel _ -> (0, [])
  OGoto _ -> (0, [])
  OIfEq _ -> (1, [])
  OIfNe _ -> (1, [])
  OIfGeZ _ -> (1, [])
  OIfLeZ _ -> (1, [])
  OIfIcmp _ _ -> (2, [])
  OLoadInt _ -> (0, [VInt])
  OStoreInt _ -> (1, [])
  OLoadRef _ -> (0, [VRef])
  OStoreRef _ -> (1, [])
  OConstInt _ -> (0, [VInt])
  OLdcString _ -> (0, [VRef])
  OIAdd -> (2, [VInt])
  OISub -> (2, [VInt])
  ODup -> (1, [])
  OPop -> (1, [])
  OArrayLength -> (1, [VInt])
  OANewArray _ -> (1, [VRef])
  ONewArrayRaw _ -> (1, [VRef])
  OAALoad -> (2, [VRef])
  OAAStore -> (3, [])
  OGetField _ _ desc -> (1, fieldType desc)
  OPutField _ _ _ -> (2, [])
  OGetStatic _ _ desc -> (0, fieldType desc)
  OPutStatic _ _ _ -> (1, [])
  OInvokeStatic _ _ desc -> (descArgCount desc, retType desc)
  OInvokeVirtual _ _ desc -> (1 + descArgCount desc, retType desc)
  OInvokeSpecial _ _ desc -> (1 + descArgCount desc, retType desc)
  ONew _ -> (0, [VRef])
  OCheckCast _ -> (1, [VRef])
  OInstanceOf _ -> (1, [VInt])
  OAthrow -> (1, [])
  OAReturn -> (1, [])
  OIReturn -> (1, [])
  OReturn -> (0, [])
  where
    fieldType "I" = [VInt]
    fieldType _ = [VRef]
    retType desc = case dropWhile (/= ')') desc of
      (')' : 'V' : _) -> []
      (')' : 'I' : _) -> [VInt]
      _ -> [VRef]

-- | Apply one op to the type stack.
applyOp :: Op -> [VType] -> Either String [VType]
applyOp ODup stack = case stack of
  (a : rest) -> Right (a : a : rest)
  _ -> Left "rts-gen: stack underflow on dup"
applyOp op stack =
  let (popped, pushed) = opEffect op
  in if length stack < popped
    then Left "rts-gen: stack underflow"
    else Right (pushed ++ drop popped stack)

-- | Lay out chunks, resolve branches, infer max stack, and collect
-- jump-target frames.
layoutMethod :: [(Op, Chunk)] -> Map.Map Int VType -> Map.Map Int VType -> Either String ([Word8], Int, [(Int, [(Int, VType)], [VType])])
layoutMethod opChunks entryLive declLocals = do
  let chunks = map snd opChunks
      offsets = scanl (+) 0 (map (length . chunkBytes) chunks)
      labelOff = Map.fromList
        [(name, off) | (off, chunk) <- zip offsets chunks, Just name <- [chunkLabel chunk]]
      -- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': jump
      -- targets are tested against one shared 'Set' (was @elem@
      -- over the rebuilt list at every label).
      targetSet = Set.fromList [t | chunk <- chunks, t <- chunkTargets chunk]
  (code, maxDepth, frames) <- go labelOff targetSet offsets opChunks True [] entryLive 0 Map.empty
  let ordered = [(off, Map.toList live, stack) | (name, (live, stack)) <- Map.toList frames
                                               , Just off <- [Map.lookup name labelOff]]
  Right (code, maxDepth, ordered)
  where
    go _ _ _ [] _ _ _ maxDepth known = Right ([], maxDepth, known)
    go labelOff targetSet (off : rest) ((op, chunk) : more) reachable curStack curLive maxDepth known = do
      (cur1, live1, known0) <- labelMerge targetSet known (chunkLabel chunk) reachable curStack curLive
      after <- applyOp op cur1
      let assigned = markAssigned op live1
          maxDepth1 = max maxDepth (length after)
      known1 <- mergeTargets (chunkTargets chunk) after assigned known0
      patched <- patchChunk labelOff off chunk
      if chunkFalls chunk
        then do
          (rest_, md, k) <- go labelOff targetSet rest more True after assigned maxDepth1 known1
          Right (patched ++ rest_, md, k)
        else do
          case more of
            ((_, next) : _) -> case chunkLabel next of
              Just _ -> Right ()
              Nothing -> Left "rts-gen: unreachable code after non-falling chunk"
            [] -> Right ()
          (rest_, md, k) <- go labelOff targetSet rest more False [] Map.empty maxDepth1 known1
          Right (patched ++ rest_, md, k)
    go _ _ _ _ _ _ _ _ _ = Left "rts-gen: layout overrun"
    markAssigned (OStoreInt slot) live = Map.insert slot VInt live
    markAssigned (OStoreRef slot) live = Map.insert slot (Map.findWithDefault VRef slot declLocals) live
    markAssigned _ live = live
    narrow old new = Map.intersection old new
    labelMerge _ known Nothing reachable curStack curLive
      | reachable = Right (curStack, curLive, known)
      | otherwise = Left "rts-gen: unreachable non-target code"
    labelMerge targetSet known (Just name) reachable curStack curLive
      | Set.member name targetSet = case Map.lookup name known of
          Just (wantLive, want)
            | reachable ->
                if want == curStack
                then let live = narrow wantLive curLive
                      in Right (curStack, live, Map.insert name (live, curStack) known)
                else Left ("rts-gen: inconsistent merge at " ++ name)
            | otherwise -> Right (want, wantLive, known)
          Nothing
            | reachable -> Right (curStack, curLive, Map.insert name (curLive, curStack) known)
            | otherwise -> Left ("rts-gen: unreachable label " ++ name)
      | reachable = Right (curStack, curLive, known)
      | otherwise = Left "rts-gen: unreachable non-target label"
    mergeTargets [] _ _ known = Right known
    mergeTargets (t : ts) stack live known = case Map.lookup t known of
      Nothing -> mergeTargets ts stack live (Map.insert t (live, stack) known)
      Just (wantLive, want)
        | want == stack -> mergeTargets ts stack live (Map.insert t (narrow wantLive live, stack) known)
        | otherwise -> Left ("rts-gen: inconsistent branch merge at " ++ t)
    patchChunk _ _ chunk | null (chunkTargets chunk) = Right (chunkBytes chunk)
    patchChunk labelOff off chunk = case chunkTargets chunk of
      (target : _) -> case Map.lookup target labelOff of
        Nothing -> Left ("rts-gen: unknown label " ++ target)
        Just targetOff ->
          let delta = targetOff - off
          in if delta < -32768 || delta > 32767
            then Left ("rts-gen: branch out of range to " ++ target)
            else Right (take (length (chunkBytes chunk) - 2) (chunkBytes chunk)
              ++ [fromIntegral ((delta `shiftR` 8) .&. 0xFF), fromIntegral (delta .&. 0xFF)])
      [] -> Right (chunkBytes chunk)

-- | Encode one op stream: pool interning plus layout\/frames.
encodeOps :: [Op] -> Pool -> Either String ([(Op, Chunk)], Pool)
encodeOps [] pool = Right ([], pool)
encodeOps (op : ops) pool = do
  (chunk, pool1) <- encodeOp op pool
  (rest, pool2) <- encodeOps ops pool1
  Right ((op, chunk) : rest, pool2)

-- | Assemble one method: abstract methods carry no @Code@ attribute,
-- concrete ones carry max stack, max locals, code, and a
-- @StackMapTable@ of @full_frame@ entries when they branch.
assembleMethod :: AsmMethod -> Pool -> Either String ([Word8], Pool)
assembleMethod method pool = do
  let (nameIdx, pool0) = intern (CpUtf8 (amName method)) pool
      (descIdx, pool1) = intern (CpUtf8 (amDesc method)) pool0
  if amAccess method .&. 0x0400 /= 0
    then Right (putU2 (amAccess method)
      ++ putU2 nameIdx ++ putU2 descIdx
      ++ putU2 0, pool1)
    else do
      (opChunks, pool2) <- encodeOps (amOps method) pool1
      let isStatic = amAccess method .&. 0x0008 /= 0
          nEntry = descArgCount (amDesc method) + if isStatic then 0 else 1
          declLocals = Map.fromList (zip [0 ..] (amLocals method))
          entryLive = Map.fromList (zip [0 ..] (take nEntry (amLocals method)))
      (code, maxStack, frames) <- layoutMethod opChunks entryLive declLocals
      let (codeIdx, pool3) = intern (CpUtf8 "Code") pool2
          (smtIdx, pool4) = intern (CpUtf8 "StackMapTable") pool3
          (objIdx, pool5) = intern (CpUtf8 objCls) pool4
          (objClsIdx, pool6) = intern (CpClass objIdx) pool5
      (frameBytes, pool7) <- encodeFrames objClsIdx frames pool6
      let localsCount = amMaxLocals method
          attrBody = putU2 maxStack ++ putU2 localsCount
            ++ putU4 (length code) ++ code
            ++ putU2 0
            ++ putU2 (if null frames then 0 else 1)
            ++ (if null frames then []
                else putU2 smtIdx ++ putU4 (length frameBytes) ++ frameBytes)
      Right (putU2 (amAccess method)
        ++ putU2 nameIdx ++ putU2 descIdx
        ++ putU2 1
        ++ putU2 codeIdx ++ putU4 (length attrBody) ++ attrBody, pool7)

-- | Encode @full_frame@ entries sorted by offset.
encodeFrames :: Int -> [(Int, [(Int, VType)], [VType])] -> Pool -> Either String ([Word8], Pool)
encodeFrames _ [] pool = Right ([], pool)
encodeFrames objClsIdx frames pool0 = do
  (entries, pool1) <- encodeEach (sortOn (\(off, _, _) -> off) frames) (-1) pool0
  Right (putU2 (length frames) ++ entries, pool1)
  where
    encodeEach [] _ p = Right ([], p)
    encodeEach ((off, live, stack) : rest) prev p0 = do
      let delta = off - prev - 1
      if delta < 0 || delta > 65535
        then Left "rts-gen: frame offset out of range"
        else do
          let topSlot = maxSlot (map fst live)
          (localEncs, p1) <- encodeList [lookup slot live | slot <- [0 .. topSlot]] p0
          (stackEncs, p2) <- encodeList (map Just stack) p1
          (tailBytes, p3) <- encodeEach rest off p2
          Right ([0xFF] ++ putU2 delta
            ++ putU2 (topSlot + 1)
            ++ localEncs
            ++ putU2 (length stack)
            ++ stackEncs ++ tailBytes, p3)
    encodeList [] p = Right ([], p)
    encodeList (Nothing : rest) p0 = do
      (more, p1) <- encodeList rest p0
      Right ([0x00] ++ more, p1)
    encodeList (Just vt : rest) p0 = do
      let (enc, p1) = encodeVType vt p0
      (more, p2) <- encodeList rest p1
      Right (enc ++ more, p2)
    -- Total strict maximum over slot numbers: -1 on the empty live
    -- set, else the greatest slot (INV-QUAL-004: total strict
    -- explicit recursion replaces the partial 'maximum'; identical
    -- values on every input, accumulator forced at every step).
    maxSlot :: [Int] -> Int
    maxSlot = go (-1)
      where
        go acc [] = acc
        go acc (s : rest) = let acc' = max acc s in acc' `seq` go acc' rest
    encodeVType VInt p = ([0x01], p)
    encodeVType VRef p = ([0x07] ++ putU2 objClsIdx, p)
    encodeVType (VCls cls) p =
      let (uIdx, p1) = intern (CpUtf8 cls) p
          (cIdx, p2) = intern (CpClass uIdx) p1
      in ([0x07] ++ putU2 cIdx, p2)

-- | Emit one constant pool entry body (without tag).
encodeCp :: Cp -> [Word8]
encodeCp entry = case entry of
  CpUtf8 text -> putU2 (length (putUtf8Body text)) ++ putUtf8Body text
  CpClass idx -> putU2 idx
  CpString idx -> putU2 idx
  CpNameAndType name desc -> putU2 name ++ putU2 desc
  CpFieldref cls nat -> putU2 cls ++ putU2 nat
  CpMethodref cls nat -> putU2 cls ++ putU2 nat

cpTag :: Cp -> Word8
cpTag entry = case entry of
  CpUtf8 _ -> 1
  CpClass _ -> 7
  CpString _ -> 8
  CpNameAndType _ _ -> 12
  CpFieldref _ _ -> 9
  CpMethodref _ _ -> 10

-- | Serialize the pool: entries in index order.
encodePool :: Pool -> [Word8]
encodePool (Pool mapping) =
  putU2 (Map.size mapping + 1) ++ concatMap encodeIdx [1 .. Map.size mapping]
  where
    inverted = Map.fromList [(idx, entry) | (entry, idx) <- Map.toList mapping]
    encodeIdx idx = case Map.lookup idx inverted of
      Just entry -> [cpTag entry] ++ encodeCp entry
      Nothing -> []

-- | Assemble a complete @ClassFile v69@.
assembleClass :: String -> String -> Int -> [FieldSpec] -> [AsmMethod] -> Either String BS.ByteString
assembleClass clsName superName access fields methods = do
  let pool0 = emptyPool
  let (thisIdx, pool1) = intern (CpUtf8 clsName) pool0
      (thisCls, pool2) = intern (CpClass thisIdx) pool1
      (superIdx, pool3) = intern (CpUtf8 superName) pool2
      (superCls, pool4) = intern (CpClass superIdx) pool3
  (methodBytes, pool5) <- emitMethods methods pool4
  (fieldBytes, pool6) <- emitFields fields pool5
  let bytes =
        [0xCA, 0xFE, 0xBA, 0xBE]
        ++ putU2 0 ++ putU2 69
        ++ encodePool pool6
        ++ putU2 access ++ putU2 thisCls ++ putU2 superCls
        ++ putU2 0
        ++ putU2 (length fields) ++ fieldBytes
        ++ putU2 (length methods) ++ methodBytes
        ++ putU2 0
  Right (BS.pack bytes)

-- | Emit method infos.
emitMethods :: [AsmMethod] -> Pool -> Either String ([Word8], Pool)
emitMethods [] pool = Right ([], pool)
emitMethods (method : rest) pool = do
  (bytes, pool1) <- assembleMethod method pool
  (mTail, pool2) <- emitMethods rest pool1
  Right (bytes ++ mTail, pool2)

-- | Emit field infos with per-field access flags.
emitFields :: [FieldSpec] -> Pool -> Either String ([Word8], Pool)
emitFields [] pool = Right ([], pool)
emitFields ((name, desc, flags) : rest) pool = do
  let (nIdx, pool1) = intern (CpUtf8 name) pool
      (dIdx, pool2) = intern (CpUtf8 desc) pool1
      bytes = putU2 flags ++ putU2 nIdx ++ putU2 dIdx ++ putU2 0
  (fTail, pool3) <- emitFields rest pool2
  Right (bytes ++ fTail, pool3)
