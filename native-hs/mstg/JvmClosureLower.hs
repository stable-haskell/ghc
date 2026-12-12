-- SPDX-License-Identifier: Apache-2.0
-- | Closure allocation strategy for the JVM backend bridge.
--
-- Arity-@n > 0@ closures lower to a static worker method on the owning
-- module class plus a @bridge\/rt\/Fun@ subclass carrying one field
-- per captured free variable; arity-@0@ updatable and single-entry
-- closures lower to @bridge\/rt\/Thunk@ subclasses with the same
-- capture discipline. Partial applications allocate @bridge\/rt\/Pap@
-- nodes over a 'Fun' value and a boxed argument array.
module JvmClosureLower
  ( ClosureKind (..)
  , classifyClosure
  , escapeBase
  , workerMethodName
  , funClassFor
  , thunkClassFor
  , closureFieldNames
  , funApplyDesc
  , thunkComputeDesc
  , thunkForceDesc
  , papClassName
  , papCtorDesc
  , MutablePlan (..)
  , mutablePlanFor
  , sequentialMutablePrimops
  , mutVarClassName
  , mVarClassName
  , byteArrClassName
  , mutVarFieldName
  , mVarFieldName
  , byteArrFieldName
  , shardClassFor
  , ownerOfShardClass
  , funClassName
  , maxJvmMethodParams
  , cafSlotFieldName
  , cafSlotAccess
  , forceCafName
  , forceCafDesc
  , forceCafAccess
  , forceCafScalarName
  , cafLoopMessage
  , PapPlan (..)
  , papPlanFor
  , checkPapArgs
  , checkFunDescriptor
  , checkNullaryWorkerDesc
  , cyclicTupleCarrier
  , WorkerCallPlan (..)
  , workerCallPlan
  , TailCallPlan (..)
  , tailCallPlan
  , tailBouncePrimop
  , SelfCall (..)
  , isSelfCall
  , bigNatWordPrimops
  , isBigNatWordPrimop
  , pinnedByteArrayPrimops
  , isPinnedByteArrayPrimop
  , addrCopyByteArrayPrimops
  , isAddrCopyByteArrayPrimop
  , maxU2Value
  , checkU2Limit
  , checkUtf8Limit
  , mutf8ByteLength
  , checkCpLimit
  , checkLocalSlot
  , checkFrameDelta
  , localSlotSize
  , maxDescriptorParams
  , checkClosureArity
  , checkMethodDescriptor
  , checkFieldDescriptor
  , checkClassBinaryName
  , checkUnqualifiedName
  , checkFieldAccess
  , checkMethodAccess
  ) where

import Data.Bits (complement, (.&.))
import Data.Char (isDigit, ord)
import MstgTotal (hexDigitChar)

-- | Closure flavour selected by arity and update flag.
data ClosureKind = FunClosure | ThunkClosure deriving (Eq, Show)

-- | Classify a closure right-hand side: positive arity is a 'Fun',
-- nullary (updatable or single-entry) is a 'Thunk'.
classifyClosure :: Int -> String -> ClosureKind
classifyClosure arity _update
  | arity > 0 = FunClosure
  | otherwise = ThunkClosure

-- | Escape one binding base for classfile emission (method names
-- and class-name segments). Real GHC binders carry @/@, @\\@, @.@,
-- @;@, @[@, @<@, @>@, @=@ and operator punctuation (see
-- @GHC.Internal.Real.@'s @/@ or the @.@-qualified dictionary
-- selectors), which are illegal in JVM method names (JVMS @4.2.2@)
-- and in JAR entry segments. Collapsing them (e.g. every operator
-- to @_@) collides distinct binders, so this is an injective
-- Z-encoding emitting only @[A-Za-z0-9_$]@: @z@\/@Z@ escape first,
-- then one fixed code per illegal character, then a hex fallback for
-- anything else. Distinct binders never share an emitted name, and
-- no output character can violate JVMS @4.2.2@ (@.@, @;@, @[@,
-- @/@, @<@, @>@ are all gone; @/@ survives only as the package
-- separator the caller supplies). 'MstgToJvmClass.sanitize' is the
-- same mapping for module\/constructor\/external segments.
escapeBase :: String -> String
escapeBase base = encAll base ""
  where
    -- Right-nested 'ShowS' composition: the old 'concatMap enc'
    -- re-copied the growing prefix per input character (quadratic in
    -- the binder length); this allocates the mangled name once with
    -- an identical mapping.
    encAll = foldr (\c rest -> enc c . rest) id
    enc 'z' = showString "zz"
    enc 'Z' = showString "ZZ"
    enc '<' = showString "zl"
    enc '>' = showString "zg"
    enc '=' = showString "ze"
    enc '+' = showString "zp"
    enc '-' = showString "zm"
    enc '*' = showString "zt"
    enc '/' = showString "zs"
    enc '.' = showString "zd"
    enc ';' = showString "zsc"
    enc '[' = showString "zlb"
    enc ']' = showString "zrb"
    enc '#' = showString "zh"
    enc c
      | isSafe c = showChar c
      | otherwise = showString "z" . showString (hexOf (ord c)) . showString "U"
    isSafe c =
      (c >= 'a' && c <= 'y')
        || (c >= 'A' && c <= 'Y')
        || (c >= '0' && c <= '9')
        || c == '_' || c == '$'
    hexOf n
      | n == 0 = "0"
      | otherwise = reverse (hexDigits n)
    hexDigits 0 = ""
    hexDigits n =
      let (q, r) = n `divMod` 16
       in -- See Note [Total indexing over guarded lists] in MstgTotal:
          -- 'divMod' 16 keeps 'r' in 0..15; the fallback is unreachable.
          case hexDigitChar r of
            Just c -> c : hexDigits q
            Nothing -> '?' : hexDigits q

-- | Spelling of one closure unique: non-negative counts ride their
-- decimal digits (the historical shape, unchanged for every valid
-- program); a negative count is a corrupt shape with no JVMS-legal
-- decimal spelling ('-' may ride a JVM name, but the old emission
-- @f$w-1@ encoded the sign where every consumer expects digits), so
-- it spells @neg<digits>@ through 'Integer' (negating 'minBound' in
-- 'Int' would wrap back to a negative and reintroduce the sign).
-- The @neg@ prefix cannot collide with a non-negative spelling,
-- whose first character is always a digit.
uniqSuffix :: Int -> String
uniqSuffix uniq
  | uniq >= 0 = show uniq
  | otherwise = "neg" ++ show (negate (toInteger uniq))

-- | Static worker method name for a local closure binding.
workerMethodName :: String -> Int -> String
workerMethodName base uniq = escapeBase base ++ "$w" ++ uniqSuffix uniq

-- | Binary name of the @Fun@ subclass for a closure. 'Nothing' selects
-- the top-level shape (@Owner\/base$Fun@); 'Just' numbers apart local
-- closures sharing a binder base name.
funClassFor :: String -> String -> Maybe Int -> String
funClassFor owner base uniq =
  owner ++ "/" ++ escapeBase base ++ "$Fun" ++ maybe "" uniqSuffix uniq

-- | Binary name of the @Thunk@ subclass for a nullary closure.
thunkClassFor :: String -> String -> Maybe Int -> String
thunkClassFor owner base uniq =
  owner ++ "/" ++ escapeBase base ++ "$Thunk" ++ maybe "" uniqSuffix uniq

-- | Capture field names: @c0 .. c(n-1)@ in capture order. A
-- non-positive count has no captures (the refusal gate for a
-- corrupt count is 'checkClosureArity' at the lowering site).
closureFieldNames :: Int -> [String]
closureFieldNames n
  | n <= 0 = []
  | otherwise = ["c" ++ show i | i <- [0 .. n - 1]]

-- | @Fun.apply@ descriptor from the runtime contract.
funApplyDesc :: String
funApplyDesc = "([Ljava/lang/Object;)Ljava/lang/Object;"

-- | @Thunk.compute@ descriptor from the runtime contract.
thunkComputeDesc :: String
thunkComputeDesc = "()Ljava/lang/Object;"

-- | @Thunk.force@ descriptor from the runtime contract.
thunkForceDesc :: String
thunkForceDesc = "(Ljava/lang/Object;)Ljava/lang/Object;"

-- | Binary name of the partial-application node.
papClassName :: String
papClassName = "bridge/rt/Pap"

-- | @Pap@ constructor descriptor from the runtime contract.
papCtorDesc :: String
papCtorDesc = "(Lbridge/rt/Fun;[Ljava/lang/Object;)V"

-- | Mutable-cell primops with exact sequential MSTG rewrites over the
-- already-lowered cell operations (see Note [W275 Sequential Mutable
-- Primop Lowering] in InTreeMstgPipeline): each plan names the rewrite
-- the pipeline applies before JVM emission, so sequential
-- @IORef@\/@MVar@ programs link in-process instead of refusing at the
-- boot linker. Concurrency primops with no sequential reading
-- (@fork#@, @casMutVar#@) are deliberately absent and stay refused.
data MutablePlan
  = PlanIsEmptyMVar
  | PlanTryPutMVar
  | PlanTryReadMVar
  | PlanTryTakeMVar
  | PlanAtomicModify2
  | PlanAtomicModify_
  | PlanAtomicSwap
  deriving (Eq, Show)

-- | Sequential rewrite plan for one primop name, if it has one.
mutablePlanFor :: String -> Maybe MutablePlan
mutablePlanFor "isEmptyMVar#" = Just PlanIsEmptyMVar
mutablePlanFor "tryPutMVar#" = Just PlanTryPutMVar
mutablePlanFor "tryReadMVar#" = Just PlanTryReadMVar
mutablePlanFor "tryTakeMVar#" = Just PlanTryTakeMVar
mutablePlanFor "atomicModifyMutVar2#" = Just PlanAtomicModify2
mutablePlanFor "atomicModifyMutVar_#" = Just PlanAtomicModify_
mutablePlanFor "atomicSwapMutVar#" = Just PlanAtomicSwap
mutablePlanFor _ = Nothing

-- | Every primop name 'mutablePlanFor' rewrites, in plan order.
sequentialMutablePrimops :: [String]
sequentialMutablePrimops =
  [ "isEmptyMVar#", "tryPutMVar#", "tryReadMVar#", "tryTakeMVar#"
  , "atomicModifyMutVar2#", "atomicModifyMutVar_#", "atomicSwapMutVar#"
  ]

-- | Runtime carrier classes of the mutable primop lane (contract with
-- the pure RTS generator: volatile @MutVar@ cell, @HsMVar@ cell, and
-- the @ByteArr@ byte carrier).
mutVarClassName :: String
mutVarClassName = "bridge/rt/MutVar"

mVarClassName :: String
mVarClassName = "bridge/rt/HsMVar"

byteArrClassName :: String
byteArrClassName = "bridge/rt/ByteArr"

-- | Payload field of the @MutVar@ carrier.
mutVarFieldName :: String
mutVarFieldName = "value"

-- | Payload field of the @HsMVar@ carrier (null when empty).
mVarFieldName :: String
mVarFieldName = "val"

-- | Payload field of the @ByteArr@ carrier.
byteArrFieldName :: String
byteArrFieldName = "bytes"

-- | Owning class of one binding shard: the module class itself for
-- shard @0@, an overflow chunk (@<cls>$C<n>@) after that. Mirrors the
-- chunk naming the JVM emitter packs oversized modules into, so
-- cross-shard direct calls name their owner class deterministically.
shardClassFor :: String -> Int -> String
shardClassFor cls shard
  | shard <= 0 = cls
  | otherwise = cls ++ "$C" ++ show shard

-- | Module class owning a shard class: strips a trailing @$C<digits>@
-- chunk suffix; a class without one is its own owner.
ownerOfShardClass :: String -> String
ownerOfShardClass cls =
  let rev = reverse cls
      digs = takeWhile isDigit rev
      owner = reverse (drop (length digs + 2) rev)
  in case drop (length digs) rev of
    ('C' : '$' : _)
      -- A bare @$C<digits>@ has no owner class: stripping it yielded
      -- the empty string, which downstream named as a class of its
      -- own in cross-shard calls. The input itself is the only
      -- owner it can honestly name, so it rides unchanged.
      | not (null digs) && not (null owner) -> owner
    _ -> cls

-- | Binary name of the @Fun@ base class: the cast target for a
-- closure slot loaded into a @Pap@ (after a branch join the slot's
-- frame type is @Object@, which does not verify as a @Fun@ argument).
funClassName :: String
funClassName = "bridge/rt/Fun"

-- | JVM method parameter word budget; wider constructors use the
-- back-patching creator instead of a mega-arity @\<init\>@.
maxJvmMethodParams :: Int
maxJvmMethodParams = 255

-- | Shared-CAF singleton slot on each top-thunk subclass. The slot
-- is owned lazily by the synchronized 'forceCafName' helper (see
-- Note [RTS-Owned CAF Slots and No Clinit] in MstgToJvmClass), never
-- by a @<clinit>@: a failed installation leaves the slot null and
-- the class usable, so the next forcing retries (INV-RTS-003).
cafSlotFieldName :: String
cafSlotFieldName = "caf$inst"

-- | @caf$inst@ access flags: @public static volatile@ (@0x0009@ is
-- public static; @0x0040@ volatile gives safe publication to any
-- unsynchronized reader).
cafSlotAccess :: Int
cafSlotAccess = 0x0049

-- | Name of the lazy CAF forcing helper on each top-thunk subclass.
forceCafName :: String
forceCafName = "forceCaf"

-- | 'forceCafName' descriptor.
forceCafDesc :: String
forceCafDesc = "()Ljava/lang/Object;"

-- | 'forceCafName' access flags: @public static synchronized@
-- (@0x0001|0x0008|0x0020@). The class monitor makes slot
-- installation exactly-once without @<clinit>@; monitors are
-- reentrant, so a cyclic CAF forcing itself (state 1) re-enters on
-- the same thread and observes its own blackhole.
forceCafAccess :: Int
forceCafAccess = 0x0029

-- | Name of the scalar CAF forcing helper on each top-thunk
-- subclass. Identical installation to 'forceCafName', but a
-- blackhole (state 1) observation throws the 'cafLoopMessage'
-- @HsExn@ instead of returning the in-flight thunk placeholder:
-- scalar loads unbox the result immediately, so returning the
-- placeholder could only surface as a @ClassCastException@ to
-- @Number@ at the unbox site, never as a usable value (a cyclic
-- scalar CAF is a @<<loop>>@ in GHC semantics). Reference loads
-- keep 'forceCafName' so constructor cycles (@ones = 1:ones@)
-- still thread the placeholder through data fields.
forceCafScalarName :: String
forceCafScalarName = "forceCafScalar"

-- | Blackhole message carried by the scalar CAF loop @HsExn@.
cafLoopMessage :: String
cafLoopMessage = "<<loop>>"

-- | Application plan for @supplied@ arguments against a worker of
-- @arity@: saturated calls delegate straight to the worker,
-- under-applications allocate a 'Pap' node over the 'Fun' value,
-- and over-applications chain through 'Pap.apply' (which slices
-- the saturated head, applies it, and applies the remainder to
-- the result). Generated @Fun.apply@ methods plan by the same
-- table: the old apply body unboxed @args[0..arity-1]@
-- unconditionally, so a value-position local closure applied
-- under-arity crashed with @ArrayIndexOutOfBoundsException@ and
-- an over-arity application silently dropped its extra arguments.
data PapPlan = SaturatedDirect | UnderApplied | OverApplied
  deriving (Eq, Show)

-- | Plan for @supplied@ arguments against a worker of @arity@
-- (both non-negative counts from @length@ of argument lists).
papPlanFor :: Int -> Int -> PapPlan
papPlanFor arity supplied
  | arity < 0 || supplied < 0 = UnderApplied
  | supplied == arity = SaturatedDirect
  | supplied < arity = UnderApplied
  | otherwise = OverApplied

-- Note [Fail-closed PAP frame shapes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'papPlanFor' is a total classifier, but a negative count has no
-- reading: @papPlanFor (-1) 0@ reported 'OverApplied' and a
-- negative supplied count reported 'UnderApplied', so a corrupt
-- arity record (or a hand-built call site passing one) planned a
-- saturated worker as an over-application chain whose frame
-- indices (argument slots @0..arity-1@) were nonsense. The
-- multi-argument PAP, local-application, and external-application
-- sites in 'MstgToJvmClass' now route through 'checkPapArgs',
-- which refuses negative counts at the lowering boundary and
-- otherwise returns exactly the 'papPlanFor' verdict, so every
-- valid program plans identically and every corrupt shape fails
-- closed where it is diagnosable. The same discipline guards the
-- two generated-frame boundaries below: 'checkFunDescriptor'
-- refuses a worker descriptor whose parameter prefix does not
-- match the capture fields (the old @drop captures@ in
-- 'MstgToJvmClass.emitFunClass' silently yielded a zero-arity
-- @apply@ frame for a short descriptor), and
-- 'checkNullaryWorkerDesc' refuses a non-nullary worker descriptor
-- for a top-thunk @compute@ that invokes it with no arguments.
-- See Note [Fail-closed PAP frame shapes].

-- | Fail closed on a negative PAP shape; otherwise the
-- 'papPlanFor' verdict for @supplied@ against @arity@. @ctx@ names
-- the lowering site.
checkPapArgs :: String -> Int -> Int -> Either String PapPlan
checkPapArgs ctx arity supplied
  | arity < 0 =
      Left (ctx ++ ": pap arity out of range: arity=" ++ show arity
        ++ " supplied=" ++ show supplied)
  | supplied < 0 =
      Left (ctx ++ ": pap supplied count out of range: arity="
        ++ show arity ++ " supplied=" ++ show supplied)
  | otherwise = Right (papPlanFor arity supplied)

-- | Fail closed when a worker descriptor cannot frame the closure
-- it carries: the descriptor parameter spellings must begin with
-- exactly the capture field spellings (in capture order), and the
-- remaining suffix is the parameter list @apply@ unboxes. Returns
-- the parameter count. Without this gate a descriptor shorter
-- than the capture list (or with a skewed capture position)
-- emitted an @apply@ whose locals and stack frame disagreed with
-- the static worker it invoked, surfacing only as a HotSpot
-- @VerifyError@ at class load instead of a lowering refusal.
checkFunDescriptor :: String -> [String] -> [String] -> Either String Int
checkFunDescriptor ctx captureDescs paramDescs
  | length paramDescs < length captureDescs =
      Left (ctx ++ ": fun descriptor has " ++ show (length paramDescs)
        ++ " parameter(s) for " ++ show (length captureDescs)
        ++ " capture(s)")
  | take (length captureDescs) paramDescs /= captureDescs =
      Left (ctx ++ ": fun descriptor capture prefix mismatch: captures="
        ++ show captureDescs ++ " params=" ++ show paramDescs)
  | otherwise = Right (length paramDescs - length captureDescs)

-- | Fail closed when a top-thunk worker descriptor is not
-- nullary: the generated @compute@ invokes the worker with zero
-- arguments, so any parameter in the descriptor would frame an
-- @invokestatic@ whose stack disagrees with the callee locals.
checkNullaryWorkerDesc :: String -> [String] -> Either String ()
checkNullaryWorkerDesc ctx paramDescs
  | null paramDescs = Right ()
  | otherwise =
      Left (ctx ++ ": top-thunk worker takes "
        ++ show (length paramDescs) ++ " parameter(s), compute passes 0: "
        ++ show paramDescs)

-- | Carrier class for a cyclic unboxed tuple of the given arity:
-- arities 2-4 ride the shared @Tuple2..4@ carriers (whose fields
-- are mutable, so a pre-allocated placeholder can be back-patched
-- in place, preserving object identity for knot-tying); every
-- other arity has no carrier object to pre-allocate.
cyclicTupleCarrier :: Integer -> Maybe String
cyclicTupleCarrier n
  | n == 2 = Just "bridge/rt/Tuple2"
  | n == 3 = Just "bridge/rt/Tuple3"
  | n == 4 = Just "bridge/rt/Tuple4"
  | otherwise = Nothing

-- | Saturated-call plan for a static worker: an exact-arity call
-- goes straight to the worker (the strict fast path: scalar
-- arguments ride JVM locals, never a boxed @Pap@ array); every
-- other shape keeps the partial-application machinery.
data WorkerCallPlan = DirectWorker | PapApply deriving (Eq, Show)

-- | Plan for @supplied@ arguments against a worker of @arity@.
workerCallPlan :: Int -> Int -> WorkerCallPlan
workerCallPlan arity supplied
  | arity > 0 && supplied == arity = DirectWorker
  | otherwise = PapApply

-- | Tail-call plan for a saturated self-call in tail position of its
-- own worker: the emitter rewrites it to a compact direct bounce
-- (evaluate arguments, store them into the parameter slots, @goto@
-- the loop head) instead of an @invokestatic@+return pair per hop, so
-- Java stack depth stays constant across arbitrarily many iterations
-- (INV-STACK-004: direct JVM calls are bounded accelerators, and a
-- self tail-bounce never grows the Java stack at all). Every other
-- shape keeps the ordinary call path: non-self, under\/over-applied,
-- and nullary calls have no reusable parameter slots to bounce into.
data TailCallPlan = TailBounce | OrdinaryCall deriving (Eq, Show)

-- | Plan for a call by @supplied@ arguments to a worker of @arity@
-- from inside that same worker (@isSelf@).
tailCallPlan :: Bool -> Int -> Int -> TailCallPlan
tailCallPlan isSelf arity supplied
  | isSelf && arity > 0 && supplied == arity = TailBounce
  | otherwise = OrdinaryCall

-- | Internal primop name the emitter's tail-position rewrite stamps
-- on a bounce site (see 'tailCallPlan') before @cExpr@ lowering; it
-- is intercepted there and never emitted into a class file.
tailBouncePrimop :: String
tailBouncePrimop = "__tailBounce#"

-- | Identity shape of a self-call for tail-bounce stamping
-- ('tailCallPlan'): a top-level worker is named by its bare binder
-- name (ordinal @Nothing@, module-checked), while a lambda-lifted
-- or recursive-let local worker is named by its full binder key
-- @(name, ordinal)@ -- the same key the local-fun table resolves
-- calls through. Stamping only fires on an exact identity match,
-- so a same-named shadowed binder never bounces into the wrong
-- worker's parameter slots.
data SelfCall = TopSelfCall | LocalSelfCall deriving (Eq, Show)

-- | Does the call @(funName, funOrd, funMod)@ name the worker
-- @(selfName, selfOrd, selfMod)@ under the given identity shape?
-- 'TopSelfCall' requires an unordained call ident whose module,
-- when present, is the worker's module; 'LocalSelfCall' requires
-- exact name-and-ordinal equality (locals carry no meaningful
-- module spelling, and the key space is the binder key).
isSelfCall :: SelfCall -> String -> Maybe Integer -> Maybe String
           -> String -> Maybe Integer -> Maybe String -> Bool
isSelfCall TopSelfCall selfName _selfOrd selfMod funName funOrd funMod =
  funName == selfName && funOrd == Nothing && moduleOk funMod
  where
    moduleOk Nothing = True
    moduleOk (Just m) = Just m == selfMod
isSelfCall LocalSelfCall selfName selfOrd _selfMod funName funOrd _funMod =
  funName == selfName && funOrd == selfOrd

-- | Word-pair primops behind @ghc-bignum@ limb arithmetic: carry
-- add\\/subtract, the 128-bit word sum, the signed double-width
-- product, and the 128\\/64 quotient\\/remainder. The emitter lowers
-- each exactly on the 64-bit word lane (the @Int#@ product lane
-- rides the backend 32-bit @Int#@, like 'addIntC#').
bigNatWordPrimops :: [String]
bigNatWordPrimops =
  [ "addWordC#", "subWordC#", "plusWord2#", "timesInt2#", "quotRemWord2#" ]

-- | Membership in 'bigNatWordPrimops'.
isBigNatWordPrimop :: String -> Bool
isBigNatWordPrimop name = name `elem` bigNatWordPrimops

-- | Byte-array pinning queries: JVM heap objects never move, so a
-- @ByteArr@ carrier is always pinned (its @Addr#@ view is the
-- carrier itself, never a raw machine address).
pinnedByteArrayPrimops :: [String]
pinnedByteArrayPrimops =
  [ "isByteArrayPinned#", "isByteArrayWeaklyPinned#"
  , "isMutableByteArrayPinned#", "isMutableByteArrayWeaklyPinned#" ]

-- | Membership in 'pinnedByteArrayPrimops'.
isPinnedByteArrayPrimop :: String -> Bool
isPinnedByteArrayPrimop name = name `elem` pinnedByteArrayPrimops

-- | Byte copies between a @ByteArray#@\\/mutable carrier and an
-- @Addr#@ view of one (plus the non-overlapping mutable copy):
-- @System.arraycopy@ shapes over the carrier @bytes@ fields
-- (to-addr: @(src, srcOff, addr, len)@; from-addr:
-- @(addr, dst, dstOff, len)@, as on the native lane).
addrCopyByteArrayPrimops :: [String]
addrCopyByteArrayPrimops =
  [ "copyMutableByteArrayNonOverlapping#", "copyByteArrayToAddr#"
  , "copyMutableByteArrayToAddr#", "copyAddrToByteArray#" ]

-- | Membership in 'addrCopyByteArrayPrimops'.
isAddrCopyByteArrayPrimop :: String -> Bool
isAddrCopyByteArrayPrimop name = name `elem` addrCopyByteArrayPrimops

-- | Largest value any @u2@ classfile field can hold (JVMS @4.4@,
-- @4.7.3@, @4.7.4@): @constant_pool_count@, @max_stack@,
-- @max_locals@, @code_length@, StackMapTable frame\/local\/stack
-- counts and attribute counts all travel as two bytes. Every
-- emitter in this lane must refuse past this bound instead of
-- letting 'putU2'-style masking silently truncate the count into
-- a classfile HotSpot rejects at verify time (fail closed on
-- invalid StackMap\/CP limits, never emit-and-hope).
maxU2Value :: Int
maxU2Value = 65535

-- | Fail closed when a @u2@-travelled count exceeds 'maxU2Value'
-- (or is negative); @ctx@ names the offending field so the refusal
-- is diagnosable from the compiler log alone.
checkU2Limit :: String -> Int -> Either String ()
checkU2Limit ctx n
  | n >= 0 && n <= maxU2Value = Right ()
  | n < 0 =
      Left (ctx ++ ": u2 limit exceeded: " ++ show n ++ " < 0")
  | otherwise =
      Left (ctx ++ ": u2 limit exceeded: " ++ show n ++ " > 65535")

-- | Byte length of a pool text under modified UTF-8 (JVMS @4.4.7@),
-- the encoding classfile @CONSTANT_Utf8@ entries actually carry:
-- NUL takes the two-byte @0xC0 0x80@ form, ASCII one byte, and
-- wider BMP characters two or three bytes, and astral characters
-- six bytes (a CESU-8 surrogate pair, as emitted by the closure
-- tier's 'putUtf8Body'; counting them as three undercounts by half:
-- 20000 emoji read as 60000 bytes while 120000 are emitted).
-- Counting characters
-- instead undercounts every NUL-bearing name (the closure tier
-- packs name tables with NUL separators), letting an over-long
-- constant reach the @u2@ length field and truncate silently.
mutf8ByteLength :: String -> Int
mutf8ByteLength = foldr (\c acc -> mutf8CharBytes c + acc) 0
  where
    mutf8CharBytes c
      | c == '\0' = 2
      | c < '\x80' = 1
      | c < '\x800' = 2
      | c < '\x10000' = 3
      | otherwise = 6

-- | Fail closed when a pool text exceeds the @CONSTANT_Utf8@
-- length bound, measured in modified-UTF-8 bytes ('mutf8ByteLength')
-- because that is the byte count the @u2@ length field must carry.
checkUtf8Limit :: String -> String -> Either String ()
checkUtf8Limit ctx text
  | mutf8ByteLength text <= maxU2Value = Right ()
  | otherwise =
      Left (ctx ++ ": utf8 constant exceeds 65535 bytes: "
        ++ take 32 text)

-- | Fail closed when the constant pool would need a
-- @constant_pool_count@ past the @u2@ bound. @count@ is the next
-- free pool index (slot 0 plus one slot per entry, two for wide
-- entries), which is exactly the count the header carries.
checkCpLimit :: String -> Int -> Either String ()
checkCpLimit ctx count
  | count >= 1 && count <= maxU2Value = Right ()
  | otherwise =
      Left (ctx ++ ": constant pool overflow: " ++ show count
        ++ " > 65535")

-- | Fail closed when a local-variable slot index cannot travel as a
-- @u1@ short form nor a @u2@ wide form (@wide@ index, JVMS @6.5@
-- @wide@): slots @256..65535@ ride the wide encoding, anything past
-- (or negative) is refused instead of truncating into a wrong local.
checkLocalSlot :: String -> Int -> Either String ()
checkLocalSlot ctx slot = checkU2Limit (ctx ++ ": local slot") slot

-- | Fail closed when a StackMapTable frame offset delta cannot
-- travel as @u2@ (@same_frame_extended@ \/ @append_frame@ offset
-- delta, JVMS @4.7.4@): deltas past 65535 (or negative) are refused
-- instead of masking into a frame at a wrong offset.
checkFrameDelta :: String -> Int -> Either String ()
checkFrameDelta ctx delta = checkU2Limit (ctx ++ ": frame delta") delta

-- | Encoded byte size of a load\/store of local @slot@: the
-- @{iload,aload,...}_0..3@ short form takes one byte, the @u1@ form
-- two, and the @wide@ form four (@wide@ opcode @u2@ index).
localSlotSize :: Int -> Int
localSlotSize slot
  | slot >= 0 && slot < 4 = 1
  | slot >= 4 && slot < 256 = 2
  | otherwise = 4

-- | Largest parameter count any method descriptor may carry
-- (JVMS @4.3.3@: at most 255 parameters). A
-- closure worker descriptor carries captures plus parameters, so
-- the sum is the governed quantity, not either count alone.
maxDescriptorParams :: Int
maxDescriptorParams = 255

-- | Fail closed when a closure's capture\/parameter shape cannot
-- form a legal method descriptor: negative counts, more than
-- 'maxDescriptorParams' captures (the @Fun@\/@Thunk@ @\<init\>@
-- descriptor), more than 'maxDescriptorParams' parameters, or a
-- worker total past the bound. Without this gate a 300-parameter
-- top closure emitted RIGHT and HotSpot refused the class at load
-- (ClassFormatError: too many arguments in method signature);
-- refusing at lowering keeps every emitted class loadable.
checkClosureArity :: String -> Int -> Int -> Either String ()
checkClosureArity ctx captures params
  | captures < 0 || params < 0 =
      Left (ctx ++ ": closure arity out of range: captures=" ++ show captures
        ++ " params=" ++ show params ++ " (descriptor limit 255)")
  | captures > maxDescriptorParams =
      Left (ctx ++ ": closure captures exceed 255: " ++ show captures)
  | params > maxDescriptorParams =
      Left (ctx ++ ": closure params exceed 255: " ++ show params)
  | captures + params > maxDescriptorParams =
      Left (ctx ++ ": closure captures+params exceed 255: "
        ++ show (captures + params))
  | otherwise = Right ()

-- Note [W293 Descriptor and class-name invariants]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The assembly boundary used to trust three spellings verbatim:
-- a method descriptor (the frame walk re-parsed it leniently, so
-- @(Lfoo)V@ or @(I@ framed locals that disagreed with the callee),
-- a field descriptor, and class\/method names (a trailing @/@ or a
-- dotted segment is a @ClassFormatError@ at load). The four gates
-- below parse those spellings strictly under JVMS 4.2\/4.3 and
-- refuse before any pool byte is written; every descriptor the
-- emitter itself synthesizes satisfies them by construction.

-- | True for a character no JVM name segment may carry: the
-- separator spellings of JVMS 4.2 (@.@, @;@, @[@, @/@, @<@, @>@)
-- plus the descriptor brackets, and ASCII control characters.
badNameChar :: Char -> Bool
badNameChar c = c `elem` ".;[/<>()" || ord c < 0x20 || ord c == 0x7f

-- | Fail closed on a binary class name that HotSpot would refuse
-- as a @ClassFormatError@: empty, a leading or trailing @/@, an
-- empty package segment, or a forbidden separator character.
-- @$@ (nested\/synthetic segments) and @/@ (package separators
-- the caller supplies) are legal here.
checkClassBinaryName :: String -> String -> Either String ()
checkClassBinaryName ctx name
  | null name = Left (ctx ++ ": empty class binary name")
  | leadingSlash = Left (ctx ++ ": class name starts with '/': " ++ name)
  | trailingSlash = Left (ctx ++ ": class name ends with '/': " ++ name)
  | emptySegment = Left (ctx ++ ": class name has an empty segment: " ++ name)
  | otherwise = case filter badClassChar name of
      [] -> Right ()
      (c : _) -> Left (ctx ++ ": class name contains illegal character "
        ++ show c ++ ": " ++ name)
  where
    badClassChar c = c /= '/' && badNameChar c
    leadingSlash = case name of
      ('/' : _) -> True
      _ -> False
    trailingSlash = case reverse name of
      ('/' : _) -> True
      _ -> False
    emptySegment = hasDoubleSlash name
    hasDoubleSlash ('/' : '/' : _) = True
    hasDoubleSlash (_ : rest) = hasDoubleSlash rest
    hasDoubleSlash [] = False

-- | Fail closed on an unqualified name (method or field) HotSpot
-- would refuse: empty, or carrying a separator character. The
-- special spellings @<init>@\/@<clinit>@ are legal only where
-- @allowSpecial@ (method names) says so.
checkUnqualifiedName :: String -> Bool -> String -> Either String ()
checkUnqualifiedName ctx allowSpecial name
  | name == "<init>" || name == "<clinit>" =
      if allowSpecial
        then Right ()
        else Left (ctx ++ ": special name " ++ name ++ " not allowed here")
  | null name = Left (ctx ++ ": empty unqualified name")
  | otherwise = case filter badNameChar name of
      [] -> Right ()
      (c : _) -> Left (ctx ++ ": unqualified name contains illegal character "
        ++ show c ++ ": " ++ name)

-- | Parse one field type at the head of a descriptor suffix:
-- the word count it occupies (@J@\/@D@ are two, arrays and
-- references one) plus the unconsumed rest. @V@ is refused here;
-- only a method return position accepts it.
parseFieldType :: String -> Either String (Int, String)
parseFieldType [] = Left "truncated descriptor"
parseFieldType (c : rest)
  | c `elem` "BCSZI" = Right (1, rest)
  | c == 'F' = Right (1, rest)
  | c == 'J' || c == 'D' = Right (2, rest)
  | c == 'L' = case span (/= ';') rest of
      (nm, ';' : more)
        | not (null nm) && null (filter badClassChar nm) -> Right (1, more)
        | otherwise -> Left ("bad class type in descriptor: L" ++ nm ++ ";")
      _ -> Left "unterminated class type in descriptor"
  | c == '[' = case parseFieldType rest of
      Left why -> Left why
      Right (_, more) -> Right (1, more)
  | otherwise = Left ("illegal descriptor type character: " ++ [c])
  where
    badClassChar ch = ch /= '/' && badNameChar ch

-- | Fail closed on a field descriptor that is not exactly one
-- field type (JVMS 4.3.2): empty, multi-type, void, or malformed.
checkFieldDescriptor :: String -> String -> Either String ()
checkFieldDescriptor ctx desc = case parseFieldType desc of
  Left why -> Left (ctx ++ ": " ++ why ++ ": " ++ desc)
  Right (_, []) -> Right ()
  Right _ -> Left (ctx ++ ": field descriptor carries extra types: " ++ desc)

-- | Fail closed on a method descriptor (JVMS 4.3.3) that is not
-- exactly @(@ parameters @)@ return-type: malformed parameter or
-- return spellings, a missing parenthesis, trailing text, more
-- than 'maxDescriptorParams' parameters, or more than
-- 'maxDescriptorParams' parameter words (@J@\/@D@ count two).
-- Returns the parameter count on success.
checkMethodDescriptor :: String -> String -> Either String Int
checkMethodDescriptor ctx desc = case desc of
  '(' : rest -> case parseParams rest 0 0 of
    Left why -> Left (ctx ++ ": " ++ why ++ ": " ++ desc)
    Right (count, pwords, ')' : ret) ->
      case parseReturn ret of
        Left why -> Left (ctx ++ ": " ++ why ++ ": " ++ desc)
        Right ()
          | count > maxDescriptorParams ->
              Left (ctx ++ ": method descriptor has " ++ show count
                ++ " parameter(s), limit 255: " ++ desc)
          | pwords > maxDescriptorParams ->
              Left (ctx ++ ": method descriptor needs " ++ show pwords
                ++ " parameter word(s), limit 255: " ++ desc)
          | otherwise -> Right count
    Right _ -> Left (ctx ++ ": unterminated parameter list: " ++ desc)
  _ -> Left (ctx ++ ": method descriptor must start with '(': " ++ desc)
  where
    parseParams [] _ _ = Left "unterminated parameter list"
    parseParams (')' : more) count pwords = Right (count, pwords, ')' : more)
    parseParams text count pwords = case parseFieldType text of
      Left why -> Left why
      Right (w, more) -> parseParams more (count + 1) (pwords + w)
    parseReturn ('V' : []) = Right ()
    parseReturn text = case parseFieldType text of
      Left why -> Left why
      Right (_, []) -> Right ()
      Right _ -> Left "trailing text after return type"

-- Note [W296 Access flags and special-method invariants]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The assembly boundary validated names and descriptors but wrote
-- access flags verbatim through the truncating @putU2@ writers: a
-- flag word of @0x10000@ emitted as @0@, a negative word emitted as
-- its low sixteen bits, @<init>@ could return @I@, and a static
-- @<init>@ assembled cleanly -- every shape HotSpot refuses at load
-- as a @ClassFormatError@. The two gates below range-check the flag
-- word first (so truncation can never resurrect a wrong flag), then
-- enforce the JVMS 4.5\/4.6 bit contracts: only the named access
-- bits may be set, at most one visibility bit, @ACC_FINAL@ fields
-- are never @volatile@\/@transient@, abstract methods are never
-- @private@\/@static@\/@final@\/@synchronized@\/@native@\/
-- @strictfp@, and the special names keep their descriptor
-- invariants (@<init>@ returns @V@ and is never static\/final\/
-- abstract; @<clinit>@ is exactly @()V@ and never abstract). Every
-- flag word the emitter itself synthesizes (@0x0001@, @0x0009@,
-- 'cafSlotAccess', 'forceCafAccess') satisfies these gates by
-- construction.

-- | Field access bits JVMS 4.5 names: public, private, protected,
-- static, final, volatile, transient, synthetic, enum.
fieldAccessMask :: Int
fieldAccessMask = 0x50DF

-- | Method access bits JVMS 4.6 names: public, private, protected,
-- static, final, synchronized, bridge, varargs, native, abstract,
-- strictfp, synthetic.
methodAccessMask :: Int
methodAccessMask = 0x1DFF

-- | Visibility bits set in one access word (public\/private\/
-- protected are mutually exclusive in both tables above).
visibilityBits :: Int -> [Int]
visibilityBits flags = [bit | bit <- [0x0001, 0x0002, 0x0004], flags .&. bit /= 0]

-- | Fail closed on an access word outside the @u2@ range or carrying
-- bits JVMS does not name for this table (the emitter's @putU2@
-- would silently truncate either shape into a different word).
checkAccessWord :: String -> Int -> Int -> String -> Either String ()
checkAccessWord ctx flags mask kind
  | flags < 0 || flags > 65535 =
      Left (ctx ++ ": " ++ kind ++ " access flags out of u2 range: " ++ show flags)
  | flags .&. complement mask /= 0 =
      Left (ctx ++ ": " ++ kind ++ " access flags carry unnamed bits: " ++ show flags)
  | length (visibilityBits flags) > 1 =
      Left (ctx ++ ": " ++ kind ++ " access flags carry multiple visibility bits: "
        ++ show flags)
  | otherwise = Right ()

-- | Fail closed on a field access word HotSpot would refuse at load
-- (JVMS 4.5): out of range, unnamed bits, multiple visibility bits,
-- or @ACC_FINAL@ combined with @ACC_VOLATILE@\/@ACC_TRANSIENT@.
checkFieldAccess :: String -> Int -> Either String ()
checkFieldAccess ctx flags
  | flags .&. 0x0010 /= 0 && flags .&. 0x0040 /= 0 =
      Left (ctx ++ ": field is both final and volatile: " ++ show flags)
  | flags .&. 0x0010 /= 0 && flags .&. 0x0080 /= 0 =
      Left (ctx ++ ": field is both final and transient: " ++ show flags)
  | otherwise = checkAccessWord ctx flags fieldAccessMask "field"

-- | True when a validated descriptor returns @V@: class names in a
-- descriptor cannot carry @)@ (see 'badNameChar'), so the trailing
-- @")V"@ reversed is exactly the return spelling.
descriptorReturnsVoid :: String -> Bool
descriptorReturnsVoid desc = case reverse desc of
  ('V' : ')' : _) -> True
  _ -> False

-- | Fail closed on a method access word or special-method shape
-- HotSpot would refuse at load (JVMS 4.6): out of range, unnamed
-- bits, multiple visibility bits, @ACC_ABSTRACT@ combined with
-- @private@\/@static@\/@final@\/@synchronized@\/@native@\/
-- @strictfp@, a non-void or static\/final\/abstract @<init>@, or a
-- @<clinit>@ that is not exactly @()V@ (or is abstract).
checkMethodAccess :: String -> String -> String -> Int -> Either String ()
checkMethodAccess ctx name desc flags
  | name == "<init>" || name == "<clinit>" = checkSpecialMethod ctx name desc flags
  | flags .&. 0x0400 /= 0 && abstractForbidden flags =
      Left (ctx ++ ": abstract method is private/static/final/synchronized/native/strict: "
        ++ show flags)
  | otherwise = checkAccessWord ctx flags methodAccessMask "method"
  where
    abstractForbidden word =
      word .&. (0x0002 + 0x0008 + 0x0010 + 0x0020 + 0x0100 + 0x0800) /= 0

-- | Special-name half of 'checkMethodAccess', split out so each
-- refusal names the invariant it enforces.
checkSpecialMethod :: String -> String -> String -> Int -> Either String ()
checkSpecialMethod ctx name desc flags = do
  _ <- checkAccessWord ctx flags methodAccessMask "method"
  _ <- checkMethodDescriptor ctx desc
  if name == "<init>"
    then
      if not (descriptorReturnsVoid desc)
        then Left (ctx ++ ": <init> must return void: " ++ desc)
        else if flags .&. (0x0008 + 0x0010 + 0x0400) /= 0
          then Left (ctx ++ ": <init> must not be static, final or abstract: " ++ show flags)
          else Right ()
    else
      if desc /= "()V"
        then Left (ctx ++ ": <clinit> must be exactly ()V: " ++ desc)
        else if flags .&. 0x0400 /= 0
          then Left (ctx ++ ": <clinit> must not be abstract: " ++ show flags)
          else Right ()
