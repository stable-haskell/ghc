-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Parked-input foreign-call lowering: real methods for the four
-- source-proven foreign bodies of the captured parked program
-- (@jstg\/Main.jstg.json@) that @ModuleParkedInputLower@ refuses with
-- a parked-prefixed message (@ModuleProduce.hs:656@, primcall and
-- foreign operations outside the producer scope).
--
-- Roles are proven by BODY ONLY (never by the Haskell binding name,
-- which appears in no selector here): each body is identified by its
-- proven foreign label plus the exact conv\/safety\/target\/arity\/rep
-- contract re-derived from the source imports and the captured call
-- sites. The captured fixture carries exactly two distinct static
-- foreign labels: the source's own @capi unsafe@ @unistd.h write@
-- wrapper @ghczuwrapperZC0ZCmainZCMainZCwrite@ (source
-- @Main.hs:46-47@ @foreign import capi unsafe "unistd.h write"
-- c_write@; call sites at fixture groups 9 and 10) and @ccall
-- unsafe@ @errorBelch2@ (source @Main.hs:54-55@ @foreign import ccall
-- unsafe "HsBase.h errorBelch2" c_belch@; call sites at fixture
-- groups 13 and 14). Both source imports are @unsafe@, so both roles
-- lower against the synchronous unsafe legs only; the suspending
-- @SafeIoOps@ legs are never routed here and a @safe@ import refuses
-- by name.
--
-- Per-body lowering decision, each grounded against already-verified
-- RTS legs (file and line evidence inline per bullet):
--
-- * The literal-fd write body (source @emit@, @Main.hs:59-62@) lowers
--   against the synchronous unsafe @FdWrite.write@ leg
--   (@jvm\/rts\/src\/ghcjvm\/rts\/FdWrite.java:47@,
--   @(long, Object, long) -> long@): the H1 admission row
--   (@Admission.java:80@, @Admission.java:1859@) pins exactly this
--   contract (@capi@\/@unsafe@, fd @int@, buf @addr@, count @word@,
--   result @[int]@) and @Codegen.java:7672@ replays it with the fd
--   widened (never narrowed) and the STATIC buffer passed straight
--   through. The semantics match: fd is the source literal @1#@
--   (pinned by proof; the leg refuses any other fd loudly),
--   @VOID@ is erased, the int result the source drops is popped, and
--   the method returns @RETURN@ to the caller's pushed resume.
-- * The formal-fd write body (source @c_write@, @Main.hs:46-47@)
--   lowers against the same @FdWrite.write@ leg (same contract, fd
--   from the int formal on the word lane): the only addition is the
--   source tail, which boxes the @int@ result into @I#@. The box
--   reuses the established @Con$W1@ window
--   (@ModuleBoxedWordCall.hs:262@, 16 B charge) with the constructor
--   index re-derived from the source @I#@ declaration plus the
--   request constructor row; the long result is narrowed to the int
--   lane (@FL2I@\/@FI2L@) before the box.
-- * The two-address belch body (source @c_belch@, @Main.hs:54-55@)
--   lowers against the frozen @ErrorBelchOps.errorBelch2@ leg
--   (@jvm\/rts\/src\/ghcjvm\/rts\/ErrorBelchOps.java:107@,
--   @(Fiber, Object, Object) -> void@): the belch admission row
--   (@Admission.java:430@, @Admission.java:3039@) pins exactly this
--   contract (@ccall@\/@unsafe@, @ADDR@, @ADDR@, @VOID@, @[]@) and
--   @Codegen.java:6037@ replays it with the running fiber first for
--   the scheduler program-name prefix. The semantics match: the leg
--   owns format validation (only @"%s"@ admits; anything else
--   refuses loudly), NUL-terminated STATIC\/NATIVE carriers, and the
--   unconditional LF, so the positional (format, message) passing
--   here cannot silently corrupt. The source tail returns the lifted
--   @()@ worker, loaded from the module @statics@ window with the
--   unique arity-0 external con-worker proof (the @TailCon@
--   precedent, @ModuleRefCaseLower.hs:1051@).
-- * The ready-marker body (source @emitReady@, @Main.hs:68-72@)
--   lowers against the same @ErrorBelchOps.errorBelch2@ leg: both
--   addresses are source STATIC string globals (format first,
--   message second, distinct by proof), loaded from the @statics@
--   window with the @AstString@ carrier proof (the reader @lvl1@
--   precedent). The tail is @VOID@, so nothing publishes.
--
-- Protocol: every foreign method is a straight-line leaf entered
-- through the owned-call transfer (@ModuleRefCaseLower.hs:672-683@:
-- caller banks the actuals densely per lane, pushes its own resume,
-- points @f.next@ at this entry, returns @CONTINUE@). The entry loads
-- its formals from the banks lane-wise (words from @w@, refs from
-- @r@, @VOID@ erased), runs the single synchronous transfer, stages
-- at most one bank value, and returns @RETURN@ to the caller's
-- resume. No suspension, no resume rows, no reserve (leaf methods
-- push nothing; @checkFrameDiscipline@ passes vacuously, the sat
-- action precedent). Placement, hashes and metadata come from the
-- passed @ModuleRequest@\/@RefBodyAlt@ exactly like
-- @lowerParkedInputMethods@ does; a forged alternative refuses here,
-- never emits.
--
-- Shared-wiring note (NOT applied here): validating these methods
-- through @validateFinishedMethod@ needs two additive admission rows
-- in @FinishedMethod.hs@ (@admittedStatics@, @FinishedMethod.hs:656@)
-- for the two legs above; see 'proposedForeignAdmission'. No Loader
-- change is needed: both classes already ride the Loader's
-- implemented set (@Loader.java:82@ @FdWrite@, @Loader.java:167@
-- @ErrorBelchOps@). No Java change of any kind is needed.
module ModuleParkedInputForeign
  ( parkedForeignShape
  , lowerParkedForeignMethods
  , parkedFormalSpell
  , repWidths
  , binderWidth
  , bindersWidth
  , widthSlotEnv
  , proposedForeignAdmission
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleRequest
import ModuleGlobalRefs (caseGlobalRefs)
import ModuleRefTailLower (voidPrimIdentity)

-- | The proven capi write wrapper label: the source's own
-- @foreign import capi unsafe "unistd.h write"@ (@Main.hs:46@),
-- pinned by @Admission.H1_WRITE_LABEL@ (@Admission.java:80@). A
-- C-ABI fact, never a Haskell spelling.
writeWrapperLabel :: String
writeWrapperLabel = "ghczuwrapperZC0ZCmainZCMainZCwrite"

-- | The proven ccall belch label: the source's own
-- @foreign import ccall unsafe "HsBase.h errorBelch2"@
-- (@Main.hs:54@), pinned by @Admission.ERROR_BELCH_LABEL@
-- (@Admission.java:430@). A C-ABI fact, never a Haskell spelling.
belchLabel :: String
belchLabel = "errorBelch2"

-- | The two synchronous unsafe legs this family lowers against, as
-- @(owner, name, descriptor)@ triples for the @admittedStatics@
-- proposal. Verified against @Codegen.MT_FD_WRITE@
-- (@Codegen.java:111@) and @Codegen.MT_ERRORBELCHOPS_BELCH2@
-- (@Codegen.java:212@).
proposedForeignAdmission :: [(String, String, String)]
proposedForeignAdmission =
  [ ("ghcjvm.rts.FdWrite", "write", "(JLjava/lang/Object;J)J")
  , ("ghcjvm.rts.ErrorBelchOps", "errorBelch2", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V")
  ]

-- | Mechanical owner of emitted methods, mirroring @parkedOwner@
-- (@ModuleParkedInputLower.hs@): @hs\/\<unit\>\/\<module slash\>@.
foreignOwner :: AstDoc -> String
foreignOwner doc = "hs/" ++ astUnit doc ++ "/"
  ++ map (\c -> if c == '.' then '/' else c) (astModule doc)

-- | The single method descriptor every parked method carries.
foreignDescriptor :: String
foreignDescriptor = "(Lghcjvm/rts/Fiber;)I"

fiber :: String
fiber = "ghcjvm.rts.Fiber"

fdWriteOps :: String
fdWriteOps = "ghcjvm.rts.FdWrite"

belchOps :: String
belchOps = "ghcjvm.rts.ErrorBelchOps"

-- | Source identity of a global binding, mirroring @parkedKey@.
-- Locals (no unit\/module) never classify.
foreignKey :: AstIdent -> Maybe LM.Identity
foreignKey (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n)
  , maybe True (\x -> x >= 0 && x <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
foreignKey _ = Nothing

-- | Constructor\/tycon provenance, mirroring @parkedCanonical@.
foreignCanonical :: Entity -> String -> AstIdent -> Bool
foreignCanonical entity name i = identEntity i == entity && identName i == name
  && identUnit i == Just "ghc-internal" && identModule i == Just "GHC.Internal.Types"
  && identNamespace i == (if entity == ConstructorEntity then "d" else "t")
  && identParent i == Nothing && identOrdinal i == Nothing

-- | The @()@ worker identity: a lifted binding-entity nullary
-- static, mirroring @unitTupleCon@ (@ModuleSchedSeq.hs@).
foreignUnitWorker :: AstIdent
foreignUnitWorker = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple")
  "v" "()" Nothing Nothing

-- | The unique source binding, mirroring @parkedSource@.
foreignSource :: AstDoc -> LM.Identity -> Maybe (AstBinder, AstRhs)
foreignSource doc ident = case
  [(b, r) | AstBindGroup _ binds <- astItems doc, AstBind b r <- binds,
            foreignKey (binderIdent b) == Just ident] of
  [found] -> Just found
  _ -> Nothing

isVoidBinder, isIntBinder, isWordBinder, isAddrBinder :: AstBinder -> Bool
isVoidBinder b = binderReps b == []
isIntBinder b = binderReps b == [AstRep "int"]
isWordBinder b = binderReps b == [AstRep "word"]
isAddrBinder b = binderReps b == [AstRep "addr"]

-- | Request-row spelling of one formal, mirroring the REF lane
-- (@ModuleRefCaseLower.hs:571-573@) with @word@\/@addr@ kept distinct:
-- the single definition both parked lanes share (the owner replays
-- this exact function in @assembleParkedAlt@).
parkedFormalSpell :: AstBinder -> String
parkedFormalSpell b
  | isVoidBinder b = "void"
  | isIntBinder b = "int"
  | isWordBinder b = "word"
  | isAddrBinder b = "addr"
  | otherwise = "lifted"

-- | The void unboxed return @(##)@, mirroring @checkVoidCon@.
checkVoidCon :: AstExpr -> String -> Either String ()
checkVoidCon expr what = case expr of
  AstCon con [] [] | foreignCanonical ConstructorEntity "(##)" con -> Right ()
  _ -> Left what

-- | The proven scrutinee contract of one foreign role: the call
-- arguments plus the state token, and the result reps. The conv,
-- safety and static label are verified at match time against the
-- role's proven contract and carried no further.
data ForeignContract = ForeignContract
  { fcArgs :: [AstArg]
  , fcResultReps :: [AstRep]
  } deriving (Eq, Show)

-- | Split one closure body into its single foreign case scrutinee
-- contract, or refuse naming the exact mismatch. The alternative
-- must be exactly one @DataAlt@ branch.
matchForeignContract :: String -> AstExpr -> Either String (ForeignContract, AstAlt)
matchForeignContract role body = case body of
  AstCase (AstOp (ForeignStatic conv safety label isFun) callArgs resultReps _) _ _ [alt] -> do
    unless (isFun) (Left ("parked foreign " ++ role ++ " body is not a function import"))
    unless (conv == expectedConv)
      (Left ("parked foreign " ++ role ++ " body conv disagrees with the captured "
        ++ expectedConv ++ " contract: " ++ conv))
    unless (safety == "unsafe")
      (Left ("parked foreign " ++ role ++ " body safety disagrees with the captured unsafe contract: " ++ safety))
    unless (label == expectedLabel)
      (Left ("parked foreign " ++ role ++ " body label disagrees with the captured "
        ++ expectedLabel ++ " contract: " ++ label))
    Right (ForeignContract callArgs resultReps, alt)
  _ -> Left ("parked foreign " ++ role ++ " body is not a single-alternative foreign case")
  where
    (expectedConv, expectedLabel) = case role of
      "write" -> ("capi", writeWrapperLabel)
      _ -> ("ccall", belchLabel)

-- | The exact captured literal-fd write skeleton (source @emit@):
-- reentrant closure over @addr@, @word@, @VOID@; the scrutinee is the
-- proven capi write wrapper over the literal fd @1#@, the address and
-- count formals and the state token, with an @[int]@ result; the
-- single @MkSolo#@ alternative binds one @int@ and the tail is the
-- void unboxed return (the source drops the count).
checkWriteLit :: AstDoc -> LM.Identity -> Either String (AstBinder, AstBinder)
checkWriteLit doc ident = do
  (_, rhs) <- maybe (Left "parked foreign write binding is absent from source")
    Right (foreignSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _ -> do
      unless (update == "reentrant")
        (Left "parked foreign write binding is not a reentrant closure")
      (addrB, countB) <- case args of
        [a, n, v] | isAddrBinder a, isWordBinder n, isVoidBinder v -> Right (a, n)
        _ -> Left "parked foreign write formals disagree with the captured (addr, word, VOID) contract"
      (contract, alt) <- matchForeignContract "write" body
      unless (length (fcArgs contract) == 4)
        (Left ("parked foreign write body arity disagrees with the captured 4-argument contract: "
          ++ show (length (fcArgs contract))))
      case fcArgs contract of
        [AstLitArg (NumberLiteral "int" "1"), AstVar addrArg, AstVar countArg, AstVar tok]
          | addrArg == binderIdent addrB, countArg == binderIdent countB, tok == voidPrimIdentity -> Right ()
          | otherwise -> Left "parked foreign write body actuals disagree with the captured (1#, addr, count, void#) contract"
        [AstLitArg (NumberLiteral typ val), _, _, _] ->
          Left ("parked foreign write body fd literal disagrees with the captured fd-1 contract: " ++ typ ++ " " ++ val)
        _ -> Left "parked foreign write body actuals disagree with the captured (1#, addr, count, void#) contract"
      unless (fcResultReps contract == [AstRep "int"])
        (Left "parked foreign write body result reps disagree with the captured [int] contract")
      case alt of
        AstAlt (DataAlt con) [resB] altTail
          | foreignCanonical ConstructorEntity "MkSolo#" con, isIntBinder resB -> do
              checkVoidCon altTail "parked foreign write body tail disagrees with the captured void contract"
              Right (addrB, countB)
        _ -> Left "parked foreign write body alternative disagrees with the captured MkSolo# contract"
    _ -> Left "parked foreign write binding is not a closure"

-- | The exact captured formal-fd write skeleton (source @c_write@):
-- reentrant closure over @int@, @addr@, @word@, @VOID@; the scrutinee
-- is the proven capi write wrapper over the four formals with an
-- @[int]@ result; the single @MkSolo#@ alternative binds the @int@
-- result the tail boxes into @I#@ and returns lifted.
checkWriteFormal :: AstDoc -> LM.Identity
  -> Either String (AstBinder, AstBinder, AstBinder, AstBinder, AstBinder)
checkWriteFormal doc ident = do
  (_, rhs) <- maybe (Left "parked foreign write binding is absent from source")
    Right (foreignSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _ -> do
      unless (update == "reentrant")
        (Left "parked foreign write binding is not a reentrant closure")
      (fdB, bufB, countB) <- case args of
        [f, b, c, v] | isIntBinder f, isAddrBinder b, isWordBinder c, isVoidBinder v -> Right (f, b, c)
        _ -> Left "parked foreign write formals disagree with the captured (int, addr, word, VOID) contract"
      (contract, alt) <- matchForeignContract "write" body
      unless (length (fcArgs contract) == 4)
        (Left ("parked foreign write body arity disagrees with the captured 4-argument contract: "
          ++ show (length (fcArgs contract))))
      case fcArgs contract of
        [AstVar fdArg, AstVar bufArg, AstVar countArg, AstVar tok]
          | fdArg == binderIdent fdB, bufArg == binderIdent bufB
          , countArg == binderIdent countB, tok == voidPrimIdentity -> Right ()
        _ -> Left "parked foreign write body actuals disagree with the captured (fd, buf, count, void#) contract"
      unless (fcResultReps contract == [AstRep "int"])
        (Left "parked foreign write body result reps disagree with the captured [int] contract")
      case alt of
        AstAlt (DataAlt con) [resB] altTail
          | foreignCanonical ConstructorEntity "MkSolo#" con, isIntBinder resB ->
              case altTail of
                AstLet False [AstBind satB (AstConRhs _ boxCon [AstVar boxArg] _)]
                  (AstCon tailCon [AstVar tailArg] _)
                  | foreignCanonical ConstructorEntity "I#" boxCon
                  , boxArg == binderIdent resB
                  , binderReps satB == [AstRep "lifted"]
                  , binderIdent satB `notElem` map binderIdent args
                  , foreignKey (binderIdent satB) == Nothing
                  , tailArg == binderIdent satB
                  , foreignCanonical ConstructorEntity "MkSolo#" tailCon ->
                    Right (fdB, bufB, countB, resB, satB)
                _ -> Left "parked foreign write body tail disagrees with the captured I# box contract"
        _ -> Left "parked foreign write body alternative disagrees with the captured MkSolo# contract"
    _ -> Left "parked foreign write binding is not a closure"

-- | The exact captured two-address belch skeleton (source @c_belch@):
-- reentrant closure over @addr@, @addr@, @VOID@; the scrutinee is the
-- proven ccall @errorBelch2@ over the two address formals and the
-- state token with no result; the single @(##)@ alternative binds
-- nothing and the tail returns the lifted @()@ worker (proven by its
-- unique arity-0 external con-worker declaration, the @unitWorker@
-- precedent in @ModuleSchedSeq.hs@).
checkBelchFormal :: AstDoc -> LM.Identity -> Either String (AstBinder, AstBinder, AstIdent)
checkBelchFormal doc ident = do
  (_, rhs) <- maybe (Left "parked foreign belch binding is absent from source")
    Right (foreignSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _ -> do
      unless (update == "reentrant")
        (Left "parked foreign belch binding is not a reentrant closure")
      (fmtB, msgB) <- case args of
        [f, m, v] | isAddrBinder f, isAddrBinder m, isVoidBinder v -> Right (f, m)
        _ -> Left "parked foreign belch formals disagree with the captured (addr, addr, VOID) contract"
      (contract, alt) <- matchForeignContract "belch" body
      unless (length (fcArgs contract) == 3)
        (Left ("parked foreign belch body arity disagrees with the captured 3-argument contract: "
          ++ show (length (fcArgs contract))))
      case fcArgs contract of
        [AstVar fmtArg, AstVar msgArg, AstVar tok]
          | fmtArg == binderIdent fmtB, msgArg == binderIdent msgB, tok == voidPrimIdentity -> Right ()
        _ -> Left "parked foreign belch body actuals disagree with the captured (format, message, void#) contract"
      unless (null (fcResultReps contract))
        (Left "parked foreign belch body result reps disagree with the captured [] contract")
      case alt of
        AstAlt (DataAlt con) [] altTail
          | foreignCanonical ConstructorEntity "(##)" con ->
              case altTail of
                AstCon tailCon [AstVar unitArg] _
                  | foreignCanonical ConstructorEntity "MkSolo#" tailCon
                  , unitArg == foreignUnitWorker -> do
                      checkUnitWorker doc unitArg
                      Right (fmtB, msgB, unitArg)
                _ -> Left "parked foreign belch body tail disagrees with the captured () worker contract"
        _ -> Left "parked foreign belch body alternative disagrees with the captured unit contract"
    _ -> Left "parked foreign belch binding is not a closure"

-- | The lifted @()@ worker proof, mirroring @unitWorker@
-- (@ModuleSchedSeq.hs:85@): a full source identity with one unique
-- arity-0 lifted external @constructor@\/@con-worker@ declaration
-- that is not dead.
checkUnitWorker :: AstDoc -> AstIdent -> Either String ()
checkUnitWorker doc unit = do
  unless (foreignKey unit /= Nothing)
    (Left "parked foreign belch body unit actual lacks a full source identity")
  let extRows = Map.fromListWith (flip (++)) [(astIdentKey i, [(arity, lf)]) | AstExternal i arity lf _ (Just [AstRep "lifted"]) dead <- astExternals doc, dead /= Just True, identOrdinal i == Nothing]
  unless (case Map.findWithDefault [] (astIdentKey unit) extRows of
      [(0, lf)] -> lf == "constructor" || lf == "con-worker"
      _ -> False)
    (Left "parked foreign belch body unit actual lacks a unique lifted nullary constructor declaration")

-- | The exact captured ready-marker skeleton (source @emitReady@):
-- reentrant closure over exactly @VOID@; the scrutinee is the proven
-- ccall @errorBelch2@ over two DISTINCT source STATIC string globals
-- (format first, message second) and the state token with no result;
-- the single @(##)@ alternative binds nothing and the tail is the
-- void unboxed return. The leg owns format validation (only @"%s"@
-- admits), so positions never hardcode bytes: the proof is
-- STATIC-carrier globals in source order.
checkBelchReady :: AstDoc -> LM.Identity -> Either String (AstIdent, AstIdent)
checkBelchReady doc ident = do
  (_, rhs) <- maybe (Left "parked foreign belch binding is absent from source")
    Right (foreignSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _ -> do
      unless (update == "reentrant")
        (Left "parked foreign belch binding is not a reentrant closure")
      case args of
        [v] | isVoidBinder v -> Right ()
        _ -> Left "parked foreign belch formals disagree with the captured (VOID) contract"
      (contract, alt) <- matchForeignContract "belch" body
      unless (length (fcArgs contract) == 3)
        (Left ("parked foreign belch body arity disagrees with the captured 3-argument contract: "
          ++ show (length (fcArgs contract))))
      (fmtG, msgG) <- case fcArgs contract of
        [AstVar fmtArg, AstVar msgArg, AstVar tok]
          | tok == voidPrimIdentity
          , Just _ <- foreignKey fmtArg, Just _ <- foreignKey msgArg -> Right (fmtArg, msgArg)
        _ -> Left "parked foreign belch body actuals disagree with the captured (format global, message global, void#) contract"
      unless (fmtG /= msgG)
        (Left "parked foreign belch body format and message globals are not distinct")
      mapM_ (checkStaticString doc) [fmtG, msgG]
      unless (null (fcResultReps contract))
        (Left "parked foreign belch body result reps disagree with the captured [] contract")
      case alt of
        AstAlt (DataAlt con) [] altTail
          | foreignCanonical ConstructorEntity "(##)" con -> do
              checkVoidCon altTail "parked foreign belch body tail disagrees with the captured void contract"
              Right (fmtG, msgG)
        _ -> Left "parked foreign belch body alternative disagrees with the captured unit contract"
    _ -> Left "parked foreign belch binding is not a closure"

-- | One source STATIC string global: a module-global @[addr]@
-- binder declared by a unique @AstString@ item. The carrier proof
-- the runtime belch leg needs (NUL-terminated STATIC bytes); the
-- @lvl1@ reader precedent in @ModuleParkedInputLower.hs@.
checkStaticString :: AstDoc -> AstIdent -> Either String ()
checkStaticString doc global = do
  let stringRows = Map.fromListWith (flip (++)) [(astIdentKey (binderIdent b), [binderReps b]) | AstString b _ <- astItems doc]
  unless (case Map.findWithDefault [] (astIdentKey global) stringRows of
      [[AstRep "addr"]] -> True
      _ -> False)
    (Left "parked foreign belch body string global lacks a unique source STATIC addr declaration")

-- | The parked foreign route guard: exactly the four captured foreign
-- bodies. Each role is disjoint by formal contract, so no established
-- family can engage here; established families keep priority by guard
-- position (this guard sits after them).
parkedForeignShape :: AstDoc -> LM.Identity -> Bool
parkedForeignShape doc ident = or
  [ either (const False) (const True) (checkWriteLit doc ident)
  , either (const False) (const True) (checkWriteFormal doc ident)
  , either (const False) (const True) (checkBelchFormal doc ident)
  , either (const False) (const True) (checkBelchReady doc ident)
  ]

-- | Re-derived entry info row, mirroring @parkedMethodInfos@
-- (@ModuleParkedInputLower.hs@): one @FUNCTION@ row at the request
-- base. Foreign leaves never suspend, so there are no resume rows.
-- Lane counts follow the REF lane (@caseMethodInfos@): @int@ and
-- @word@ formals ride words, @lifted@, @addr@ and @unlifted@ formals
-- ride refs; @VOID@ is erased physically but retained in the
-- declared arity. The counts are the dense bank lanes the caller
-- publishes, so the owner replays this exact function in
-- @assembleParkedAlt@.
--
-- JVM local width of one representation: @int@/@word@ ride long
-- locals (two slots), references ride one slot. A binder occupies
-- the lanes of its reps summed, so a multi-rep case binder (the
-- captured @awaitPark@ snapshot triple @[int,int,int]@) spans its
-- lanes without overlapping the next slot; @VOID@ occupies nothing.
-- Unknown reps fail closed rather than guess a lane.
repWidths :: [AstRep] -> Either String Int
repWidths [] = Right 0
repWidths [AstRep "int"] = Right 2
repWidths [AstRep "word"] = Right 2
repWidths [AstRep "lifted"] = Right 1
repWidths [AstRep "addr"] = Right 1
repWidths [AstRep "unlifted"] = Right 1
repWidths [_] = Left "parked rep is outside the local lanes"
repWidths reps = fmap sum (mapM repWidths (map (: []) reps))

-- | Width of one binder on the JVM locals.
binderWidth :: AstBinder -> Either String Int
binderWidth b = repWidths (binderReps b)

-- | Total width of a binder list (the next free slot minus 2).
bindersWidth :: [AstBinder] -> Either String Int
bindersWidth binders = fmap sum (mapM binderWidth binders)

-- | Width-aware slot environment: every binder starts at the next
-- free slot from slot 2 up (slots 0 and 1 are the receiver and the
-- fiber), advancing by its width, so long lanes never overlap the
-- next slot. The single shared definition both parked lanes use.
widthSlotEnv :: [AstBinder] -> Either String [(AstIdent, Int)]
widthSlotEnv binders = go 2 binders
  where
    go _ [] = Right []
    go slot (b : rest) = do
      width <- binderWidth b
      ((binderIdent b, slot) :) <$> go (slot + width) rest

foreignMethodInfos :: AstDoc -> LM.Identity -> Integer -> Either String [MethodInfo]
foreignMethodInfos doc ident base = do
  (_, rhs) <- maybe (Left "parked foreign binding is absent from source")
    Right (foreignSource doc ident)
  (kind, arity, formals) <- case rhs of
    AstClosure update _ _ args _ _ _ -> Right
      (if update == "updatable" then Thunk else Function, length args, args)
    _ -> Left "parked foreign binding is not a closure"
  pure [MethodInfo (fromInteger base) kind ("b" ++ show base) arity
    (length [b | b <- formals, isIntBinder b || isWordBinder b])
    (length [b | b <- formals, isRefLaneBinder b]) 0 0 False]
  where
    isRefLaneBinder b = binderReps b == [AstRep "lifted"]
      || binderReps b == [AstRep "addr"]
      || binderReps b == [AstRep "unlifted"]

-- | The request placement guard, mirroring the @sourceLabel@ guard of
-- @lowerRefCaseMethods@: the request binding row is the
-- module-global allocation, so the alternative must agree with it
-- label-for-label. Foreign bodies are straight-line leaves, so the
-- alternative must be a plain @RefBodyAlt@ (any claimed suspension
-- refuses here, never emits).
foreignPlacement :: ModuleRequest -> RefBodyAlt -> Either String Integer
foreignPlacement req alt = do
  row <- case [b | b <- mrBindings req, mbId b == rbaIdent alt] of
    [found] -> Right found
    _ -> Left "parked foreign binding placement is not a unique request row"
  base <- maybe (Left "parked foreign binding placement lacks a source block label")
    Right (mbLabel row)
  unless (rbaLabel alt == base && rbaInfoIndex alt == fromInteger base)
    (Left "parked foreign placement disagrees with source block allocation")
  case alt of
    RefBodyAlt{} -> Right base
    _ -> Left "parked foreign alternative claims suspensions over a straight-line foreign body"

-- | The entry-metadata guard, mirroring @checkParkedMetadata@: kind,
-- arity, formal spells (replayed through 'parkedFormalSpell', the
-- exact function the owner replays in @assembleParkedAlt@), result
-- spells, refs and captures are re-derived from the complete source,
-- never trusted from the wire.
checkForeignMetadata :: RefBodyAlt -> [AstBinder] -> AstRhs -> Either String ()
checkForeignMetadata alt formals rhs = do
  body <- case rhs of
    AstClosure _ _ _ _ b _ _ -> Right b
    _ -> Left "parked foreign binding is not a closure"
  let spells = map parkedFormalSpell formals
      resultReps = case rhs of
        AstClosure _ _ _ _ _ reps _ -> map repSpelling (maybe [] id reps)
        AstConRhs {} -> []
      kind = case rhs of
        AstClosure "updatable" _ _ _ _ _ _ -> Thunk
        _ -> Function
  unless (all (\b -> binderReps b `elem`
      [[], [AstRep "lifted"], [AstRep "unlifted"], [AstRep "int"], [AstRep "word"], [AstRep "addr"]])
      formals
      && rbaKind alt == kind && rbaArity alt == length formals
      && rbaArgSpells alt == spells
      && rbaResultReps alt == resultReps
      && rbaRefs alt == caseGlobalRefs body && null (rbaCaptures alt))
    (Left "parked foreign entry metadata disagrees with source")

-- | One bank value load: words ride @w@, refs ride @r@.
foreignBankLoad :: String -> Int -> [FinishedOp]
foreignBankLoad "word" n =
  [FLoadRef 1, FGetField fiber "w" "[J", FLdcInt n, FArrayLoadLong]
foreignBankLoad _ n =
  [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt n, FArrayLoad]

-- | Entry loads: every non-VOID formal arrives banked per the
-- owned-call convention (words then refs, each lane densely indexed
-- in formal order, mirroring @parkedOwnCallOps@), and lands in its
-- dense local starting at slot 2. @VOID@ is erased physically while
-- the arity retains it.
foreignEntryLoads :: [(AstIdent, Int)] -> [AstBinder] -> Either String [FinishedOp]
foreignEntryLoads env formals = go 0 0 [b | b <- formals, binderReps b /= []]
  where
    go _ _ [] = Right []
    go wi ri (b : rest) = do
      slot <- maybe (Left "parked foreign slot environment disagrees with source")
        Right (lookup (binderIdent b) env)
      let (lane, n, store) = case binderReps b of
            [AstRep "int"] -> ("word", wi, FStoreWord slot)
            [AstRep "word"] -> ("word", wi, FStoreWord slot)
            _ -> ("ref", ri, FStoreRef slot)
          (wi', ri') = if lane == "word" then (wi + 1, ri) else (wi, ri + 1)
      restCode <- go wi' ri' rest
      pure (foreignBankLoad lane n ++ [store] ++ restCode)

-- | Width-aware slot environment over the non-VOID formals (slots 0
-- and 1 are the receiver and the fiber), sharing
-- 'widthSlotEnv' with the suspending lane.
foreignSlotEnv :: [AstBinder] -> Either String [(AstIdent, Int)]
foreignSlotEnv formals =
  widthSlotEnv [b | b <- formals, binderReps b /= []]

-- | One module @statics@ window load, mirroring the global arm of
-- @parkedActual@: the request row must exist with the proven
-- lifecycle kind, and the source declaration must agree.
-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. Statics-slot, externals-row and string-carrier probes ride
-- prebuilt per-call 'Map' indexes (@O(log N)@) instead of repeated
-- linear scans; multiplicities ride alongside so uniqueness
-- refusals stay exact.

-- | Total 'AstIdent' key: every compared field, so key equality
-- coincides with 'AstIdent' equality
-- (See Note [B3 Plan Fp Mod Perf]).
type AstIdentKey = (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)

-- | Exact identity key for one source identity
-- (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> AstIdentKey
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

foreignStaticLoad :: String -> ModuleRequest -> AstDoc -> LM.Identity -> String -> Either String [FinishedOp]
foreignStaticLoad role req doc key kind = do
  let staticsMap = Map.fromListWith combine
        [(LM.identityKey (LM.staticEntryId row), (i, LM.staticEntryKind row, 1 :: Int)) | (i, row) <- zip [0 :: Int ..] (mrStatics req)]
      combine (_, _, cNew) (slot, kindOld, cOld) = (slot, kindOld, cNew + cOld)
  (n, actualKind) <- case Map.lookup (LM.identityKey key) staticsMap of
    Nothing -> Left ("parked foreign " ++ role ++ " global has no unique source static slot")
    Just (slot, slotKind, 1) -> Right (slot, slotKind)
    Just _ -> Left ("parked foreign " ++ role ++ " static lifecycle disagrees with source")
  unless (actualKind == kind)
    (Left ("parked foreign " ++ role ++ " static lifecycle disagrees with source"))
  pure [FLoadRef 0, FGetField (foreignOwner doc) "statics" "[Ljava/lang/Object;", FLdcInt n, FArrayLoad]

-- | The @()@ worker load for the two-address belch tail: the module
-- @statics@ row with the @static@ lifecycle the unique external
-- con-worker proof demands (the @schedLoad@ external precedent,
-- @ModuleRefCaseLower.hs:1209@).
foreignUnitLoad :: ModuleRequest -> AstDoc -> AstIdent -> Either String [FinishedOp]
foreignUnitLoad req doc unit = do
  key <- maybe (Left "parked foreign belch body unit actual lacks a full source identity")
    Right (foreignKey unit)
  checkUnitWorker doc unit
  foreignStaticLoad "belch" req doc key "static"

-- | One STATIC string global load for the ready-marker transfer: the
-- module @statics@ row with the @addr@ lifecycle the @AstString@
-- carrier proof demands (the reader @lvl1@ precedent).
foreignStringLoad :: ModuleRequest -> AstDoc -> AstIdent -> Either String [FinishedOp]
foreignStringLoad req doc global = do
  key <- maybe (Left "parked foreign belch body string global lacks a full source identity")
    Right (foreignKey global)
  checkStaticString doc global
  foreignStaticLoad "belch" req doc key "addr"

-- Total constructor-table indexing (INV-QUAL-004): the wanted row
-- index is proven unique by the caller, but @(!!)@ stays banned, so
-- the fetch below goes through the complete-pattern recursion
-- @constructorAt@, which refuses out-of-range indexes with @Nothing@.
constructorAt :: Int -> [a] -> Maybe a
constructorAt n rows
  | n < 0 = Nothing
  | otherwise = go n rows
  where
    go _ [] = Nothing
    go 0 (x : _) = Just x
    go k (_ : xs) = go (k - 1) xs

-- | The @I#@ constructor index for the formal-fd box, mirroring the
-- constructor proof of @lowerIntConstructorLet@: the source declares
-- the unique @I#@ constructor with one @INT@ field under the @Int@
-- tycon at tag 1, and the request table carries exactly one matching
-- row (identity, tag and field layout). Only the consumed row is
-- pinned; whole-table assembly stays with the owner.
foreignBoxIndex :: AstDoc -> ModuleRequest -> Either String Int
foreignBoxIndex doc req = do
  let intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
        "d" "I#" Nothing Nothing
      intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
        "t" "Int" Nothing Nothing
  sourceTag <- case
    [(tc, tag, arity, layout) | AstConstructor con tc tag arity layout <- astConstructors doc
    , con == intCon] of
    [(tc, tag, arity, FieldReps [AstRep "int"])]
      | tc == intTycon, tag == 1, arity == 1 -> Right tag
    [] -> Left "parked foreign write source JSTG lacks the unique I# constructor with one INT field"
    _ -> Left "parked foreign write source I# constructor declaration is duplicated or incompatible"
  unless ([(tags, lookup intCon tags) | AstTycon tc tags <- astTycons doc, tc == intTycon]
      == [([(intCon, sourceTag)], Just sourceTag)])
    (Left "parked foreign write source Int tycon does not uniquely bind I# tag 1")
  -- The wanted row identity, mirroring the @constructor@ helper of
  -- @lowerIntConstructorLet@.
  let wantedCtor = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing
  index <- case [ix | (ix, row) <- zip [0..] (mrConstructors req), LM.ctorId row == wantedCtor] of
    [ix] -> Right ix
    [] -> Left "parked foreign write request lacks the full source I# identity"
    _ -> Left "parked foreign write request I# descriptor is duplicated"
  unless (index <= 2147483647)
    (Left "parked foreign write source I# constructor index exceeds the FinishedMethod int operand range")
  row <- maybe (Left "parked foreign write request I# row is absent at the proven index")
    Right (constructorAt index (mrConstructors req))
  unless (LM.ctorTag row == fromInteger sourceTag && LM.ctorFieldReps row == ["int"])
    (Left "parked foreign write request I# tag or field layout disagrees with source JSTG")
  pure index

-- | Literal-fd write leaf (source @emit@ shape): bank the address
-- and count formals, replay the synchronous unsafe @FdWrite.write@
-- leg over the source literal fd @1#@, discard the count the source
-- drops, and return @RETURN@ to the caller's pushed resume. The fd
-- rides the long lane widened (never narrowed: the callee takes a
-- long, the @emitFdReadUnsafe@ precedent at @Codegen.java:7129@);
-- the STATIC buffer passes straight through (the @emitH1Write@
-- precedent at @Codegen.java:7672@).
lowerWriteLit :: AstDoc -> ModuleRequest -> RefBodyAlt -> (AstBinder, AstBinder)
  -> Either String [FinishedMethod]
lowerWriteLit doc req alt (addrB, countB) = do
  base <- foreignPlacement req alt
  (_, rhs) <- maybe (Left "parked foreign write binding is absent from source")
    Right (foreignSource doc (rbaIdent alt))
  formals <- case rhs of
    AstClosure _ _ _ args _ _ _ -> Right args
    _ -> Left "parked foreign write binding is not a closure"
  checkForeignMetadata alt formals rhs
  infos <- foreignMethodInfos doc (rbaIdent alt) base
  let owner = foreignOwner doc
  env <- foreignSlotEnv formals
  entryLoads <- foreignEntryLoads env formals
  addrSlot <- maybe (Left "parked foreign slot environment disagrees with source")
    Right (lookup (binderIdent addrB) env)
  countSlot <- maybe (Left "parked foreign slot environment disagrees with source")
    Right (lookup (binderIdent countB) env)
  width <- bindersWidth [b | b <- formals, binderReps b /= []]
  let maxLocals = 2 + width
      code = entryLoads
        ++ [ FLdcLong 1
           , FLoadRef addrSlot
           , FLoadWord countSlot
           , FInvokeStatic fdWriteOps "write" "(JLjava/lang/Object;J)J"
           , FPop2
           , FLdcInt 2, FIReturn
           ]
  pure [FinishedMethod (rbaIdent alt) owner ("b" ++ show base) foreignDescriptor
    (mrDocHash req) (mrSrcHash req) maxLocals infos (FLabel ("b" ++ show base) : code)]

-- | Formal-fd write leaf (source @c_write@ shape): bank all three
-- formals, replay @FdWrite.write@ over the formal fd, narrow the
-- long result to the int lane, box it into @I#@ through the
-- established @Con$W1@ window (the @ModuleBoxedWordCall.hs:262@
-- precedent: module @cons@ row, 16 B charge, bank publish), and
-- return @RETURN@.
lowerWriteFormal :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> (AstBinder, AstBinder, AstBinder, AstBinder, AstBinder)
  -> Either String [FinishedMethod]
lowerWriteFormal doc req alt (fdB, bufB, countB, _, _) = do
  base <- foreignPlacement req alt
  (_, rhs) <- maybe (Left "parked foreign write binding is absent from source")
    Right (foreignSource doc (rbaIdent alt))
  formals <- case rhs of
    AstClosure _ _ _ args _ _ _ -> Right args
    _ -> Left "parked foreign write binding is not a closure"
  checkForeignMetadata alt formals rhs
  infos <- foreignMethodInfos doc (rbaIdent alt) base
  ctorIndex <- foreignBoxIndex doc req
  let owner = foreignOwner doc
  env <- foreignSlotEnv formals
  entryLoads <- foreignEntryLoads env formals
  fdSlot <- maybe (Left "parked foreign slot environment disagrees with source")
    Right (lookup (binderIdent fdB) env)
  bufSlot <- maybe (Left "parked foreign slot environment disagrees with source")
    Right (lookup (binderIdent bufB) env)
  countSlot <- maybe (Left "parked foreign slot environment disagrees with source")
    Right (lookup (binderIdent countB) env)
  width <- bindersWidth [b | b <- formals, binderReps b /= []]
  let scratchSlot = 2 + width
      boxSlot = scratchSlot + 2
      maxLocals = boxSlot + 1
      code = entryLoads
        ++ [ FLoadWord fdSlot
           , FLoadRef bufSlot
           , FLoadWord countSlot
           , FInvokeStatic fdWriteOps "write" "(JLjava/lang/Object;J)J"
           , FL2I, FI2L, FStoreWord scratchSlot
           , FNew "ghcjvm.rts.Con$W1", FDup
           , FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
           , FLdcInt ctorIndex, FArrayLoad
           , FLoadWord scratchSlot
           , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
           , FLoadRef 1, FLdcLong 16
           , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
           , FStoreRef boxSlot
           , FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
           , FLoadRef boxSlot, FArrayStore
           , FLdcInt 2, FIReturn
           ]
  pure [FinishedMethod (rbaIdent alt) owner ("b" ++ show base) foreignDescriptor
    (mrDocHash req) (mrSrcHash req) maxLocals infos (FLabel ("b" ++ show base) : code)]

-- | Two-address belch leaf (source @c_belch@ shape): bank the format
-- and message formals, replay the synchronous unsafe
-- @ErrorBelchOps.errorBelch2@ leg with the running fiber first for
-- the scheduler program-name prefix (the @emitErrorBelch@
-- precedent at @Codegen.java:6037@), publish the lifted @()@
-- worker the source tail returns, and return @RETURN@.
lowerBelchFormal :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> (AstBinder, AstBinder, AstIdent)
  -> Either String [FinishedMethod]
lowerBelchFormal doc req alt (fmtB, msgB, unitArg) = do
  base <- foreignPlacement req alt
  (_, rhs) <- maybe (Left "parked foreign belch binding is absent from source")
    Right (foreignSource doc (rbaIdent alt))
  formals <- case rhs of
    AstClosure _ _ _ args _ _ _ -> Right args
    _ -> Left "parked foreign belch binding is not a closure"
  checkForeignMetadata alt formals rhs
  infos <- foreignMethodInfos doc (rbaIdent alt) base
  let owner = foreignOwner doc
  env <- foreignSlotEnv formals
  entryLoads <- foreignEntryLoads env formals
  fmtSlot <- maybe (Left "parked foreign slot environment disagrees with source")
    Right (lookup (binderIdent fmtB) env)
  msgSlot <- maybe (Left "parked foreign slot environment disagrees with source")
    Right (lookup (binderIdent msgB) env)
  unitCode <- foreignUnitLoad req doc unitArg
  width <- bindersWidth [b | b <- formals, binderReps b /= []]
  let maxLocals = 2 + width
      code = entryLoads
        ++ [ FLoadRef 1
           , FLoadRef fmtSlot
           , FLoadRef msgSlot
           , FInvokeStatic belchOps "errorBelch2"
               "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"
           ]
        ++ [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0]
        ++ unitCode ++ [FArrayStore]
        ++ [FLdcInt 2, FIReturn]
  pure [FinishedMethod (rbaIdent alt) owner ("b" ++ show base) foreignDescriptor
    (mrDocHash req) (mrSrcHash req) maxLocals infos (FLabel ("b" ++ show base) : code)]

-- | Ready-marker belch leaf (source @emitReady@ shape): replay
-- @ErrorBelchOps.errorBelch2@ over the two source STATIC string
-- globals (format first, message second, distinct by proof) and
-- return @RETURN@ with nothing published (the tail is @VOID@).
lowerBelchReady :: AstDoc -> ModuleRequest -> RefBodyAlt -> (AstIdent, AstIdent)
  -> Either String [FinishedMethod]
lowerBelchReady doc req alt (fmtG, msgG) = do
  base <- foreignPlacement req alt
  (_, rhs) <- maybe (Left "parked foreign belch binding is absent from source")
    Right (foreignSource doc (rbaIdent alt))
  formals <- case rhs of
    AstClosure _ _ _ args _ _ _ -> Right args
    _ -> Left "parked foreign belch binding is not a closure"
  checkForeignMetadata alt formals rhs
  infos <- foreignMethodInfos doc (rbaIdent alt) base
  fmtCode <- foreignStringLoad req doc fmtG
  msgCode <- foreignStringLoad req doc msgG
  let owner = foreignOwner doc
      maxLocals = 2
      code = [FLoadRef 1] ++ fmtCode ++ msgCode
        ++ [ FInvokeStatic belchOps "errorBelch2"
               "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"
           , FLdcInt 2, FIReturn
           ]
  pure [FinishedMethod (rbaIdent alt) owner ("b" ++ show base) foreignDescriptor
    (mrDocHash req) (mrSrcHash req) maxLocals infos (FLabel ("b" ++ show base) : code)]

-- | The formal contract selects the role: the four contracts are
-- pairwise disjoint, so exactly one deep check runs and its
-- field-specific refusal propagates (wrong label\/conv\/arity\/reps
-- each refuse by name). Anything outside the four contracts fails
-- with the generic parked-prefixed shape refusal. Haskell binding
-- names never select a role.
data ForeignRole
  = RoleWriteLit
  | RoleWriteFormal
  | RoleBelchFormal
  | RoleBelchReady
  deriving (Eq, Show)

classifyForeignFormals :: [AstBinder] -> Either String ForeignRole
classifyForeignFormals args = case map binderReps args of
  [[AstRep "addr"], [AstRep "word"], []] -> Right RoleWriteLit
  [[AstRep "int"], [AstRep "addr"], [AstRep "word"], []] -> Right RoleWriteFormal
  [[AstRep "addr"], [AstRep "addr"], []] -> Right RoleBelchFormal
  [[]] -> Right RoleBelchReady
  _ -> Left "parked foreign input shape disagrees with the captured foreign program"

-- | The canonical seam: placement from the alternative, hashes from
-- the request, entry per foreign role.
lowerParkedForeignMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerParkedForeignMethods doc req alt = do
  (_, rhs) <- maybe (Left "parked foreign binding is absent from source")
    Right (foreignSource doc (rbaIdent alt))
  formals <- case rhs of
    AstClosure _ _ _ args _ _ _ -> Right args
    _ -> Left "parked foreign binding is not a closure"
  role <- classifyForeignFormals formals
  case role of
    RoleWriteLit -> do
      facts <- checkWriteLit doc (rbaIdent alt)
      lowerWriteLit doc req alt facts
    RoleWriteFormal -> do
      facts <- checkWriteFormal doc (rbaIdent alt)
      lowerWriteFormal doc req alt facts
    RoleBelchFormal -> do
      facts <- checkBelchFormal doc (rbaIdent alt)
      lowerBelchFormal doc req alt facts
    RoleBelchReady -> do
      facts <- checkBelchReady doc (rbaIdent alt)
      lowerBelchReady doc req alt facts

