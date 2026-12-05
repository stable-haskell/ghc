-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Real Main-document lowering for the captured @Main.jstg.json@
-- (same capture dir as @CatchStmEntry.jstg.json@, doc SHA
-- @00f3bcc630685bbb3d42604c818f23c47781f44d617afa0de25c290b2f248@).
--
-- The Main document contains NO primop sites ('mainPrimopOffenders' is
-- @[]@ on the capture: every body node is @app@\/@case@\/@let@\/@con@,
-- and the externals table declares only functions, thunks, the erased
-- @void#@ and constructor workers). Its @$wrun*$\/@run*@ wrappers are
-- cross-module @App@ nodes. This module lowers every family the source
-- plus the existing seams prove, and fails closed with an exact owed
-- message everywhere else. It never touches shared files, never
-- invents RTS APIs, and never weakens an existing refusal.
--
-- Real lowering (each binding gets a real method with a declared
-- FUNCTION info, validated formals\/spells\/labels, and a join
-- re-derivation gate through 'checkStmMainJoin'):
--
-- * @$wrunSuccess@, @$wrunDiscards@, @$wrunWrites@, @$wrunBypass@:
--   @KindWRunImport@ of @$wentrySuccess@, @$wentryHandlerDiscards@,
--   @$wentryHandlerWrites@, @$wentryRetryBypass@ respectively. A
--   saturated imported FUNCTION tail with two erased VOID formals and
--   Int result. The old closed REF-tail lane pins the exact ord-0
--   caller shape and declines the second erased formal, so this module
--   owns a NEW bounded native family ('lowerMainWRunImportMethod'):
--   full-arity caller proof (exactly the erased @void@ pair at ord 0
--   and 1), import identity plus the validated import declaration
--   (arity 1, @["void"]@ spells, @int@ result) and infos-table
--   position, and the already-defined tail-jump Info\/ABI: the exact
--   imports-window dispatch plus the @CONTINUE@ epilogue, using only
--   already-admitted triples, with no bank writes (both formals are
--   erased) and no Java-stack-carried Haskell state.
-- * @runSuccess@, @runDiscards@, @runWrites@, @runBypass@:
--   @KindRunForward@ of the matching @run*1@ continuation. The
--   lifted formal cannot ride the VOID-only lane, so this module owns
--   a second bounded family ('lowerMainRunForwardMethod'): the
--   single-reference parallel of the existing REF\/REF\/VOID forward
--   tail. The incoming lifted value rides @Fiber.r[0]@ through
--   unchanged (0W1R, mirroring the established ride-through
--   convention), dispatching through the owned @infos@ window at the
--   proven continuation entry. The callee must classify as a
--   @KindRunContinuation@ in the same document, so a forward can
--   never target an arbitrary global.
-- * @runSuccess1@, @runDiscards1@, @runWrites1@, @runBypass1@:
--   @KindRunContinuation@ of the matching @$wrun*@ worker. Real
--   two-level case continuations need explicit frames, so this module
--   owns a third bounded family
--   ('lowerMainRunContinuationMethods', proved by
--   'mainRunContProof'): entry pushes the outer-resume frame and
--   enters the lifted formal with @Abi.ENTER@; the outer resume pops
--   its frame, unboxes through the exact @Con$W1@ window and pushes
--   the inner-resume frame before entering the proven @$wrun*@
--   worker; the inner resume pops its frame and implements the result
--   combination as a proven direct tail (imported int-worker or owned
--   void-only jump). Saved payload is empty throughout: the outer
--   unboxed word and the case binders are dead across the suspension
--   (gated), so no Haskell state rides Java locals or frames across a
--   safe point. Frames use the exact verified @Fiber.reserve@ \/
--   @pushInfo@ \/ @popR@ \/ @reserveFailed@ windows with
--   reserve-before-push accounting; the STM-family @push@ triples are
--   named only where an STM action is entered (never
--   @CatchFrame.pushCompiled@ for STM shapes, which is the @catch#@
--   USER-exception geometry, not the STM child-transaction
--   geometry). The sat-let @I#@ rebox tail allocates the reboxed
--   object through the source-bound @cons@ window
--   ('lowerMainRunContinuationMethodsWith' with validated
--   'MainTables' from 'ModuleStmMainTables') and returns it with
--   @Abi.RETURN@. Anything the three tail shapes cannot carry (an
--   arithmetic or non-@I#@ constructor combination) fails closed
--   with 'owedRunContInnerMessage'.
-- * @main@: @KindMainTail@ of @main1@. Real lowering through the
--   existing R1 owned jump ('lowerMainTailMethod' delegates to
--   'ModuleRefTailLower.lowerRefTailMethod').
-- * @main6@: @KindMain6Import@ of @GHC.Internal.TopHandler.runMainIO1@
--   over the @main1@ operand. Real lowering through the existing R4
--   imported jump with a @Pap@ operand bank (same delegation).
-- * @:Main.main@: @KindMainTail@ of @main6@. Real lowering through
--   the existing R1 owned jump.
-- * @$wmain@: @KindWMainDriver@. The sequencing driver over the
--   four @$wrun*@ workers ('lowerMainWMainMethods', proved by
--   'mainWMainProof'): the entry pushes the first resume frame and
--   enters the first worker; each middle resume pops its frame and
--   its frame-saved words, saves its word into its own @Fiber.w@
--   bank lane, frame-preserves the live words and enters the next
--   worker; the final resume pops its frame and its frame-saved
--   words, saves its word, and dispatches the proven tail -- the
--   positional int-lane reload plus direct jump for
--   @WMainDirect@, or the lazy captured-closure print finale for
--   @WMainPrint@ (proved by 'mainPrintFinaleProof'): per level, the
--   worker resume allocates the level's outer @Thunk@ capturing the
--   worker word and enters the proven @hPutStr2@ import with it;
--   each @hPutStr2@ resume allocates the next level's outer @Thunk@
--   the same way; the entered outer @Thunk@ body allocates the
--   level's inner @Thunk@ and enters the proven
--   @unpackAppendCString#@ import; the entered inner @Thunk@ body
--   enters the proven @itos@ import. The driver never enters @itos@
--   or @unpackAppendCString#@ itself: the imported functions run
--   only when the @hPutStr2@ callee demands its string argument, so
--   a callee that ignores its lazy tail never enters the raising
--   inner closure. Eagerly calling the print functions in the driver
--   would be a strictness bug (round-4 correction); the proof and
--   the lowering below keep the source laziness instead.
-- * @main1@: @KindMain1Unit@. Unit case over the @$wmain@
--   application ('lowerMainMain1Methods', proved by
--   'mainMain1Proof'): the entry pushes the resume frame and enters
--   the proven driver; the resume pops its frame and implements the
--   proven direct tail, or allocates the source-declared nullary
--   constructor through the source-bound @cons@ window
--   ('lowerMainMain1MethodsWith' with 'MainTables') and returns it
--   with @Abi.RETURN@.
--
-- Fail-closed (exact current messages, kept byte-identical):
--
-- * @main5@, @main4@, @main3@, @main2@, @$trModule2@, @$trModule4@:
--   @KindStringStatic@. Address-bytes statics; facts only, never a
--   method ('owedStringStaticMessage').
-- * @$trModule3@, @$trModule1@, @$trModule@: @KindTrNameCon@ \/
--   @KindModuleCon@. Constructor statics; facts only, never a
--   dispatch ('owedConStaticMessage').
-- * @$wmain@ with a final tail outside the direct-tail and
--   print-finale shapes: the driver nest over the @$wrun*@ workers
--   lowers, but the combination is unhandled, so it fails closed
--   with 'owedWMainMessage'.
-- * @main1@ outside the direct-tail and nullary-rebuild shapes:
--   fails closed with 'owedMain1Message'.
--
-- Root binding decisions applied here (mandatory): value results ride
-- @Fiber.w[0]@ as signed64 with dispatcher status @Abi.RETURN=2@
-- (never the Haskell value as the JVM status); the tail jumps below
-- return @Abi.CONTINUE=0@; the local enter returns @Abi.ENTER=1@
-- with the closure in @Fiber.r[0]@. No generated method carries a
-- raw @push@ without its reserve, and no resume carries a reserve
-- without its pops: the validator's entry\/resume role gates pin
-- both shapes.
{-
SEAM-PROPOSAL (plain text; the parent\/Root applies it to shared files;
this module applies nothing itself).

1. Produce dispatch (native-hs\/plan\/ModuleProduce.hs, guard
chain beside the catchRetryAppShape line; import ModuleStmMainLower
(mainWRunImportShape, mainRunForwardShape, mainRunContinuationShape,
mainWRunCallee, mainRunContProof, owedWRunFormalsMessage,
owedRunForwardMessage, owedRunContinuationMessage,
owedRunContInnerMessage)):

      else if mainWRunImportShape doc ident then assembleMainWRunImport ident entryGlobal blockGlobals
      else if mainRunForwardShape doc ident then assembleMainRunForward ident entryGlobal blockGlobals
      else if mainRunContinuationShape doc ident then assembleMainRunContinuation ident entryGlobal blockGlobals

   Assemblers (beside assembleStmRetryAlt; the shape predicates are
   already classified, so each assembler only resolves its proof and
   records the body alternative for the Envelope lowering below;
   anything unprovable refuses loudly instead of falling into the
   generic closure path):

    assembleMainWRunImport ident_ label labels = do
      unless (labels == [label]) (Left "STM Main $wrun placement disagrees with source")
      callee <- case mainWRunCallee doc ident_ of
        Right callee -> Right callee
        Left why -> Left ("internal: STM Main $wrun lacks its import proof: " ++ why)
      let binding = ModuleBinding ident_ LM.KindFunction (Just label) (Just 2)
            (Just ["void", "void"]) (Just ["int"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info") ["void", "void"] [] Nothing))
          alt = RefBodyAlt ident_ label Function 2 (fromInteger label) [] [] ["void", "void"] ["int"]
      pure (ident_, binding, Nothing, Just alt)

   assembleMainRunForward is identical with arity 2, spells
   ["lifted", "void"], refs [contKey] (from the KindRunForward
   payload of mainRunForwardShape's classification) and result
   ["lifted"]. assembleMainRunContinuation records the entry
   alternative only (arity 2, spells ["lifted","void"], refs [],
   result ["lifted"]); the two resume rows are coordinator-placed
   decls (see 2), never Produce bindings. A $wrun-shaped item whose
   import proof fails, or a forward\/continuation whose proof fails,
   refuses with its exact owed message at once.

   The @main@\/@main6@\/@:Main.main@ tails need NO new Produce
   wiring provided the existing refBodyShape\/refForwardShape probes
   already select them; the parent confirms this by running the
   producer probe over @Main.jstg.json@.

2. Envelope collection\/assembly gates
(native-hs\/plan\/ModuleEnvelope.hs and, for the attempt
helper, native-hs\/plan\/ModuleRefTailJoin.hs; import
ModuleStmMainLower (mainBindingItem, mainWRunImportShape,
mainRunForwardShape, mainRunContinuationShape,
lowerMainBindingMethod, checkStmMainJoin, mainResumeOuterKey,
mainResumeInnerKey)):

   New attempt beside refTailAttempt (same engagement taxonomy:
   Nothing when the lane does not engage, Either RefJoinRefusal
   inside, so integrity contradictions never degrade to a silent
   fallback):

    mainAttempt doc imports statics entries (ident, labelNum, infos) docHash srcHash =
      case mainBindingItem doc ident of
        Nothing -> Nothing
        Just item -> pure $ do
          agreeStaticKinds doc imports statics
          entryDecl <- case refDeclFor ident labelNum infos of
            Just decl -> Right decl
            Nothing -> Left (RefJoinContradiction ("STM Main entry placement disagrees with source block allocation: "
              ++ LM.prettyIdentity ident))
          extraDecls <- mainExtraDecls doc entries ident
          let ctx = refBuildContext imports statics (entryDecl : extraDecls)
          case lowerMainBindingMethod ctx docHash srcHash doc item of
            Right methods -> Right methods
            Left why -> Left (classifyMainJoin why)

   where mainExtraDecls resolves, through refDeclFor over the
   placed entries triples, exactly the decls the lowering verifies:
   for a wrapper the $wrun callee is import-resolved (no extra
   decl); for a forward the continuation entry decl; for a
   continuation the $wrun worker entry decl, the tail-target entry
   decl (owned-tail shape only), and the two resume decls keyed by
   (mainResumeOuterKey ident) and (mainResumeInnerKey ident). The
   coordinator places, per lowered binding: the entry FUNCTION
   MethodInfo named "b<L>" (formal arity 2, caller label L), and
   for continuations additionally two ReturnPoint MethodInfos under
   the role-key identities at info-index entry+1\/+2 with formal
   arity 1. Every decl is verified, never guessed: a missing or
   disagreeing row refuses with its precise message. Owed items
   (@$wmain@, @main1@, constructor and string statics) carry no
   body alternative because Produce refuses them.

   helperLowerOne and helperLowerOrdinary, beside the
   refTailAttempt\/refForwardTailAttempt guards (library and
   collection routes alike):

    Nothing | mainWRunImportShape doc ident || mainRunForwardShape doc ident
            || mainRunContinuationShape doc ident ->
      case mainAttempt doc (mrImports req) (mrStatics req) placedTriples entryTriple docHash srcHash of
        Just (Right mainMethods) -> Right mainMethods
        Just (Left (RefScopeDecline why)) -> Left (UnsupportedShape why)
        Just (Left (RefJoinContradiction why)) -> Left (InvalidDocument why)
        Nothing -> Left (InvalidDocument ("library STM Main entry does not engage: " ++ LM.prettyIdentity ident))

   (classifyMainJoin maps lowering refusals to the join taxonomy:
   unprovable-source refusals to RefScopeDecline, placement and
   declaration disagreements to RefJoinContradiction; the parent
   owns that mapping.) The @main@\/@main6@\/@:Main.main@ tails need
   NO new wiring provided the existing refBodyShape\/refForwardShape
   probes already select them; the parent confirms this by running
   the producer probe over @Main.jstg.json@.

   Caller (collection join; parent places exactly): beside the
   method-equality gate that compares re-derived methods, add:

      case checkStmMainJoin docCtx docHash srcHash doc item suppliedMethod of
        Right () -> Right ()
        Left why -> Left (InvalidDocument ("library STM Main join contradicts its source shape: " ++ why))

   where docCtx is the coordinator-derived RefContext the attempt
   builds and item is the mainBindingItem the attempt engaged.
   using ModuleStmMainLower.checkStmMainJoin. The join re-derives
   the full method list (singletons and triples alike) and demands
   the supplied method equal one re-derived member, so a
   caller-supplied method can never slip in uncompared.

3. Validator (native-hs\/plan\/FinishedMethod.hs; Root review):
no new admissions. The new families use only pre-existing
vocabulary: module @infos@\/@imports@ windows, @Fiber.reserve@ \/
@reserveCurrentSegment@ \/ @pushInfo@ \/ @popR@ \/ @reserveFailed@,
the @Con$W1@ unbox window, and the @CONTINUE@\/@ENTER@ epilogues.
No @Pap@, no frame-push static, no @Apply@, no allocation appears
in any Main method.

4. Makefile: no change. The existing native-stm-main-lower-check
targets already build native-hs\/plan\/ModuleStmMainLowerCheck.hs
with the exact -i closure this module keeps (plan-model,
jstg, link-metadata); the rewritten check file
keeps the same Main module name and file path.

5. Round-2 additions (rebox, driver, unit; same files as above).

New module native-hs\/plan\/ModuleStmMainContext.hs (owned
ModuleStmMain* prefix; leaf imports: Jstg.Ast, LinkMetadata only):

  mkMainContext :: AstDoc -> [LM.Constructor] -> Either String MainContext
  mainContextConIndex :: MainContext -> AstIdent -> [String] -> Either String Int

The parent passes @mrConstructors req@. @MainContext@ is opaque:
the agreement (request rows equal source rows in order\/identity\/
tag\/field-layout) is proved at construction; lowering resolves
only the @cons[]@ index of a source-declared constructor identity
with exactly the expected field representations.

Produce dispatch (same guard chain; import ModuleStmMainLower
(mainWMainShape, mainMain1Shape) beside the existing shape
imports). No new Produce alternatives: the driver entry carries a
body alternative with refs [worker1..workerN] (the proven level
workers in nest order), result [] and spells ["void"]; each resume
row is coordinator-placed (see below), never a Produce binding.
The @main1@ entry carries a body alternative with refs [driver],
result ["lifted"] and spells ["void"]; its resume row is
coordinator-placed. Rebox and unit-rebuild tails need no Produce
rows (the @cons@ index resolves through 'MainContext').

Envelope collection\/assembly gates (same attempt helper, extended
engagement): beside the existing wrapper\/forward\/continuation
guards, engage 'mainWMainShape' and 'mainMain1Shape' through the
same 'mainAttempt' (which now dispatches through
'lowerMainBindingMethod'), and engage rebox\/rebuild items through
a tables attempt taking the validated 'MainContext':

  mainAttemptWith ctx mctx docHash srcHash doc item =
    case mainBindingItem doc ident of ... lowerMainBindingMethodWith ...

where 'mainExtraDecls' additionally resolves, through refDeclFor
over the placed entries triples: for a driver, the worker entry
decls plus the per-level resume decls keyed by
(mainDriverResumeKey ident level) at info-index entry+level for
levels 1..N; for a unit continuation, the driver entry decl plus
the resume decl keyed by (mainMain1ResumeKey ident) at info-index
entry+1. The coordinator places, per lowered binding: the entry
FUNCTION MethodInfo, and for drivers N ReturnPoint rows, for
@main1@ one ReturnPoint row, under the role-key identities with
formal arity 1. The With attempt maps refusals through the same
'classifyMainJoin' taxonomy.

Caller (collection join): beside the existing gate, add the With
gate for table-needing items:

  case checkStmMainJoinWith docCtx mctx docHash srcHash doc item suppliedMethod of ...

Validator: the new families use only pre-existing vocabulary plus
the two constructor-allocation windows the generic validator
already admits from the typed constructor table (Con$W1
(Info;J)V and Con$C0 (Info;)V with the pinned charges and the
r[0] root): module @infos@\/@imports@\/@cons@ windows,
@Fiber.reserve@\/@reserveCurrentSegment@\/@pushInfo@\/@popR@\/
@reserveFailed@, the @Con$W1@ unbox window, the @w@-bank
save\/reload windows, AllocationCharge, and the
@CONTINUE@\/@ENTER@\/@RETURN@ epilogues.

6. Round-4 correction (captured lazy print closures; same files
as above; ModuleStmMainContext needs no code change -- the print
finale allocates through the Thunk window, never through @cons@).

The delivered round-3 lowering was strictly wrong: it replaced the
source updatable\/single-entry sat closures with eager compiled
calls, so the first imported function ran even when the second
ignored its lazy tail. The corrected lowering allocates true
captured closures and never enters them in the driver: per print
level, one updatable outer @Thunk@ capturing the worker word (on
entry: allocate the inner @Thunk@, tail-call @unpackAppendCString#@
with the prefix static and the inner thunk) and one single-entry
inner @Thunk@ capturing the same word (on entry: tail-call @itos@
with the captured word and the @[]@ static). The @hPutStr2@ caller
receives the outer thunk unentered, exactly as the source case
scrutinizes the @hPutStr2@ application over the sat.

Produce dispatch (same guard chain; no new Produce alternatives):
the driver entry keeps its body alternative with refs
[worker1..workerN], result [] and spells ["void"]; each worker
resume row and each print row below is coordinator-placed, never a
Produce binding. The print sat closures need no Produce rows (they
lower to captured-word @Thunk@ allocations through the @infos@
window, never to bindings).

Envelope collection\/assembly gates (same attempt helper, extended
engagement): 'mainWMainShape' already engages; extend
'mainExtraDecls' to resolve, through refDeclFor over the placed
entries triples, exactly the decls the corrected print lowering
verifies: for a print driver with N workers, the N worker entry
decls, the N worker resume decls keyed by (mainDriverResumeKey
ident level) at info-index entry+level, and 3 print rows per level
at info-index entry+N+3*(level-1)+{1,2,3}:
  +1 the outer THUNK row keyed by (mainPrintThunkKey ident level
     "outer"): ridKind THUNK, ridArity 0 (the closure takes no
     formals), info row @MethodInfo idx Thunk label 1 1 0 1 0 True@
     (one captured word in, saved, full-width);
  +2 the inner THUNK row keyed by (mainPrintThunkKey ident level
     "inner"): same capture geometry as the outer row;
  +3 the hput ReturnPoint row keyed by (mainPrintResumeKey ident
     level "hput"): ridKind ReturnPoint, ridArity 1, info row
     @MethodInfo idx ReturnPoint label 1 0 1 savedW 0 False@ with
     savedW = N-i for level i<N (the words the CURRENT frame
     carries: the predecessor pushed [i+1..N] and this resume pops
     exactly those; the reserve for the NEXT frame stays N-i-1 for
     the kept [i+2..N]) and savedW = 0 for the last level (N-N).
The old "unpack"\/"next" role keys are retired: no method files
them anymore. The coordinator files each THUNK row through
'Info.thunkBlock' with (wordArgs=1, refArgs=0, wordSlots=1,
refSlots=0, captureWordsFullWidth=True). The With attempt is
unchanged (print lowering needs no constructor table).

Caller (request tables; the parent passes from existing tables and
owns all shared wiring): beside the worker import decls, the print
lowering resolves through rcImportDecls\/rcImportInfos the three
print-call import declarations with their exact contracts --
@itos@ (arity 2, ["int","lifted"], result ["lifted"]),
@unpackAppendCString#@ (arity 2, ["addr","lifted"], result
["lifted"]), @hPutStr2@ (arity 4,
["lifted","lifted","lifted","void"], result ["lifted"]) -- and
through rcStatics\/rcStaticKinds the value slots for the @[]@ nil,
the @stdout@ thunk and the @True@ flag (lifted-compatible
evaluated-value kinds) plus one address-bytes slot per level prefix
string. Callee selection is by declared import
identity\/functionality\/arity\/arg\/result contract only
('printImportFun' over the document externals table plus
'importedFunctionKeys' membership and the 'requirePrintImport'
arg\/result gates): no unit, module or name spelling selects this
lane, so a renamed helper module lowers identically; fixture names
label diagnostics only. Every decl, position, slot and kind is
verified, never guessed: a missing or disagreeing row refuses with
its precise print message.

Validator (native-hs\/plan\/FinishedMethod.hs; Root review):
one bounded admission beside the untouched closed-THUNK0 rule in
'checkPrivateThunkWindows'. Admit exactly:
  (a) the captured-word @Thunk@ allocation window (the
      'allocCaptureThunk' shape: one scratch word-bank stage, the
      @HeapClosureOps.captureWords@\/@captureRefs@ prefix copies
      with counts (1, 0) into method locals, @FNew Thunk@\/@FDup@,
      the owned @infos@ window at the level's outer\/inner THUNK
      index, @FLoadRef@ of both temp arrays, the @Thunk.<init>@
      call with the captured-array descriptor, @FStoreRef@ to the
      method local), in the worker resume, in each non-last hput
      resume, and in each outer thunk body -- and only there;
  (b) the private-body transfer windows: the outer body (thunk
      allocation at the inner index, prefix static to @r[0]@, inner
      thunk to @r[1]@, @imports@ dispatch at the unpack position,
      @CONTINUE@) and the inner body (@[]@ static to @r[0]@ with
      the captured word already staged in @w[0]@ by the RTS ENTER,
      @imports@ dispatch at the itos position, @CONTINUE@), each
      with no reserve, no push, no pop, max_locals 2 for the inner
      body and 5 where an allocation lands;
  (c) the captured THUNK info rows from the coordinator table:
      kind THUNK, formal arity 1, incoming (1, 0), saved (1, 0),
      full-width True; the hput resume rows keep the existing
      ReturnPoint shape with the truthful savedW above;
  (d) the two @HeapClosureOps@ prefix-copy triples in
      'admittedStatics' (they are real RTS methods the lexical
      slice already pins through its contextual window; Main
      methods need the triples listed to pass the generic gate).
Java: no change ('Thunk(Info,long[],Object[])' staging into
@f.w@\/@f.r[0]@ on ENTER plus the @ThunkUpdate@ frame already
exist). No Apply, no Pap, no Java-local unique state across any
bounce: every suspension still crosses on explicit frame words
plus the pushed resume.

7. Round-5 correction (print @savedW@ geometry; this module only).
The non-last @hPutStr2@ resume MethodInfo @savedW@ was @N-i-1@
(the NEXT frame's kept count) but the resume pops the CURRENT
frame's @N-i@ words (@live = [i+1..N]@), so an async unwind
through 'Fiber.popFrameSlots'\/'snapAndPop' (which read
'Info.wordSlots') would misread the stack. Fixed here to
@savedW = N-i@; the reserve for the next frame stays @N-i-1@
and every other family (driver mid\/final, worker final) already
carried its current-frame count. PROPOSED PARENT PATCH (parent
applies to shared\/coordinator files; this module applies
nothing itself): in the coordinator-placed print rows and any
parent-side expected-'MethodInfo' pins for (@$wmain@, hput @i@,
@i<N@), change the hput ReturnPoint @savedW@ from @N-i-1@ to
@N-i@; leave the placement (entry @FUNCTION@ plus @N@ resumes
plus @3N@ print rows at entry+N+3*(i-1)+{1,2,3}), the reserve
counts (@N-i-1@ for the next frame, none for the last), the
driver @N+1@ info-slot discipline, the @main1@ @2@-slot (entry
plus resume) discipline and the THUNK rows (saved (1, 0))
unchanged. No shared Produce\/Envelope\/Collection\/
FinishedMethod\/Java edits in this change.

8. Round-6 correction (real-table constructor agreement; this module
plus the new owned helper native-hs\/plan\/ModuleStmMainTables.hs).
The production Main capture declares eight constructor rows, two of
which -- @(##)@ and @MkSolo#@ -- decode as @UnboxedLayout "tuple"@
(they carry no field representations and no runtime value). The strict
'ModuleStmMainContext.mkMainContext' agreement maps every source row
and refuses unboxed layouts, so it can never agree with the real
document: the four real @run*1@ sat-let rebox tails and the real
@main1@ @()@ rebuild (every one proved above) stayed owed on the
table-free entry points with the tables messages. The new leaf helper
'ModuleStmMainTables' proves the same agreement over the source
BOXED rows only (order\/identity\/tag\/field-layout, exactly as
before): unboxed rows are skipped because they are never
@cons@-allocated (the coordinator request 'LM.Constructor' row
carries only an identity, a tag and field representations, so the
request table can never represent them). The @With@ entry points
below now take 'MainTables'; every other family, every emitted
method and every owed refusal is unchanged. PROPOSED PARENT PATCH
(parent applies to shared\/coordinator files; this module applies
nothing itself): (a) in 'ModuleRefTailJoin.mainAttempt' (and the
matching 'ModuleEnvelope' collection join gate), thread the request
constructors (@mrConstructors req@) through
'ModuleStmMainTables.mkMainTables' over the source document and
dispatch every engaged Main item through
'lowerMainBindingMethodWith'\/'checkStmMainJoinWith' with the
resulting tables (mapping a tables-agreement failure to
'RefJoinContradiction'); the table-free entry points stay for
table-free shapes but the real rebox\/rebuild tails need the tables
path. The @With@ migration renames no function and changes no
emitted method and no owed refusal; only the two tables-guidance
messages ('mainReboxTablesMessage', 'mainMain1TablesMessage') now
name the tables module the @With@ entry points take. (b) In
'ModuleRefTailJoin.mainExtraDecls', the @KindMain1Unit@
branch must additionally prove 'mainMain1Proof' and resolve the
proven driver entry decl through @placedDecl@ (returning
@[driverDecl, resumeDecl]@ in document order): 'lowerMainMain1General'
requires the driver decl, so the real @main1@ fails without it even
on the tables path. No other shared edits: Produce skeletons and
alternatives ('assembleMainWMainDriver', 'assembleMainMain1'), the
'FinishedMethod' vocabulary and the Java RTS are unchanged, and the
new helper needs no Makefile change (the existing
@native-stm-main-lower-check-build@ target follows imports with
@--make@ under the same @-i@ closure).
-}
module ModuleStmMainLower
  ( MainBindingKind (..)
  , classifyMainBinding
  , mainWRunImportShape
  , mainRunForwardShape
  , mainRunContinuationShape
  , mainWMainShape
  , mainMain1Shape
  , mainTailShape
  , mainBindingItem
  , mainDocumentHasNoPrimops
  , mainPrimopOffenders
  , mainWRunCallee
  , mainResumeOuterKey
  , mainResumeInnerKey
  , MainContTail (..)
  , MainRunContProof (..)
  , mainRunContProof
  , MainWMainProof (..)
  , MainWMainTail (..)
  , MainPrintLevel (..)
  , MainPrintFinale (..)
  , mainWMainProof
  , mainWMainWorkerRefs
  , docWRunWorkerKeys
  , mainPrintFinaleProof
  , mainDriverResumeKey
  , mainPrintResumeKey
  , mainPrintThunkKey
  , printCallImportContracts
  , printValueStaticKeys
  , MainMain1Proof (..)
  , MainMain1Tail (..)
  , mainMain1Proof
  , mainMain1ResumeKey
  , lowerMainTailMethod
  , lowerMainWRunImportMethod
  , lowerMainRunForwardMethod
  , lowerMainRunContinuationMethods
  , lowerMainRunContinuationMethodsWith
  , lowerMainWMainMethods
  , lowerMainMain1Methods
  , lowerMainMain1MethodsWith
  , lowerMainBindingMethod
  , lowerMainBindingMethodWith
  , checkStmMainJoin
  , checkStmMainJoinWith
  , mainReboxTablesMessage
  , mainMain1TablesMessage
  , owedWRunFormalsMessage
  , owedRunForwardMessage
  , owedRunContinuationMessage
  , owedRunContInnerMessage
  , owedWMainMessage
  , owedMain1Message
  , owedConStaticMessage
  , owedStringStaticMessage
  , ordNubOn
  , ordNubLastOn
  ) where

import Control.Monad (unless)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import ModuleStmMainTables
  ( MainTables
  , mainTablesConIndex
  )
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function, ReturnPoint, Thunk)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (AlgAlt)
  , AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstConstructor (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstExternal (AstExternal)
  , AstIdent (..)
  , AstItem (..)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (..)
  , AstTycon (..)
  , ConstructorLayout (..)
  , Entity (..)
  , astExternals
  , astItems
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  , identName
  )
import ModuleRefTailLower
  ( RefContext (..)
  , RefInfoDecl (..)
  , RefStaticKind (..)
  , lowerRefTailMethod
  , validateRefContext
  )

-- | Every Main-document binding family in the capture. Import-wrapper,
-- forward and continuation constructors carry the resolved target
-- identity the lowering must agree against; driver\/unit\/static
-- constructors carry facts only.
data MainBindingKind
  = KindStringStatic
  | KindTrNameCon
  | KindModuleCon
  | KindWRunImport LM.Identity
  | KindRunForward LM.Identity
  | KindRunContinuation LM.Identity
  | KindWMainDriver
  | KindMain1Unit
  | KindMainTail LM.Identity
  | KindMain6Import LM.Identity LM.Identity
  deriving (Eq, Show)

-- | Recognize a @$wrun*@ import wrapper by its full inventory identity.
-- Generated names play no role in selecting or validating this lane.
mainWRunImportShape :: AstDoc -> LM.Identity -> Bool
mainWRunImportShape doc wanted = case classifyMainBinding doc wanted of
  Right (KindWRunImport _) -> True
  _ -> False

-- | Recognize a @run*@ forward by its full inventory identity.
mainRunForwardShape :: AstDoc -> LM.Identity -> Bool
mainRunForwardShape doc wanted = case classifyMainBinding doc wanted of
  Right (KindRunForward _) -> True
  _ -> False

-- | Recognize a @run*1@ case continuation by its full inventory
-- identity. Engagement additionally requires the continued worker to
-- carry the wrapper header: a self-recursive loop (or any case nest
-- with no proven wrapper to suspend on) keeps the header verdict but
-- never engages dispatch, so unrelated families keep their own route.
mainRunContinuationShape :: AstDoc -> LM.Identity -> Bool
mainRunContinuationShape doc wanted = case classifyMainBinding doc wanted of
  Right (KindRunContinuation worker) -> case classifyMainBinding doc worker of
    Right (KindWRunImport _) -> True
    _ -> False
  _ -> False

-- | Recognize a sequencing-driver body by its full inventory
-- identity. Generated names play no role in selecting this lane.
mainWMainShape :: AstDoc -> LM.Identity -> Bool
mainWMainShape doc wanted = case classifyMainBinding doc wanted of
  Right KindWMainDriver -> True
  _ -> False

-- | Recognize a unit-continuation body by its full inventory
-- identity. Generated names play no role in selecting this lane.
-- Engagement additionally requires the cased driver to carry the
-- driver header: a unit case over a non-driver (including the
-- bad-driver fragment the proof refuses with its owed message) keeps
-- the header verdict but never engages dispatch, so unrelated
-- families keep their own route.
mainMain1Shape :: AstDoc -> LM.Identity -> Bool
mainMain1Shape doc wanted = case classifyMainBinding doc wanted of
  Right KindMain1Unit -> case unitDriverFun doc wanted of
    Just fun -> case bindingIdentity fun of
      Just key
        | LM.identUnit key == astUnit doc
        , LM.identModule key == astModule doc ->
            classifyMainBinding doc key == Right KindWMainDriver
      _ -> False
    Nothing -> False
  _ -> False

-- | The driver application a unit continuation cases on, header-only:
-- the scrutinee function of the unit case. 'Nothing' when the bound
-- item lacks the unit spine (classification already refused it).
unitDriverFun :: AstDoc -> LM.Identity -> Maybe AstIdent
unitDriverFun doc wanted = case mainBindingItem doc wanted of
  Just (AstBindGroup False [AstBind _ (AstClosure _ _ _ [_] (AstCase (AstApp fun _) _ _ _) _ _)]) ->
    Just fun
  _ -> Nothing

-- | Recognize an implemented Main tail (@main@, @main6@, @:Main.main@)
-- by its full inventory identity.
mainTailShape :: AstDoc -> LM.Identity -> Bool
mainTailShape doc wanted = case classifyMainBinding doc wanted of
  Right (KindMainTail _) -> True
  Right (KindMain6Import _ _) -> True
  _ -> False

-- | The wanted identity names a top-level value of the Main document.
-- The @:Main@ program-entry module is admitted beside @Main@: the
-- capture declares @:Main.main@ there and the existing tail lane does
-- not gate the caller module.
inMainInventory :: AstDoc -> LM.Identity -> Bool
inMainInventory doc wanted =
  LM.identEntity wanted == "binding"
  && LM.identUnit wanted == astUnit doc
  && (LM.identModule wanted == astModule doc
    || LM.identModule wanted == (":" ++ astModule doc))
  && LM.identNs wanted == "v"
  && not (null (LM.identName wanted))

-- | A top-level value identity from a binding position.
bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name _ ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) Nothing)
bindingIdentity _ = Nothing

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted void operand.
voidPrimIdentity :: AstIdent
voidPrimIdentity =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | The exact erased @VOID@ formal at ordinal 0: a local @void@
-- binding carrying no representations. This is the representation
-- pin the existing REF lane uses; the new @$wrun*@ family pins the
-- exact pair below instead of weakening this gate.
voidFormal0 :: AstIdent
voidFormal0 =
  AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

-- | The exact erased @VOID@ formal at ordinal 1: the second half of
-- the new @$wrun*@ caller-formals pin.
voidFormal1 :: AstIdent
voidFormal1 =
  AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 1)

-- | An erased local void formal: a local @v@-namespace binder with no
-- representations. Any ordinal in range is admitted here: the
-- classification below is deliberately more lenient than the
-- lowering gates, which pin exact ordinals where the old lane does.
isErasedFormal :: AstBinder -> Bool
isErasedFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && ordInRange ordinal
  _ -> False

-- | A local @v@-namespace lifted binder.
isLiftedLocal :: AstBinder -> Bool
isLiftedLocal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "lifted"] && ordInRange ordinal
  _ -> False

-- | A local @v@-namespace int binder: an unboxed word field.
isIntBinder :: AstBinder -> Bool
isIntBinder (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name Nothing ordinal ->
    not (null name) && reps == [AstRep "int"] && ordInRange ordinal
  _ -> False

-- | The exact single erased @VOID@ formal: name @void@ at ord 0 with
-- no representations and no export flag. Mirrors the old lane's
-- caller pin for the one-formal families.
isExactVoid :: AstBinder -> Bool
isExactVoid (AstBinder ident reps exported) =
  ident == voidFormal0 && null reps && exported == Nothing

-- | The exact erased @VOID@ pair: @void@ at ord 0 and @void@ at ord
-- 1, in order. This is the new bounded pin that distinguishes the
-- @$wrun*@ family from the old ord-0-only lane.
isExactVoidPair :: AstBinder -> AstBinder -> Bool
isExactVoidPair f0 f1 =
  binderIdent f0 == voidFormal0 && null (binderReps f0) && binderExported f0 == Nothing
  && binderIdent f1 == voidFormal1 && null (binderReps f1) && binderExported f1 == Nothing

ordInRange :: Maybe Integer -> Bool
ordInRange Nothing = True
ordInRange (Just n) = 0 <= n && n <= 2147483647

-- | Every document item mentioning the wanted identity.
mainBindingMatches :: AstDoc -> LM.Identity -> [AstItem]
mainBindingMatches doc wanted = filter mentions (astItems doc)
  where
    mentions (AstBindGroup _ binds) =
      any (\(AstBind b _) -> bindingIdentity (binderIdent b) == Just wanted) binds
    mentions (AstString binder _) =
      bindingIdentity (binderIdent binder) == Just wanted

-- | The first document item mentioning the wanted identity, if any.
-- Callers that need uniqueness use 'classifyMainBinding' (or the
-- lowering entry points, which refuse duplicates) instead.
mainBindingItem :: AstDoc -> LM.Identity -> Maybe AstItem
mainBindingItem doc wanted = case mainBindingMatches doc wanted of
  (item : _) -> Just item
  [] -> Nothing

-- | The document externals declared as function values, by full
-- identity: the import territory every wrapper callee must resolve
-- through (the same membership gate the existing R4 lane applies
-- before its import-declaration lookup).
importedFunctionKeys :: AstDoc -> [LM.Identity]
importedFunctionKeys doc =
  [ key
  | AstExternal ident _ lf _ _ _ <- astExternals doc
  , lf == "function"
  , Just key <- [bindingIdentity ident]
  ]

-- | Every applied function identity occurring anywhere in a body,
-- including inside nested lets and case alternatives.
collectAppFuns :: AstExpr -> [AstIdent]
collectAppFuns expr = case expr of
  AstApp fun _ -> [fun]
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstOp _ _ _ _ -> []
  AstCase scrut _ _ alts ->
    collectAppFuns scrut ++ concatMap collectAltAppFuns alts
  AstLet _ binds body ->
    concatMap collectBindAppFuns binds ++ collectAppFuns body
  AstLetNoEscape _ binds body ->
    concatMap collectBindAppFuns binds ++ collectAppFuns body
  AstTick _ body -> collectAppFuns body

collectAltAppFuns :: AstAlt -> [AstIdent]
collectAltAppFuns (AstAlt _ _ rhs) = collectAppFuns rhs

collectBindAppFuns :: AstBind -> [AstIdent]
collectBindAppFuns (AstBind _ rhs) = rhsAppFuns rhs

rhsAppFuns :: AstRhs -> [AstIdent]
rhsAppFuns (AstClosure _ _ _ _ body _ _) = collectAppFuns body
rhsAppFuns (AstConRhs _ _ _ _) = []

-- | Owned Main-module globals applied anywhere in a body, in
-- occurrence order: the worker set a continuation scrutinizes.
mainGlobalApps :: AstDoc -> AstExpr -> [LM.Identity]
mainGlobalApps doc expr =
  [ key
  | fun <- collectAppFuns expr
  , Just key <- [bindingIdentity fun]
  , LM.identUnit key == astUnit doc
  , LM.identModule key == astModule doc
  ]

-- | A scrutinee head applying an owned Main global: the suspension
-- shape a continuation parks on. Compared on full inventory identity
-- (unit and module of this document), never a bare name, so an
-- imported call or a local variable never selects this lane.
isOwnedScrutinee :: AstDoc -> AstIdent -> Bool
isOwnedScrutinee doc fun = case bindingIdentity fun of
  Just key -> LM.identUnit key == astUnit doc && LM.identModule key == astModule doc
  Nothing -> False

-- | Every case-scrutinee head function in a body, outermost first: the
-- suspension points a continuation parks on. Recurses through
-- scrutinees, alternatives, lets and ticks; applications contribute
-- only their own heads, never their arguments.
caseScrutineeFuns :: AstExpr -> [AstIdent]
caseScrutineeFuns expr = case expr of
  AstApp _ _ -> []
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstOp _ _ _ _ -> []
  AstCase scrut _ _ alts ->
    scrutHead scrut ++ caseScrutineeFuns scrut ++ concatMap altFuns alts
  AstLet _ binds body ->
    concatMap (rhsFuns . unBind) binds ++ caseScrutineeFuns body
  AstLetNoEscape _ binds body ->
    concatMap (rhsFuns . unBind) binds ++ caseScrutineeFuns body
  AstTick _ body -> caseScrutineeFuns body
  where
    scrutHead (AstApp fun _) = [fun]
    scrutHead _ = []
    altFuns (AstAlt _ _ rhs) = caseScrutineeFuns rhs
    unBind (AstBind _ rhs) = rhs
    rhsFuns (AstClosure _ _ _ _ body _ _) = caseScrutineeFuns body
    rhsFuns (AstConRhs _ _ _ _) = []

-- | Every primop name occurring anywhere in an expression body.
collectPrimopNames :: AstExpr -> [String]
collectPrimopNames expr = case expr of
  AstApp _ _ -> []
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstOp op _ _ _ -> case op of
    PrimOp name -> [name]
    _ -> []
  AstCase scrut _ _ alts ->
    collectPrimopNames scrut ++ concatMap collectAltPrimops alts
  AstLet _ binds body ->
    concatMap collectBindPrimops binds ++ collectPrimopNames body
  AstLetNoEscape _ binds body ->
    concatMap collectBindPrimops binds ++ collectPrimopNames body
  AstTick _ body -> collectPrimopNames body

collectAltPrimops :: AstAlt -> [String]
collectAltPrimops (AstAlt _ _ rhs) = collectPrimopNames rhs

collectBindPrimops :: AstBind -> [String]
collectBindPrimops (AstBind _ rhs) = rhsPrimops rhs

rhsPrimops :: AstRhs -> [String]
rhsPrimops (AstClosure _ _ _ _ body _ _) = collectPrimopNames body
rhsPrimops (AstConRhs _ _ _ _) = []

-- | Diagnose one identity against the Main-document families: 'Right'
-- carries the binding kind with every resolved target; 'Left' names
-- the first source deviation. Generated names play no role in
-- selecting a family; every target below is a full identity proved
-- from positions and document tables.
classifyMainBinding :: AstDoc -> LM.Identity -> Either String MainBindingKind
classifyMainBinding doc wanted = do
  unless (inMainInventory doc wanted)
    (Left "stm-main entry identity is outside the source module inventory")
  item <- case mainBindingMatches doc wanted of
    [found] -> Right found
    [] -> Left "stm-main entry is missing from the source document"
    _ -> Left "stm-main entry is not unique in the source document"
  case item of
    AstString binder _ -> do
      unless (binderReps binder == [AstRep "addr"])
        (Left "stm-main string static is not address bytes")
      Right KindStringStatic
    AstBindGroup True _ ->
      Left "stm-main source entry belongs to a recursive binding group"
    AstBindGroup False [AstBind binder rhs] -> do
      unless (bindingIdentity (binderIdent binder) == Just wanted)
        (Left "stm-main entry is not unique in the source document")
      classifyRhs doc wanted binder rhs
    AstBindGroup False _ ->
      Left "stm-main entry is not a single binding"

classifyRhs :: AstDoc -> LM.Identity -> AstBinder -> AstRhs -> Either String MainBindingKind
classifyRhs doc wanted binder rhs = case rhs of
  AstConRhs _ con args _
    | con == trNameSConIdent && length args == 1 -> Right KindTrNameCon
    | con == moduleConIdent && length args == 2 -> Right KindModuleCon
    | otherwise ->
        Left "stm-main constructor static is not a TrNameS/Module static"
  AstClosure update _ free args body typeReps _ -> do
    unless (update == "reentrant")
      (Left "stm-main entry is not a reentrant closure")
    unless (null free)
      (Left "stm-main entry captures free variables")
    unless (binderReps binder == [AstRep "lifted"])
      (Left "stm-main entry binder is not lifted")
    classifyBody doc wanted args body typeReps

classifyBody :: AstDoc -> LM.Identity -> [AstBinder] -> AstExpr -> Maybe [AstRep] -> Either String MainBindingKind
classifyBody doc _wanted [f0, f1] (AstApp callee [AstVar voidArg]) (Just [AstRep "int"])
  | isErasedFormal f0 && isErasedFormal f1 && voidArg == voidPrimIdentity
  , Just calleeKey <- bindingIdentity callee
  , LM.identUnit calleeKey == astUnit doc
  , calleeKey `elem` importedFunctionKeys doc =
      Right (KindWRunImport calleeKey)
classifyBody doc _wanted [f0, f1] (AstApp callee [AstVar a0, AstVar a1]) (Just [AstRep "lifted"])
  | isLiftedLocal f0 && isErasedFormal f1
  , a0 == binderIdent f0 && a1 == voidPrimIdentity
  , Just calleeKey <- bindingIdentity callee
  , LM.identUnit calleeKey == astUnit doc
  , LM.identModule calleeKey == astModule doc =
      Right (KindRunForward calleeKey)
classifyBody doc _wanted [f0] (AstApp callee [AstVar voidArg]) (Just [AstRep "lifted"])
  | isErasedFormal f0 && voidArg == voidPrimIdentity
  , Just calleeKey <- bindingIdentity callee
  , LM.identUnit calleeKey == astUnit doc
  , LM.identModule calleeKey == astModule doc =
      Right (KindMainTail calleeKey)
classifyBody doc _wanted [f0] (AstApp callee [AstVar operand, AstVar voidArg]) (Just [AstRep "lifted"])
  | isErasedFormal f0 && voidArg == voidPrimIdentity
  , Just calleeKey <- bindingIdentity callee
  , calleeKey `elem` importedFunctionKeys doc
  , Just operandKey <- bindingIdentity operand
  , LM.identUnit operandKey == astUnit doc
  , LM.identModule operandKey == astModule doc =
      Right (KindMain6Import calleeKey operandKey)
classifyBody doc _wanted [f0] (AstCase (AstApp callee [AstVar voidArg]) _ _ [AstAlt (DataAlt con) [] _]) (Just [AstRep "lifted"])
  | isErasedFormal f0 && voidArg == voidPrimIdentity
  , con == unitHashConIdent
  , Just calleeKey <- bindingIdentity callee
  , LM.identUnit calleeKey == astUnit doc
  , LM.identModule calleeKey == astModule doc =
      Right KindMain1Unit
classifyBody doc wanted [f0, f1] body@(AstCase (AstApp scrutFun scrutArgs) _ _ _) (Just [AstRep "lifted"])
  | isLiftedLocal f0 && isErasedFormal f1
  , scrutFun == binderIdent f0 && null scrutArgs =
      case mainGlobalApps doc body of
        (scrutinee : _)
          | scrutinee /= wanted
          , any (isOwnedScrutinee doc) (caseScrutineeFuns body) ->
              Right (KindRunContinuation scrutinee)
        _ -> Left "stm-main run continuation scrutinizes no Main worker"
classifyBody doc _wanted [f0] (AstCase (AstApp scrutFun _) _ _ _) (Just [])
  | isErasedFormal f0
  , Just scrutKey <- bindingIdentity scrutFun
  , LM.identUnit scrutKey == astUnit doc
  , LM.identModule scrutKey == astModule doc
  , identParent scrutFun == Nothing =
      Right KindWMainDriver
classifyBody _ _ _ _ _ =
  Left "stm-main entry body matches no Main family"

-- | Resolve one @$wrun*@ wrapper to its helper callee through the
-- existing import territory: the shape proof plus membership in the
-- document's declared imported functions (the same gate the R4 lane
-- applies before its declaration lookup). Coordinator-owned import
-- declarations and infos-table positions are resolved downstream by
-- that lane, never here.
mainWRunCallee :: AstDoc -> LM.Identity -> Either String LM.Identity
mainWRunCallee doc wanted = do
  kind <- classifyMainBinding doc wanted
  case kind of
    KindWRunImport callee
      | callee `elem` importedFunctionKeys doc -> Right callee
      | otherwise ->
          Left ("stm-main $wrun callee is not a declared imported function: "
            ++ LM.prettyIdentity callee)
    _ -> Left ("stm-main entry is not a $wrun import wrapper: " ++ LM.identName wanted)

-- | Resume-role decl identities for one continuation binding: the
-- outer and inner resume rows the coordinator places beside the
-- entry FUNCTION decl. Keyed by role parent markers, never by
-- generated binding names.
mainResumeOuterKey :: LM.Identity -> LM.Identity
mainResumeOuterKey key = resumeRoleKey key "resume-outer"

-- | See 'mainResumeOuterKey'.
mainResumeInnerKey :: LM.Identity -> LM.Identity
mainResumeInnerKey key = resumeRoleKey key "resume-inner"

-- | Key one resume-role decl identity by its role parent marker.
resumeRoleKey :: LM.Identity -> String -> LM.Identity
resumeRoleKey key role = key { LM.identParent = Just role }

-- | Binding names in the document that contain a primop site anywhere
-- in their body. Empty for the captured @Main.jstg.json@: the Main
-- document carries no primop, so every @$wrun*$\/@run*@ wrapper
-- resolves through REF\/import lowering territory.
mainPrimopOffenders :: AstDoc -> [String]
mainPrimopOffenders doc = concatMap offenders (astItems doc)
  where
    offenders (AstString _ _) = []
    offenders (AstBindGroup _ binds) =
      [ LM.identName key
      | AstBind binder rhs <- binds
      , Just key <- [bindingIdentity (binderIdent binder)]
      , not (null (rhsPrimops rhs))
      ]

-- | True exactly when the document carries no primop site in any
-- binding body: the Main-document application-side admission proof.
mainDocumentHasNoPrimops :: AstDoc -> Bool
mainDocumentHasNoPrimops = null . mainPrimopOffenders

-- ------------------------------------------------- continuation proof

-- | The proven result combination of a @run*1@ continuation: either
-- an imported tail (with the application spine the lowering checks
-- position by position against the import declaration), an owned
-- void-only tail (with the erased actual count the lowering checks
-- against the callee declaration), or the sat-let int rebox (the
-- lifted @I#@ local rebuilding the proven word, which the lowering
-- allocates through the source-bound @cons@ window). Anything else --
-- an arithmetic or non-@I#@ constructor combination -- is owed,
-- never guessed.
data MainContTail
  = ContTailImport LM.Identity [AstArg]
  | ContTailOwned LM.Identity Int
  | ContTailRebox AstIdent
  deriving (Eq, Show)

-- | The complete source proof for a @run*1@ continuation: the proven
-- @$wrun*@ worker the inner case suspends on, the proven inner
-- result binder flowing into the tail, and the proven direct tail
-- implementing the result combination.
data MainRunContProof = MainRunContProof
  { mrcWorker :: LM.Identity
  , mrcResult :: AstIdent
  , mrcTail :: MainContTail
  } deriving (Eq, Show)

-- | Every free local reference in an expression: a local
-- @v@-namespace identity that is neither bound in the expression
-- nor the erased global token. Java-stack discipline needs this
-- set: a case binder live across the worker suspension would need a
-- saved payload the direct-tail resume does not carry.
-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Free-variable collection runs in O(N log N). Bound idents travel
-- in a strict 'Set' (keyed on 'show' spellings: 'AstIdent' is
-- 'Eq'-only) and results accumulate through a difference list, so
-- each body is traversed once instead of re-scanning and
-- re-copying per level; order and duplicates match the old filtered
-- concatenation exactly.
exprFreeLocals :: AstExpr -> [AstIdent]
exprFreeLocals expr = freeGoWith Set.empty expr []

freeGoWith :: Set.Set String -> AstExpr -> [AstIdent] -> [AstIdent]
freeGoWith bound ex rest = case ex of
  AstApp fun args -> pushBound bound (filter isLocalRef (fun : [v | AstVar v <- args])) rest
  AstLit _ -> rest
  AstCon _ args _ -> pushBound bound (filter isLocalRef [v | AstVar v <- args]) rest
  AstOp _ args _ _ -> pushBound bound (filter isLocalRef [v | AstVar v <- args]) rest
  AstCase scrut bndr _ alts ->
    let bound' = extendBound bound (binderIdent bndr : concatMap altBinders alts)
    in freeGoWith bound scrut (foldr (\alt acc -> altFreeGo bound' alt acc) rest alts)
  AstLet _ binds body ->
    let bound' = extendBound bound [binderIdent b | AstBind b _ <- binds]
        rhsItems = concat [rhsFreeLocalsD bound' r [] | AstBind _ r <- binds]
    in rhsItems ++ freeGoWith bound' body rest
  AstLetNoEscape _ binds body ->
    let bound' = extendBound bound [binderIdent b | AstBind b _ <- binds]
        rhsItems = concat [rhsFreeLocalsD bound' r [] | AstBind _ r <- binds]
    in rhsItems ++ freeGoWith bound' body rest
  AstTick _ body -> freeGoWith bound body rest
 where
  altBinders (AstAlt _ bs _) = map binderIdent bs
  altFreeGo boundA (AstAlt _ bs rhs) restA =
    freeGoWith (extendBound boundA (map binderIdent bs)) rhs restA
  pushBound boundVs vs restVs =
    foldr (\v acc -> if Set.member (show v) boundVs then acc else v : acc) restVs vs
  extendBound boundVs ids = foldr (Set.insert . show) boundVs ids

rhsFreeLocalsD :: Set.Set String -> AstRhs -> [AstIdent] -> [AstIdent]
rhsFreeLocalsD outer (AstClosure _ _ free args body _ _) rest =
  freeGoWith (foldr (Set.insert . show) outer (free ++ map binderIdent args)) body rest
rhsFreeLocalsD outer (AstConRhs _ _ args _) rest =
  foldr (\v acc -> if Set.member (show v) outer then acc else v : acc) rest
    (filter isLocalRef [v | AstVar v <- args])

-- | A local @v@-namespace reference: no unit or module, non-empty
-- name. The erased global token carries a unit and module, so it is
-- excluded by construction.
isLocalRef :: AstIdent -> Bool
isLocalRef ident = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ _ -> not (null name)
  _ -> False

-- | An owned global of this document: a top-level @v@-namespace
-- binding identity with no ordinal or parent in exactly this unit
-- and module. Mirrors the old lane's owned-callee gate.
isOwnGlobal :: AstDoc -> AstIdent -> Bool
isOwnGlobal doc ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing ->
    unit == astUnit doc && modul == astModule doc && not (null name)
  _ -> False

-- | The document externals declared as function values, as idents:
-- the import territory a result-combination tail may target.
importedFunctions :: AstDoc -> [AstIdent]
importedFunctions doc =
  [ident | AstExternal ident _ lf _ _ _ <- astExternals doc, lf == "function"]

-- | Order-preserving dedup over a strict 'Set' index (See Note [B3
-- Native Plan Stm Perf]): first-occurrence order, like 'nub'.
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn key = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member (key x) seen = go seen xs
      | otherwise = x : go (Set.insert (key x) seen) xs

-- | Last-occurrence-order dedup: the exact order of the old
-- @foldr (\x acc -> if x `elem` acc then acc else x : acc) []@ folds,
-- in O(N log N) instead of O(N^2).
ordNubLastOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubLastOn key = reverse . ordNubOn key . reverse

-- | The canonical @Int@ tycon identity.
intTyconIdent :: AstIdent
intTyconIdent =
  AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "t" "Int" Nothing Nothing

-- | The canonical @I#@ constructor identity.
intConIdent :: AstIdent
intConIdent =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "d" "I#" Nothing Nothing

-- | The canonical @(##)@ unboxed-unit constructor identity: the erased
-- second actual the @$wrun*@ worker applications carry, and the unit
-- token the @main1@ continuation matches. Compared as a full identity
-- (unit, module, namespace and name), never a bare name, so no
-- fixture-local spelling can select this lane.
unitHashConIdent :: AstIdent
unitHashConIdent =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "d" "(##)" Nothing Nothing

-- | The canonical @TrNameS@ constructor identity (see
-- 'unitHashConIdent' for why the comparison is a full identity).
trNameSConIdent :: AstIdent
trNameSConIdent =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "d" "TrNameS" Nothing Nothing

-- | The canonical @Module@ constructor identity (see
-- 'unitHashConIdent' for why the comparison is a full identity).
moduleConIdent :: AstIdent
moduleConIdent =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "d" "Module" Nothing Nothing

-- | Prove the unique source @I#@ field\/tag\/tycon triple for one
-- @Int@ case: the constructor table carries @I#@ over its @Int@
-- tycon with a single @int@ field, and the tycon table maps @I#@ to
-- a unique in-range tag. Mirrors the sibling Int-case proof; a
-- document that cannot prove it fails closed instead of unboxing
-- against an unproven layout.
intConProof :: AstDoc -> Either String AstIdent
intConProof doc = do
  fieldReps <- case
    [ reps
    | AstConstructor con ty _ _ (FieldReps reps) <- astConstructors doc
    , con == intConIdent
    , ty == intTyconIdent
    ] of
    [reps] -> Right reps
    [] -> Left "stm-main run continuation lacks the unique source I# field proof"
    _ -> Left "stm-main run continuation declares I# more than once"
  unless (fieldReps == [AstRep "int"])
    (Left "stm-main run continuation I# field is not a single int")
  tags <- case
    [ tags
    | AstTycon ti tags <- astTycons doc
    , ti == intTyconIdent
    ] of
    [tags] -> Right tags
    [] -> Left "stm-main run continuation lacks the Int tycon table proof"
    _ -> Left "stm-main run continuation declares the Int tycon more than once"
  case lookup intConIdent tags of
    Just tag | 0 <= tag && tag <= 2147483647 -> Right intConIdent
    _ -> Left "stm-main run continuation I# tag is not a unique source tag"

-- | Prove one identity is a @run*1@ continuation with a directly
-- lowerable shape: the loose family classification first, then the
-- exact two-level spine (outer @I#@ case over the lifted formal,
-- inner single-alternative case over the saturated proven @$wrun*@
-- worker application), the @I#@ table proof, deadness of every
-- binder across the worker suspension, and a result combination
-- that is a proven direct tail. The worker spine carries two erased
-- actuals (the @void#@ token plus a declared erased token such as
-- the @(##)@ nullary constructor the capture carries); each actual
-- is proved erased from full identities and the document's own
-- externals table, and the worker's own same-document formals are
-- proved to be the erased pair, so saturation is source-derived.
-- Generated names play no role: every gate compares full
-- identities, positions, representations and table proofs. The first
-- deviation refuses with its precise message; a well-formed but
-- unhandled result combination (sat-let, arithmetic, constructor
-- allocation) refuses with 'owedRunContInnerMessage'.
mainRunContProof :: AstDoc -> LM.Identity -> Either String MainRunContProof
mainRunContProof doc wanted = do
  workerHint <- case classifyMainBinding doc wanted of
    Right (KindRunContinuation worker) -> Right worker
    Right _ -> Left ("stm-main entry is not a run continuation: " ++ LM.identName wanted)
    Left why -> Left why
  item <- case mainBindingMatches doc wanted of
    [found] -> Right found
    [] -> Left "stm-main entry is missing from the source document"
    _ -> Left "stm-main entry is not unique in the source document"
  (binder, rhs) <- case item of
    AstBindGroup False [AstBind b r] -> Right (b, r)
    AstBindGroup True _ ->
      Left "stm-main source entry belongs to a recursive binding group"
    AstBindGroup False _ ->
      Left "stm-main entry is not a single binding"
    AstString _ _ ->
      Left "stm-main run continuation is not a string static"
  entryKey <- checkMainTopBinder doc binder
  unless (entryKey == wanted)
    (Left "stm-main entry is not unique in the source document")
  (dsBinder, bodyReps, bodyDeadEnd, body) <- case rhs of
    AstClosure update _ free args bdy typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left "stm-main run continuation is not a reentrant closure")
      unless (null free)
        (Left "stm-main run continuation captures free variables")
      case args of
        [ds, void] -> do
          unless (isLiftedLocal ds)
            (Left "stm-main run continuation formal 0 is not a lifted local value")
          unless (isExactVoid void)
            (Left "stm-main run continuation formal 1 is not the erased void formal")
          Right (ds, typeReps, deadEnd, bdy)
        _ -> Left "stm-main run continuation does not carry exactly two formals"
    AstConRhs _ _ _ _ ->
      Left "stm-main run continuation is not a function closure"
  unless (bodyDeadEnd == Nothing)
    (Left "stm-main run continuation closure carries a dead-end marker")
  unless (bodyReps == Just [AstRep "lifted"])
    (Left "stm-main run continuation result is not lifted")
  (outerScrut, outerBinder, outerType, outerAlts) <- case body of
    AstCase scrut bndr typ alts -> Right (scrut, bndr, typ, alts)
    _ -> Left "stm-main run continuation body is not a case over the lifted formal"
  case outerScrut of
    AstApp scrutFun scrutArgs
      | scrutFun == binderIdent dsBinder && null scrutArgs -> Right ()
      | scrutFun == binderIdent dsBinder ->
          Left "stm-main run continuation outer scrutinee carries application arguments"
    _ -> Left "stm-main run continuation outer scrutinee is not the lifted formal"
  unless (binderReps outerBinder == [AstRep "lifted"])
    (Left "stm-main run continuation outer case binder is not lifted")
  intCon <- case outerType of
    AlgAlt tc
      | tc == intTyconIdent -> intConProof doc
      | otherwise -> Left "stm-main run continuation outer case is not over Int"
    _ -> Left "stm-main run continuation outer case is not over Int"
  (wwBinder, inner) <- case outerAlts of
    [AstAlt (DataAlt con) [ww] outerTail]
      | con == intCon -> do
          unless (isIntBinder ww)
            (Left "stm-main run continuation outer alternative does not bind one int field")
          Right (ww, outerTail)
      | otherwise ->
          Left "stm-main run continuation outer alternative is not the I# constructor"
    [AstAlt _ _ _] ->
      Left "stm-main run continuation outer case is not a single I# alternative"
    _ -> Left "stm-main run continuation outer case is not a single alternative"
  (innerScrut, innerBinder, innerAlts) <- case inner of
    AstCase scrut bndr _ alts -> Right (scrut, bndr, alts)
    _ -> Left "stm-main run continuation inner body is not a case over the $wrun worker"
  unless (binderReps innerBinder == [AstRep "int"])
    (Left "stm-main run continuation inner case binder is not the word result")
  (workerFun, workerArgs) <- case innerScrut of
    AstApp fun args -> Right (fun, args)
    _ -> Left "stm-main run continuation inner scrutinee is not a worker application"
  workerKey <- case bindingIdentity workerFun of
    Just key
      | LM.identUnit key == astUnit doc
      , LM.identModule key == astModule doc
      , identParent workerFun == Nothing -> Right key
    _ -> Left "stm-main run continuation inner worker is not an owned Main worker"
  case classifyMainBinding doc workerKey of
    Right (KindWRunImport _)
      | workerKey == workerHint -> Right ()
      | otherwise ->
          Left "stm-main run continuation inner worker disagrees with its classification"
    Right _ ->
      Left "stm-main run continuation inner worker is not a proven $wrun import wrapper"
    Left why ->
      Left ("stm-main run continuation inner worker proof fails: " ++ why)
  workerFormals <- case
    [ formals
    | AstBindGroup False [AstBind b (AstClosure _ _ _ formals _ _ _)] <- astItems doc
    , binderIdent b == workerFun
    ] of
    [formals] -> Right formals
    [] -> Left "stm-main run continuation worker has no proven closure"
    _ -> Left "stm-main run continuation worker is declared more than once"
  unless (length workerFormals == 2 && all isErasedFormal workerFormals)
    (Left "stm-main run continuation worker formals are not the erased pair")
  unless (length workerArgs == 2)
    (Left "stm-main run continuation worker application is not saturated")
  mapM_ (checkErasedWorkerActual doc wanted) workerArgs
  (ww2Binder, tailRhs) <- case innerAlts of
    [AstAlt _ [ww2] innerTail] -> do
      unless (isIntBinder ww2)
        (Left "stm-main run continuation inner alternative does not bind one int field")
      Right (ww2, innerTail)
    [AstAlt _ _ _] ->
      Left "stm-main run continuation inner case is not a single one-field alternative"
    _ -> Left "stm-main run continuation inner case is not a single alternative"
  let live = exprFreeLocals inner
      directDeps = [binderIdent dsBinder, binderIdent outerBinder, binderIdent wwBinder]
  case filter (`elem` live) directDeps of
    [] -> Right ()
    (bad : _) ->
      Left ("stm-main run continuation keeps Haskell state across the $wrun suspension: "
        ++ identName bad
        ++ " is live in the worker continuation (owed word-saving follow-up)")
  contTail <- case tailRhs of
    AstApp target tactuals ->
      checkContTail doc wanted (binderIdent ww2Binder) target tactuals
    AstLet _ _ _ ->
      checkReboxTail doc wanted
        [binderIdent dsBinder, binderIdent outerBinder, binderIdent wwBinder, binderIdent innerBinder]
        (binderIdent ww2Binder) tailRhs
    _ -> Left (owedRunContInnerMessage wanted)
  Right (MainRunContProof workerKey (binderIdent ww2Binder) contTail)

-- | One erased worker actual: the global @void#@ token, the
-- closure's erased void formal (full identity), or a declared erased
-- token from the document's own externals table (the @(##)@ nullary
-- unboxed constructor the capture carries at the second erased
-- position). Anything else would smuggle a live value into an erased
-- position. The table gate compares declarations, never a
-- constructor name, so no fixture-local spelling can pass it.
checkErasedWorkerActual :: AstDoc -> LM.Identity -> AstArg -> Either String ()
checkErasedWorkerActual doc wanted arg = case arg of
  AstVar v
    | v == voidPrimIdentity -> Right ()
    | v == voidFormal0 -> Right ()
    | isDeclaredErasedToken doc v -> Right ()
    | otherwise ->
        Left ("stm-main run continuation worker actual is not erased at "
          ++ LM.identName wanted)
  _ -> Left ("stm-main run continuation worker actual is not erased at "
    ++ LM.identName wanted)

-- | A declared erased token: a top-level reference whose document
-- external declares empty representations, hence carries no runtime
-- value (the @void#@ absent token and the @(##)@ nullary constructor
-- alike). Locals never match: externals are global by decoding, so a
-- lifted-carrying local can never pass here.
isDeclaredErasedToken :: AstDoc -> AstIdent -> Bool
isDeclaredErasedToken doc v = case bindingIdentity v of
  Just _ -> any declaredErased (astExternals doc)
    where
      declaredErased (AstExternal ident _ _ _ reps _) =
        ident == v && reps == Just []
  Nothing -> False

-- | Prove the result combination is a direct tail: an owned void-only
-- global jump or an imported tail whose int positions take exactly
-- the proven result binder. Anything else refuses as owed, never
-- guessed.
checkContTail :: AstDoc -> LM.Identity -> AstIdent -> AstIdent -> [AstArg] -> Either String MainContTail
checkContTail doc _wanted ww2 target tactuals = do
  targetKey <- case bindingIdentity target of
    Just key -> Right key
    Nothing -> Left "stm-main run continuation result target is not a top-level value"
  if isOwnGlobal doc target
    then ownedContTail doc target targetKey tactuals
    else if target `elem` importedFunctions doc
      then importContTail doc ww2 target targetKey tactuals
      else Left "stm-main run continuation result target is neither an owned global nor a declared import"

-- | Prove an owned result tail: a reentrant capture-free closure
-- with exactly the spine's formal count, every formal erased and
-- every actual erased, returning lifted.
ownedContTail :: AstDoc -> AstIdent -> LM.Identity -> [AstArg] -> Either String MainContTail
ownedContTail doc target targetKey tactuals = do
  unless (all (isErasedTailActual doc) tactuals)
    (Left "stm-main run continuation owned tail carries a non-erased actual")
  (cFormals, cResult) <- case
    [ rhs | AstBindGroup False [AstBind b rhs] <- astItems doc, binderIdent b == target ] of
    [AstClosure update _ free formals _ result _] -> do
      unless (update == "reentrant")
        (Left "stm-main run continuation owned tail target is not a reentrant closure")
      unless (null free)
        (Left "stm-main run continuation owned tail target captures free variables")
      Right (formals, result)
    [AstConRhs _ _ _ _] ->
      Left "stm-main run continuation owned tail target is not a function closure"
    [] -> Left "stm-main run continuation owned tail target has no proven closure"
    _ -> Left "stm-main run continuation owned tail target is declared more than once"
  unless (length cFormals == length tactuals)
    (Left "stm-main run continuation owned tail arity disagrees with its spine")
  unless (all isErasedFormal cFormals)
    (Left "stm-main run continuation owned tail target carries non-erased formals")
  unless (cResult == Just [AstRep "lifted"])
    (Left "stm-main run continuation owned tail result is not lifted")
  Right (ContTailOwned targetKey (length tactuals))

-- | Prove an imported result tail up to the declaration: a unique
-- function external whose arity matches the spine, with every
-- actual either erased (a void position) or exactly the proven
-- result binder (an int position). Positions are checked against
-- the validated import declaration at lowering time.
importContTail :: AstDoc -> AstIdent -> AstIdent -> LM.Identity -> [AstArg] -> Either String MainContTail
importContTail doc ww2 target targetKey tactuals = do
  extArity <- case
    [ arity
    | AstExternal ident arity lf _ _ _ <- astExternals doc
    , ident == target
    , lf == "function"
    ] of
    [arity] -> Right arity
    [] -> Left "stm-main run continuation import target lacks a unique function external declaration"
    _ -> Left "stm-main run continuation import target is declared more than once"
  unless (extArity == fromIntegral (length tactuals))
    (Left "stm-main run continuation import tail arity disagrees with its spine")
  mapM_ (checkTailActual ww2) tactuals
  Right (ContTailImport targetKey tactuals)

-- | One result-tail actual: erased at a void position, or exactly
-- the proven inner result binder at an int position.
checkTailActual :: AstIdent -> AstArg -> Either String ()
checkTailActual ww2 arg = case arg of
  AstVar v
    | v == voidPrimIdentity -> Right ()
    | v == voidFormal0 -> Right ()
    | v == ww2 -> Right ()
    | otherwise -> Left "stm-main run continuation result actual is not the proven result binder"
  _ -> Left "stm-main run continuation result actual is not a variable"

-- | One erased tail actual: the global token, the erased formal,
-- or a declared erased token (see 'isDeclaredErasedToken').
isErasedTailActual :: AstDoc -> AstArg -> Bool
isErasedTailActual doc (AstVar v) =
  v == voidPrimIdentity || v == voidFormal0 || isDeclaredErasedToken doc v
isErasedTailActual _ _ = False

-- | Every variable occurrence in an expression, including occurrences
-- of locally bound names: the rebox gate needs to see that the
-- rebuilt local is actually consumed, and 'exprFreeLocals' hides
-- let-bound names by construction.
exprVars :: AstExpr -> [AstIdent]
exprVars expr = case expr of
  AstApp fun args -> fun : [v | AstVar v <- args]
  AstLit _ -> []
  AstCon _ args _ -> [v | AstVar v <- args]
  AstOp _ args _ _ -> [v | AstVar v <- args]
  AstCase scrut _ _ alts ->
    exprVars scrut ++ concatMap altVars alts
  AstLet _ binds body ->
    concatMap bindVars binds ++ exprVars body
  AstLetNoEscape _ binds body ->
    concatMap bindVars binds ++ exprVars body
  AstTick _ body -> exprVars body
  where
    altVars (AstAlt _ _ rhs) = exprVars rhs
    bindVars (AstBind _ rhs) = rhsVars rhs
    rhsVars (AstClosure _ _ _ _ body _ _) = exprVars body
    rhsVars (AstConRhs _ _ args _) = [v | AstVar v <- args]

-- | Prove the result combination is the sat-let int rebox: a single
-- non-recursive @let@ binding a fresh lifted local to @I#@ applied to
-- exactly the proven result word (against the source @I#@ table
-- proof), whose body consumes exactly that local and nothing else.
-- The body shape stays general (any expression over exactly the sat
-- local): the erased @MkSolo#@ wrapper the capture carries needs no
-- proof because it erases -- the lifted result IS the reboxed object.
-- Anything else -- a non-@I#@ constructor, a word that is not the
-- proven result, a dead sat, or a body smuggling another local --
-- refuses with the kept owed message.
checkReboxTail :: AstDoc -> LM.Identity -> [AstIdent] -> AstIdent -> AstExpr -> Either String MainContTail
checkReboxTail doc wanted outerBinders ww2 expr = case expr of
  AstLet False [AstBind sat (AstConRhs ccs con [AstVar field] ticks)] body -> do
    unless (ccs == "current")
      (Left (owedRunContInnerMessage wanted))
    unless (ticks == Nothing || ticks == Just [])
      (Left (owedRunContInnerMessage wanted))
    intCon <- case intConProof doc of
      Right proven -> Right proven
      Left _ -> Left (owedRunContInnerMessage wanted)
    unless (con == intCon)
      (Left (owedRunContInnerMessage wanted))
    unless (field == ww2)
      (Left (owedRunContInnerMessage wanted))
    unless (isLiftedLocal sat)
      (Left (owedRunContInnerMessage wanted))
    let satIdent = binderIdent sat
    unless (satIdent /= ww2 && satIdent `notElem` outerBinders)
      (Left (owedRunContInnerMessage wanted))
    let used = filter isLocalRef (exprVars body)
    unless (satIdent `elem` used)
      (Left (owedRunContInnerMessage wanted))
    unless (all (== satIdent) used)
      (Left (owedRunContInnerMessage wanted))
    Right (ContTailRebox satIdent)
  _ -> Left (owedRunContInnerMessage wanted)

-- ------------------------------------------------------- lowering lanes

-- | The runtime fiber class touched by the bank and dispatch triples.
fiberClass :: String
fiberClass = "ghcjvm.rts.Fiber"

-- | Instance @(Fiber)I@ ABI shared by every lowered tail method: the
-- existing finished-method contract, unchanged.
mainDescriptor :: String
mainDescriptor = "(Lghcjvm/rts/Fiber;)I"

-- | The tail epilogue returning @Abi.CONTINUE@ (0) as an int.
continueEpilogue :: [FinishedOp]
continueEpilogue = [FLdcInt 0, FIReturn]

-- | The enclosing owner derived from the owning document:
-- @hs/\<unit\>/\<module slash>@. Dots in the module name become
-- slashes. Mirrors the existing lane's owner gate.
ownerOf :: AstDoc -> Either String String
ownerOf doc =
  let owner = "hs/" ++ astUnit doc ++ "/" ++ map slashModule (astModule doc)
  in if take 3 owner == "hs/" && '.' `notElem` owner && length owner > 3
    then Right owner
    else Left "stm-main owner is not hs/<unit>/<module slash>"
  where
    slashModule '.' = '/'
    slashModule c = c

-- | A top-level value binder of this document: a lifted
-- @v@-namespace binding with no ordinal or parent in exactly this
-- unit and module. The old lane additionally demands an
-- exported-present flag; the new families admit either shape and
-- let the placement declarations carry the proof instead.
checkMainTopBinder :: AstDoc -> AstBinder -> Either String LM.Identity
checkMainTopBinder doc binder = case binderIdent binder of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing
    | unit == astUnit doc && modul == astModule doc && not (null name)
    , binderReps binder == [AstRep "lifted"] ->
        Right (LM.Identity "binding" unit modul name "v" Nothing Nothing)
  _ -> Left "stm-main binder is not a lifted top-level value of the source module"

-- | Look one placement declaration up by full-identity equality.
lookupMainDecl :: RefContext -> LM.Identity -> Either String RefInfoDecl
lookupMainDecl ctx key = case [d | d <- rcDecls ctx, ridIdentity d == key] of
  [found] -> Right found
  [] -> Left ("stm-main caller has no declared info: " ++ LM.prettyIdentity key)
  _ -> Left ("stm-main placement declares an identity more than once: " ++ LM.prettyIdentity key)

-- | Demand one placement declaration with the given kind and formal
-- arity: the declared FUNCTION info every new method files.
requireDecl :: String -> RefContext -> LM.Identity -> InfoKind -> Int -> Either String RefInfoDecl
requireDecl role ctx key kind arity = do
  decl <- lookupMainDecl ctx key
  unless (ridKind decl == kind)
    (Left ("stm-main " ++ role ++ " kind disagrees with its declaration: " ++ LM.prettyIdentity key))
  unless (ridArity decl == arity)
    (Left ("stm-main " ++ role ++ " declaration disagrees with source arity: "
      ++ show (ridArity decl) ++ " declared but " ++ show arity ++ " formal(s)"))
  Right decl

-- | Demand one resume-role declaration at the given block index: the
-- ReturnPoint row the coordinator places beside a continuation
-- entry. The index is verified against the entry block allocation,
-- never guessed: a missing or disagreeing row refuses.
requireRoleDecl :: RefContext -> LM.Identity -> String -> Int -> Either String RefInfoDecl
requireRoleDecl ctx key role idx = do
  let roleKey = resumeRoleKey key role
  decl <- case [d | d <- rcDecls ctx, ridIdentity d == roleKey] of
    [found] -> Right found
    [] -> Left ("stm-main continuation " ++ role ++ " has no placed resume decl: "
      ++ LM.prettyIdentity key)
    _ -> Left ("stm-main placement declares a resume identity more than once: "
      ++ LM.prettyIdentity roleKey)
  unless (ridKind decl == ReturnPoint)
    (Left ("stm-main continuation " ++ role ++ " kind is not a resume: "
      ++ LM.prettyIdentity key))
  unless (ridArity decl == 1)
    (Left ("stm-main continuation " ++ role ++ " arity disagrees with the single incoming result: "
      ++ LM.prettyIdentity key))
  unless (ridInfoIndex decl == idx)
    (Left ("stm-main continuation " ++ role ++ " index disagrees with the entry block allocation: "
      ++ LM.prettyIdentity key))
  Right decl

-- | Demand one print-closure THUNK declaration at the given block
-- index: the captured-word private body the coordinator places
-- beside a print driver entry. The row must be a THUNK of formal
-- arity 0 (closures take no formals; the captured word arrives in
-- the word bank on ENTER); the index is verified against the entry
-- block allocation, never guessed: a missing or disagreeing row
-- refuses.
requirePrintThunkDecl :: RefContext -> LM.Identity -> String -> Int -> Either String RefInfoDecl
requirePrintThunkDecl ctx key role idx = do
  let roleKey = resumeRoleKey key role
  decl <- case [d | d <- rcDecls ctx, ridIdentity d == roleKey] of
    [found] -> Right found
    [] -> Left ("stm-main print " ++ role ++ " has no placed thunk decl: "
      ++ LM.prettyIdentity key)
    _ -> Left ("stm-main placement declares a print thunk identity more than once: "
      ++ LM.prettyIdentity roleKey)
  unless (ridKind decl == Thunk)
    (Left ("stm-main print " ++ role ++ " kind is not a captured thunk: "
      ++ LM.prettyIdentity key))
  unless (ridArity decl == 0)
    (Left ("stm-main print " ++ role ++ " arity disagrees with the empty closure formals: "
      ++ LM.prettyIdentity key))
  unless (ridInfoIndex decl == idx)
    (Left ("stm-main print " ++ role ++ " index disagrees with the entry block allocation: "
      ++ LM.prettyIdentity key))
  Right decl

-- | Demand one validated import declaration plus its imports-table
-- position for an imported tail target: the coordinator-derived
-- rows the R4 lane resolves, reused unchanged here.
requireImport :: LM.Identity -> RefContext -> Either String (LM.Import, Int)
requireImport key ctx = do
  decl <- case [d | d <- rcImportDecls ctx, LM.importId d == key] of
    [found] -> Right found
    [] -> Left ("stm-main imported target has no declared import: " ++ LM.prettyIdentity key)
    _ -> Left ("stm-main import decl declares an identity more than once: "
      ++ LM.prettyIdentity key)
  pos <- case [i | (k, i) <- rcImportInfos ctx, k == key] of
    [found] -> Right found
    [] -> Left ("stm-main imported target has no info index: " ++ LM.prettyIdentity key)
    _ -> Left ("stm-main import info declares an identity more than once: "
      ++ LM.prettyIdentity key)
  unless (pos >= 0)
    (Left ("stm-main import info index is negative: " ++ LM.prettyIdentity key))
  Right (decl, pos)

-- | Point the fiber at the next owned entry: the module @infos@
-- window at the callee's placed index. Owned callees dispatch
-- through @infos@, never through @imports@.
setNextOwned :: String -> Int -> [FinishedOp]
setNextOwned owner idx =
  [ FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx
  , FArrayLoad
  , FPutField fiberClass "next" "Lghcjvm/rts/Info;"
  ]

-- | Point the fiber at the next imported entry: the module
-- @imports@ window at the callee's imports-table position. Imported
-- callees dispatch through @imports@, never through @infos@.
setNextImport :: String -> Int -> [FinishedOp]
setNextImport owner pos =
  [ FLoadRef 1
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt pos
  , FArrayLoad
  , FPutField fiberClass "next" "Lghcjvm/rts/Info;"
  ]

-- | The exact bounded reservation window: fiber receiver, word and
-- reference counts, the reserve call, the @IfNe@ success edge, the
-- untouched @reserveFailed@ failure return. Mirrors the sibling
-- reserve helper op-for-op.
reserveBlock :: String -> Int -> Int -> String -> [FinishedOp]
reserveBlock helper w r ok =
  [ FLoadRef 1
  , FLdcInt w
  , FLdcInt r
  , FInvokeVirtual fiberClass helper "(II)Z"
  , FIfNe ok
  , FLoadRef 1
  , FInvokeVirtual fiberClass "reserveFailed" "()I"
  , FIReturn
  , FLabel ok
  ]

-- | Push one resume @Info@ from the owned @infos@ window: the exact
-- explicit-stack install. The atomic reserve covering the pushed
-- slot runs ahead of this window at the entry (or resume) head.
pushResumeInfo :: String -> Int -> [FinishedOp]
pushResumeInfo owner idx =
  [ FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx
  , FArrayLoad
  , FInvokeVirtual fiberClass "pushInfo" "(Lghcjvm/rts/Info;)V"
  ]

-- | Pop the frame's own return @Info@, discarded with @pop@: the
-- resume-role head every resume method opens with.
popFrameInfo :: [FinishedOp]
popFrameInfo =
  [ FLoadRef 1
  , FInvokeVirtual fiberClass "popR" "()Ljava/lang/Object;"
  , FPop
  ]

-- | Read the single incoming reference bank slot.
bankRef0 :: [FinishedOp]
bankRef0 =
  [ FLoadRef 1
  , FGetField fiberClass "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  ]

-- | Publish one reference value into bank slot zero.
storeRef0 :: [FinishedOp] -> [FinishedOp]
storeRef0 code =
  [ FLoadRef 1
  , FGetField fiberClass "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  ] ++ code ++ [FArrayStore]

-- | Enter the closure staged in @Fiber.r[0]@: the exact local-enter
-- window returning @Abi.ENTER@ (1).
enterLocal :: [FinishedOp]
enterLocal = storeRef0 bankRef0 ++ [FLdcInt 1, FIReturn]

-- | Unbox the incoming boxed value through the exact @Con$W1@
-- window into the given word local.
unboxWordTo :: Int -> [FinishedOp]
unboxWordTo slot =
  bankRef0
  ++ [ FCheckCast "ghcjvm.rts.Con$W1"
     , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
     , FStoreWord slot
     ]

-- | Mint one finished Main method: the coordinator's label names
-- the method, opens the code and names the single info record.
mkMainMethod :: String -> String -> String -> LM.Identity -> RefInfoDecl -> MethodInfo -> [FinishedOp] -> Int -> FinishedMethod
mkMainMethod owner docHash srcHash key decl info code maxLocals =
  FinishedMethod key owner (ridLabel decl) mainDescriptor docHash srcHash maxLocals [info]
    (FLabel (ridLabel decl) : code)

-- | The single binding identity selected by one document item.
singleItemKey :: AstItem -> Either String LM.Identity
singleItemKey (AstBindGroup False [AstBind binder _]) =
  case bindingIdentity (binderIdent binder) of
    Just key -> Right key
    Nothing -> Left "stm-main item binder is not a top-level value"
singleItemKey (AstBindGroup True _) =
  Left "stm-main source entry belongs to a recursive binding group"
singleItemKey (AstBindGroup False _) =
  Left "stm-main entry is not a single binding"
singleItemKey (AstString binder _) =
  case bindingIdentity (binderIdent binder) of
    Just key -> Right key
    Nothing -> Left "stm-main item binder is not a top-level value"

-- | Lower one implemented Main tail (@main@, @main6@, @:Main.main@)
-- through the EXISTING REF\/import lane: the method is minted by
-- 'ModuleRefTailLower.lowerRefTailMethod' (R1 owned jump, R4 imported
-- jump) against the caller-supplied coordinator context, never here.
-- Non-tail items refuse as out of scope for this entry point (use
-- 'lowerMainBindingMethod' for the full fail-closed dispatch).
lowerMainTailMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerMainTailMethod ctx docHash srcHash doc item = do
  key <- singleItemKey item
  unless (mainTailShape doc key)
    (Left ("stm-main tail lowering admits only Main owned/imported tails: "
      ++ LM.identName key))
  lowerRefTailMethod ctx docHash srcHash doc item

-- | Strict source re-proof for one @$wrun*@ wrapper: the exact
-- erased void pair, the direct saturated application of the proven
-- callee to the global token, the @int@ result and no dead-end
-- marker. The loose classifier admits any erased formals; this gate
-- pins the full arity the new family implements.
checkWRunSource :: AstDoc -> LM.Identity -> LM.Identity -> AstItem -> Either String ()
checkWRunSource doc key callee item = do
  (binder, rhs) <- case item of
    AstBindGroup False [AstBind b r] -> Right (b, r)
    _ -> Left "stm-main $wrun entry is not a single non-recursive binding"
  entryKey <- checkMainTopBinder doc binder
  unless (entryKey == key)
    (Left "stm-main $wrun entry disagrees with its placement identity")
  case rhs of
    AstClosure update _ free [f0, f1] body result deadEnd -> do
      unless (update == "reentrant")
        (Left "stm-main $wrun entry is not a reentrant closure")
      unless (null free)
        (Left "stm-main $wrun entry captures free variables")
      unless (isExactVoidPair f0 f1)
        (Left "stm-main $wrun formals are not the erased void pair at ord 0 and 1")
      unless (deadEnd == Nothing)
        (Left "stm-main $wrun closure carries a dead-end marker")
      unless (result == Just [AstRep "int"])
        (Left "stm-main $wrun result is not int")
      case body of
        AstApp fun [AstVar actual] -> do
          unless (bindingIdentity fun == Just callee && identParent fun == Nothing)
            (Left "stm-main $wrun body does not apply its proven callee")
          unless (actual == voidPrimIdentity)
            (Left "stm-main $wrun application carries a non-void actual")
        _ -> Left "stm-main $wrun body is not a direct saturated application"
    AstClosure _ _ _ _ _ _ _ ->
      Left "stm-main $wrun entry does not carry exactly two formals"
    AstConRhs _ _ _ _ ->
      Left "stm-main $wrun entry is not a function closure"

-- | Lower one @$wrun*@ wrapper through the NEW bounded import-tail
-- family: full-arity caller proof (the exact erased pair), import
-- identity plus the validated import declaration (arity 1,
-- @["void"]@ spells, @int@ result) and infos-table position, and
-- the already-defined tail-jump ABI (imports-window dispatch plus
-- @CONTINUE@). Both formals are erased, so the method banks nothing
-- and carries no frame: the op window uses only already-admitted
-- triples.
lowerMainWRunImportMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerMainWRunImportMethod ctx docHash srcHash doc item = do
  validateRefContext doc ctx
  owner <- ownerOf doc
  key <- singleItemKey item
  callee <- case classifyMainBinding doc key of
    Right (KindWRunImport found) -> Right found
    Right _ ->
      Left ("stm-main $wrun lowering admits only import wrappers: " ++ LM.identName key)
    Left why -> Left why
  checkWRunSource doc key callee item
  entry <- requireDecl "wrapper caller" ctx key Function 2
  (importDecl, pos) <- requireImport callee ctx
  unless (LM.importArity importDecl == 1)
    (Left ("stm-main $wrun import decl arity disagrees with the saturated spine: "
      ++ LM.prettyIdentity callee))
  unless (LM.importArgReps importDecl == ["void"])
    (Left ("stm-main $wrun import decl arg reps disagree with the void spine: "
      ++ LM.prettyIdentity callee))
  unless (LM.importResultReps importDecl == Just ["int"])
    (Left ("stm-main $wrun import decl result disagrees with the int protocol: "
      ++ LM.prettyIdentity callee))
  unless (callee `elem` importedFunctionKeys doc)
    (Left ("stm-main $wrun callee is not a declared imported function: "
      ++ LM.prettyIdentity callee))
  let info = MethodInfo (ridInfoIndex entry) Function (ridLabel entry) 2 0 0 0 0 False
      code = setNextImport owner pos ++ continueEpilogue
  Right (mkMainMethod owner docHash srcHash key entry info code 2)

-- | Strict source re-proof for one @run*@ forward: the lifted formal
-- plus the erased void formal, the direct saturated application
-- forwarding both to the proven continuation, the lifted result and
-- no dead-end marker.
checkRunForwardSource :: AstDoc -> LM.Identity -> LM.Identity -> AstItem -> Either String ()
checkRunForwardSource doc key contKey item = do
  (binder, rhs) <- case item of
    AstBindGroup False [AstBind b r] -> Right (b, r)
    _ -> Left "stm-main run forward entry is not a single non-recursive binding"
  entryKey <- checkMainTopBinder doc binder
  unless (entryKey == key)
    (Left "stm-main run forward entry disagrees with its placement identity")
  case rhs of
    AstClosure update _ free [eta, void] body result deadEnd -> do
      unless (update == "reentrant")
        (Left "stm-main run forward entry is not a reentrant closure")
      unless (null free)
        (Left "stm-main run forward entry captures free variables")
      unless (isLiftedLocal eta)
        (Left "stm-main run forward formal 0 is not a lifted local value")
      unless (isExactVoid void)
        (Left "stm-main run forward formal 1 is not the erased void formal")
      unless (deadEnd == Nothing)
        (Left "stm-main run forward closure carries a dead-end marker")
      unless (result == Just [AstRep "lifted"])
        (Left "stm-main run forward result is not lifted")
      case body of
        AstApp fun [AstVar actual0, AstVar actual1] -> do
          unless (bindingIdentity fun == Just contKey && identParent fun == Nothing)
            (Left "stm-main run forward body does not apply its proven continuation")
          unless (actual0 == binderIdent eta)
            (Left "stm-main run forward actual 0 does not forward its lifted formal")
          unless (actual1 == voidPrimIdentity)
            (Left "stm-main run forward actual 1 is not the erased void#")
        _ -> Left "stm-main run forward body is not a direct saturated application"
    AstClosure _ _ _ _ _ _ _ ->
      Left "stm-main run forward entry does not carry exactly two formals"
    AstConRhs _ _ _ _ ->
      Left "stm-main run forward entry is not a function closure"

-- | Lower one @run*@ forward through the NEW bounded single-ref
-- family: the lifted formal rides @Fiber.r[0]@ through unchanged
-- (0W1R, the single-reference parallel of the existing
-- REF\/REF\/VOID forward tail), dispatching through the owned
-- @infos@ window at the proven continuation entry plus @CONTINUE@.
-- The continuation must classify as a @KindRunContinuation@ in the
-- same document, so a forward can never target an arbitrary global.
lowerMainRunForwardMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerMainRunForwardMethod ctx docHash srcHash doc item = do
  validateRefContext doc ctx
  owner <- ownerOf doc
  key <- singleItemKey item
  contKey <- case classifyMainBinding doc key of
    Right (KindRunForward found) -> Right found
    Right _ ->
      Left ("stm-main run forward lowering admits only forward tails: " ++ LM.identName key)
    Left why -> Left why
  checkRunForwardSource doc key contKey item
  case classifyMainBinding doc contKey of
    Right (KindRunContinuation _) -> Right ()
    Right _ ->
      Left ("stm-main run forward target is not a proven value continuation: "
        ++ LM.prettyIdentity contKey)
    Left why ->
      Left ("stm-main run forward target proof fails: " ++ why)
  entry <- requireDecl "forward caller" ctx key Function 2
  cont <- requireDecl "forward continuation" ctx contKey Function 2
  let info = MethodInfo (ridInfoIndex entry) Function (ridLabel entry) 2 0 1 0 0 False
      code = setNextOwned owner (ridInfoIndex cont) ++ continueEpilogue
  Right (mkMainMethod owner docHash srcHash key entry info code 2)

-- | Check one result-combination spine against the validated import
-- declaration, position by position: @void@ positions take exactly
-- the erased actuals, @int@ positions take exactly the proven inner
-- result binder (which rides @Fiber.w[0]@ into the jump). Result
-- representations are informational for admission, exactly as in
-- the R4 lane. Anything else refuses.
checkTailPositions :: AstDoc -> LM.Identity -> AstIdent -> LM.Import -> [AstArg] -> Either String ()
checkTailPositions doc target ww2 importDecl actuals = do
  unless (LM.importArity importDecl == length actuals)
    (Left ("stm-main run continuation import decl arity disagrees with its spine: "
      ++ LM.prettyIdentity target))
  unless (length (LM.importArgReps importDecl) == length actuals)
    (Left ("stm-main run continuation import decl reps disagree with its spine: "
      ++ LM.prettyIdentity target))
  mapM_ (checkTailPosition doc target ww2) (zip (LM.importArgReps importDecl) actuals)

-- | See 'checkTailPositions'.
checkTailPosition :: AstDoc -> LM.Identity -> AstIdent -> (String, AstArg) -> Either String ()
checkTailPosition doc target ww2 (rep, arg) = case (rep, arg) of
  ("void", AstVar actual)
    | actual == voidPrimIdentity || actual == voidFormal0
      || isDeclaredErasedToken doc actual -> Right ()
  ("int", AstVar actual)
    | actual == ww2 -> Right ()
  _ -> Left ("stm-main run continuation result position disagrees with its import declaration: "
    ++ LM.prettyIdentity target)

-- | Lower one @run*1@ continuation through the NEW bounded
-- explicit-frame family: the entry reserves its frame slot, pushes
-- the outer-resume frame and enters the lifted formal with
-- @Abi.ENTER@; the outer resume pops its frame, unboxes through the
-- exact @Con$W1@ window and pushes the inner-resume frame before
-- entering the proven @$wrun*@ worker; the inner resume pops its
-- frame and implements the proven tail. Direct tails dispatch with
-- @CONTINUE@; the sat-let rebox tail allocates the @I#@ object
-- through the source-bound @cons@ window and returns it with
-- @Abi.RETURN@. Saved payload is empty throughout (every binder is
-- dead across the suspension by proof), so no Haskell state rides
-- Java locals or frames across a safe point. All three methods carry
-- declared FUNCTION\/resume infos with validated formals and labels.
-- The rebox tail needs the source constructor table: use
-- 'lowerMainRunContinuationMethodsWith' with validated
-- 'MainTables' (see 'ModuleStmMainTables.mkMainTables'); the
-- table-free entrypoint below reports that precisely instead of
-- emitting against a guessed index.
lowerMainRunContinuationMethods :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainRunContinuationMethods ctx docHash srcHash doc item =
  lowerMainRunContinuationGeneral ctx Nothing docHash srcHash doc item

-- | See 'lowerMainRunContinuationMethods': the full continuation
-- family including the sat-let rebox tail, whose @cons[]@ index
-- resolves through the validated source-bound constructor table.
lowerMainRunContinuationMethodsWith :: RefContext -> MainTables -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainRunContinuationMethodsWith ctx mctx docHash srcHash doc item =
  lowerMainRunContinuationGeneral ctx (Just mctx) docHash srcHash doc item

-- | Shared continuation lowering: direct tails lower without tables;
-- the rebox tail lowers only with validated 'MainTables' and
-- reports 'mainReboxTablesMessage' without one. The rebox fragment is
-- the existing @Con$W1@ allocation window op-for-op
-- ('ModuleIntConstructorLetLower.emitIntConstructorAllocation' as
-- demonstrated by the sat-action lowering): fresh @Con$W1@ over the
-- table-resolved @cons@ info, the incoming word from the @w[0]@
-- result lane, the pinned 16 B post-construction charge, a Fiber
-- @r[0]@ root before any safe point, then @Abi.RETURN@ with the
-- boxed lifted value (never the word as the JVM status). The worker
-- word arrives through the explicit resume's incoming word lane, from
-- no invented RTS factory and no Java-stack-carried Haskell state.
lowerMainRunContinuationGeneral :: RefContext -> Maybe MainTables -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainRunContinuationGeneral ctx maybeTables docHash srcHash doc item = do
  validateRefContext doc ctx
  owner <- ownerOf doc
  key <- singleItemKey item
  proof <- mainRunContProof doc key
  entry <- requireDecl "continuation entry" ctx key Function 2
  workerDecl <- requireDecl "continuation worker" ctx (mrcWorker proof) Function 2
  outerDecl <- requireRoleDecl ctx key "resume-outer" (ridInfoIndex entry + 1)
  innerDecl <- requireRoleDecl ctx key "resume-inner" (ridInfoIndex entry + 2)
  (tailCode, tailEpilogue, innerMaxLocals) <- case mrcTail proof of
    ContTailOwned target count -> do
      targetDecl <- requireDecl "continuation result target" ctx target Function count
      Right (setNextOwned owner (ridInfoIndex targetDecl), continueEpilogue, 2)
    ContTailImport target actuals -> do
      (importDecl, pos) <- requireImport target ctx
      checkTailPositions doc target (mrcResult proof) importDecl actuals
      Right (setNextImport owner pos, continueEpilogue, 2)
    ContTailRebox _ -> case maybeTables of
      Nothing -> Left (mainReboxTablesMessage key)
      Just mctx -> do
        conIdx <- mainTablesConIndex mctx intConIdent ["int"]
        Right (reboxReturnCode owner conIdx, [FLdcInt 2, FIReturn], 5)
  let entryInfo =
        MethodInfo (ridInfoIndex entry) Function (ridLabel entry) 2 0 1 0 0 False
      outerInfo =
        MethodInfo (ridInfoIndex outerDecl) ReturnPoint (ridLabel outerDecl) 1 0 1 0 0 False
      innerInfo =
        MethodInfo (ridInfoIndex innerDecl) ReturnPoint (ridLabel innerDecl) 1 1 0 0 0 False
      entryCode =
        reserveBlock "reserve" 0 1 (ridLabel entry ++ "_ok")
        ++ pushResumeInfo owner (ridInfoIndex outerDecl)
        ++ enterLocal
      outerCode =
        reserveBlock "reserveCurrentSegment" 0 1 (ridLabel outerDecl ++ "_ok")
        ++ popFrameInfo
        ++ unboxWordTo 2
        ++ pushResumeInfo owner (ridInfoIndex innerDecl)
        ++ setNextOwned owner (ridInfoIndex workerDecl)
        ++ continueEpilogue
      innerCode =
        popFrameInfo
        ++ tailCode
        ++ tailEpilogue
  Right [ mkMainMethod owner docHash srcHash key entry entryInfo entryCode 2
        , mkMainMethod owner docHash srcHash key outerDecl outerInfo outerCode 4
        , mkMainMethod owner docHash srcHash key innerDecl innerInfo innerCode innerMaxLocals
        ]

-- | The sat-let rebox fragment: the incoming worker word from the
-- @w[0]@ result lane into word local 2, the fresh @Con$W1@ over the
-- table-resolved @cons@ info, the pinned two-word (16 B) logical
-- charge after successful construction, the new object in reference
-- local 4 rooted at @Fiber.r[0]@. Word local 2 occupies slots 2-3
-- (longs take two), so the reference local is 4.
reboxReturnCode :: String -> Int -> [FinishedOp]
reboxReturnCode owner conIdx =
  [ FLoadRef 1
  , FGetField fiberClass "w" "[J"
  , FLdcInt 0
  , FArrayLoadLong
  , FStoreWord 2
  , FNew "ghcjvm.rts.Con$W1"
  , FDup
  , FLoadRef 0
  , FGetField owner "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt conIdx
  , FArrayLoad
  , FLoadWord 2
  , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
  , FLoadRef 1
  , FLdcLong 16
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
      "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef 4
  , FLoadRef 1
  , FGetField fiberClass "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 4
  , FArrayStore
  ]

-- | Tables message for a proven rebox tail reaching the table-free
-- entrypoint: the shape is implemented, but its @cons[]@ index needs
-- the validated source-bound constructor table.
mainReboxTablesMessage :: LM.Identity -> String
mainReboxTablesMessage entry =
  "stm-main run continuation at " ++ LM.identName entry
  ++ " reboxes its $wrun word through a sat-let I# allocation but the lowering"
  ++ " entrypoint carries no source constructor table: resolve the I# cons[] index"
  ++ " through ModuleStmMainTables.mkMainTables over the request constructors"
  ++ " and lower through lowerMainRunContinuationMethodsWith; entry stays owed on"
  ++ " this entrypoint, never silently admitted"

-- --------------------------------------------- sequencing driver
--
-- The @$wmain@ sequencing driver threads the four @$wrun*@ workers:
-- each level cases on one saturated worker application, binds the
-- single int word, saves it into its own @Fiber.w@ bank lane (lanes
-- exist 0-63 per @Abi.REGISTER_CAPACITY@; lane 0 is the worker-result
-- lane, so level @i@ saves lane @i@), and enters the next worker.
-- Bank lanes are staging only: every entered worker jumps
-- (transitively) to an imported callee, and @incomingW=0@ is not a
-- clobber mask -- an imported function may legally write any bank
-- but @w[0]@ while returning its one @Int@. Caller-live words
-- therefore additionally ride explicit Haskell frame word slots
-- (@Fiber.pushW@\/@popW@ with truthful @savedW@ resume metadata,
-- the @ModuleRefCaseLower@ case-frame convention; never a Java
-- local, never a Java-stack-carried value) across every entered
-- call, restored into the banks by the pushed resume before its own
-- staging. The final resume of a direct tail reloads the saved words
-- into the positional int lanes and dispatches the proven direct
-- tail (one straight-line region, no suspension between). The print
-- finale instead allocates the proven per-level captured closures
-- and enters only the proven @hPutStr2@ import per level (see
-- 'lowerDriverPrintFinal'), ending in @Abi.RETURN@.

-- | The proven sequencing-driver tail: either a direct tail over the
-- saved worker words (an owned void-only jump or an imported tail
-- whose int positions take exactly the saved words), or the print
-- finale: one print level per worker, each allocating the level's
-- captured-word @Thunk@s and entering only the @hPutStr2@ import
-- with the outer thunk unentered. Anything else is owed, never
-- guessed.
data MainWMainTail
  = WMainDirect MainContTail
  | WMainPrint MainPrintFinale
  deriving (Eq, Show)

-- | One source-bound print-closure scope row: the worker word this
-- level consumes, the address-bytes static it prefixes, the two sat
-- closure binders (the outer updatable @unpackAppendCString#@
-- closure capturing the word, over the inner single-entry @itos@
-- closure capturing the same word), and the @hPutStr2@ result
-- binder. The lowering allocates both sats as captured-word heap
-- @Thunk@s -- @Thunk(Info, [word], [])@ through the exact
-- captured-array window ('allocCaptureThunk') -- and passes the
-- outer thunk to @hPutStr2@ unentered: @itos@ and
-- @unpackAppendCString#@ run only inside their own thunk bodies when
-- (and if) the @hPutStr2@ callee demands its string argument,
-- preserving the source laziness. The private bodies are ordinary
-- per-level @THUNK@ methods with truthful capture rows (one
-- captured word in, no formals); see the round-4 seam proposal for
-- the coordinator placement and the validator admission the parent
-- applies.
data MainPrintLevel = MainPrintLevel
  { mplWord :: AstIdent
  , mplStatic :: AstIdent
  , mplSatOuter :: AstIdent
  , mplSatInner :: AstIdent
  , mplResult :: AstIdent
  } deriving (Eq, Show)

-- | The proven sequencing-driver shape: the worker levels in nest
-- order (outermost first) with one saved word binder each, plus the
-- proven final tail over exactly those binders.
data MainWMainProof = MainWMainProof
  { mwmLevels :: [(LM.Identity, AstIdent)]
  , mwmTail :: MainWMainTail
  } deriving (Eq, Show)

-- | Resume-role marker for one driver level: the resume row the
-- coordinator places beside the entry FUNCTION decl at entry+level.
driverResumeRole :: Int -> String
driverResumeRole level = "resume-" ++ show level

-- | Resume-role decl identity for one driver level: keyed by role
-- parent markers, never by generated binding names.
mainDriverResumeKey :: LM.Identity -> Int -> LM.Identity
mainDriverResumeKey key level = resumeRoleKey key (driverResumeRole level)

-- | Resume-role marker for one print-finale @hPutStr2@ resume:
-- level @i@ (1-based in nest order) and stage @hput@ (the
-- @hPutStr2@ stager, which allocates the level's outer thunk and
-- enters the import; the last level's resume instead returns the
-- final @hPutStr2@ result). The coordinator places the three rows
-- per level at entry+N+3*(i-1)+{1,2,3} where N is the worker count
-- (the two THUNK rows first, this resume last); the lowering
-- verifies each index, never guesses.
printResumeRole :: Int -> String -> String
printResumeRole level stage = "print-" ++ show level ++ "-" ++ stage

-- | Resume-role decl identity for one print-finale resume: keyed by
-- role parent markers, never by generated binding names.
mainPrintResumeKey :: LM.Identity -> Int -> String -> LM.Identity
mainPrintResumeKey key level stage = resumeRoleKey key (printResumeRole level stage)

-- | Private-thunk marker for one print-finale captured closure:
-- level @i@ (1-based in nest order) and @which@ in @"outer"@ (the
-- updatable closure over the inner thunk) or @"inner"@ (the
-- single-entry closure over the worker word). The coordinator
-- places the two THUNK rows per level at
-- entry+N+3*(i-1)+{1,2} where N is the worker count; the lowering
-- verifies each index, never guesses.
printThunkRole :: Int -> String -> String
printThunkRole level which = "print-" ++ show level ++ "-" ++ which

-- | Private-thunk decl identity for one print-finale captured
-- closure: keyed by role parent markers, never by generated binding
-- names.
mainPrintThunkKey :: LM.Identity -> Int -> String -> LM.Identity
mainPrintThunkKey key level which = resumeRoleKey key (printThunkRole level which)

-- | Every document identity classifying as a @$wrun*@ import wrapper:
-- the exact worker set the driver nest must cover, derived from the
-- source with no hardcoded names or counts.
docWRunWorkerKeys :: AstDoc -> [LM.Identity]
docWRunWorkerKeys doc =
  [ key
  | AstBindGroup False [AstBind binder _] <- astItems doc
  , Just key <- [bindingIdentity (binderIdent binder)]
  , case classifyMainBinding doc key of
      Right (KindWRunImport _) -> True
      _ -> False
  ]

-- | Prove one identity is the sequencing driver: the loose family
-- classification first, then the exact spine -- one erased formal,
-- empty result, no dead-end marker, and a nest of single-alternative
-- cases each scrutinizing a saturated application of a distinct
-- proven @$wrun*@ worker with the erased actual spine, binding
-- exactly one int field -- and a final tail that is either a proven
-- direct tail over the saved words or the proven print finale (one
-- print level per worker through 'mainPrintFinaleProof'). The
-- alternative constructors stay unnamed but must agree across levels
-- (one worker result type, one alternative shape). The level workers
-- must be exactly the document's full @$wrun*@ inventory, each
-- exactly once, so a driver can never skip or double-enter a
-- worker. A final tail outside the direct-tail and print-finale
-- shapes refuses with the kept owed message; a malformed nest
-- refuses with its precise message.
mainWMainProof :: AstDoc -> LM.Identity -> Either String MainWMainProof
mainWMainProof doc wanted = do
  case classifyMainBinding doc wanted of
    Right KindWMainDriver -> Right ()
    Right _ -> Left ("stm-main entry is not a sequencing driver: " ++ LM.identName wanted)
    Left why -> Left why
  item <- case mainBindingMatches doc wanted of
    [found] -> Right found
    [] -> Left "stm-main entry is missing from the source document"
    _ -> Left "stm-main entry is not unique in the source document"
  (binder, rhs) <- case item of
    AstBindGroup False [AstBind b r] -> Right (b, r)
    AstBindGroup True _ ->
      Left "stm-main source entry belongs to a recursive binding group"
    AstBindGroup False _ ->
      Left "stm-main entry is not a single binding"
    AstString _ _ ->
      Left "stm-main sequencing driver is not a string static"
  entryKey <- checkMainTopBinder doc binder
  unless (entryKey == wanted)
    (Left "stm-main entry is not unique in the source document")
  (bodyReps, bodyDeadEnd, body) <- case rhs of
    AstClosure update _ free [void] bdy typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left "stm-main sequencing driver is not a reentrant closure")
      unless (null free)
        (Left "stm-main sequencing driver captures free variables")
      unless (isExactVoid void)
        (Left "stm-main sequencing driver formal is not the erased void formal")
      Right (typeReps, deadEnd, bdy)
    AstClosure _ _ _ _ _ _ _ ->
      Left "stm-main sequencing driver does not carry exactly one formal"
    AstConRhs _ _ _ _ ->
      Left "stm-main sequencing driver is not a function closure"
  unless (bodyDeadEnd == Nothing)
    (Left "stm-main sequencing driver closure carries a dead-end marker")
  unless (bodyReps == Just [])
    (Left "stm-main sequencing driver result is not empty")
  (levels, cons, tailExpr) <- peelDriverLevels doc wanted body
  unless (length levels <= 63)
    (Left "stm-main sequencing driver levels exceed the word-bank lane bound")
  case levels of
    [] -> Left (owedWMainMessage wanted)
    _ -> Right ()
  case [worker | (worker, _) <- levels] of
    workers -> do
      unless (length workers == length (uniqueKeys workers))
        (Left "stm-main sequencing driver enters a $wrun worker more than once")
      let wantSet = sortKeys (map fst levels)
          haveSet = sortKeys (docWRunWorkerKeys doc)
      unless (wantSet == haveSet)
        (Left "stm-main sequencing driver does not sequence every $wrun worker exactly once")
  case cons of
    [] -> Left (owedWMainMessage wanted)
    (first : rest) ->
      unless (all (== first) rest)
        (Left "stm-main sequencing driver levels disagree on their alternative constructor")
  tailProof <- case tailExpr of
    AstApp target tactuals ->
      WMainDirect <$> checkDriverTail doc (map snd levels) wanted target tactuals
    _ -> case mainPrintFinaleProof doc wanted (map snd levels) tailExpr of
      Right printLevels -> Right (WMainPrint printLevels)
      Left _ -> Left (owedWMainMessage wanted)
  Right (MainWMainProof levels tailProof)
  where
    -- See Note [B3 Native Plan Stm Perf]: 'ordNubLastOn' keeps the old
    -- fold's last-occurrence order in O(N log N), and 'sortOn'
    -- replaces the quadratic insertion sort with an equal stable sort.
    uniqueKeys = ordNubLastOn show
    sortKeys = sortOn LM.identityKey

-- | The proven driver worker list in nest order (outermost first):
-- the exact reachability refs the driver binding row and its body
-- alternative must both carry. The proof above pins the levels to
-- exactly the document's full @$wrun*@ inventory, each exactly once,
-- so filing fewer refs (in particular @[]@) would drop
-- Loader\/static\/CAF edges the envelope gate requires to agree.
mainWMainWorkerRefs :: AstDoc -> LM.Identity -> Either String [LM.Identity]
mainWMainWorkerRefs doc wanted = map fst . mwmLevels <$> mainWMainProof doc wanted

-- | Peel the worker nest outermost-first: each committed level is a
-- single-@DataAlt@ case over a saturated two-erased-actual
-- application of a proven @$wrun*@ wrapper, binding exactly one int
-- field. A case over anything else stops the peel and becomes the
-- final tail (which the direct-tail gate then admits or refuses with
-- the owed message): sequencing a non-worker is a different program,
-- not a malformed worker level. Inside a committed level, spine
-- deviations refuse with their precise message.
peelDriverLevels :: AstDoc -> LM.Identity -> AstExpr -> Either String ([(LM.Identity, AstIdent)], [AstIdent], AstExpr)
peelDriverLevels doc wanted = go [] []
  where
    go acc cons expr = case expr of
      AstCase (AstApp worker [a0, a1]) caseBinder _ [AstAlt (DataAlt con) [ww] rest] ->
        case workerKeyOf worker of
          Just workerKey | isWRunWrapper workerKey -> do
            workerFormals <- case
              [ formals
              | AstBindGroup False [AstBind b (AstClosure _ _ _ formals _ _ _)] <- astItems doc
              , binderIdent b == worker
              ] of
              [formals] -> Right formals
              [] -> Left "stm-main sequencing driver worker has no proven closure"
              _ -> Left "stm-main sequencing driver worker is declared more than once"
            unless (length workerFormals == 2 && all isErasedFormal workerFormals)
              (Left "stm-main sequencing driver worker formals are not the erased pair")
            mapM_ (checkErasedWorkerActual doc wanted) [a0, a1]
            unless (binderReps caseBinder == [AstRep "int"])
              (Left "stm-main sequencing driver level case binder is not the word result")
            unless (isIntBinder ww)
              (Left "stm-main sequencing driver level alternative does not bind one int field")
            go (acc ++ [(workerKey, binderIdent ww)]) (cons ++ [con]) rest
          _ -> Right (acc, cons, expr)
      _ -> Right (acc, cons, expr)
    workerKeyOf fun = case bindingIdentity fun of
      Just key
        | LM.identUnit key == astUnit doc
        , LM.identModule key == astModule doc
        , identParent fun == Nothing -> Just key
      _ -> Nothing
    isWRunWrapper key = case classifyMainBinding doc key of
      Right (KindWRunImport _) -> True
      _ -> False

-- | Prove the driver final tail is a direct tail: an owned void-only
-- global jump or an imported tail whose int positions take exactly
-- the saved level words. Anything else is not a direct tail (the
-- print finale proves separately through 'mainPrintFinaleProof').
checkDriverTail :: AstDoc -> [AstIdent] -> LM.Identity -> AstIdent -> [AstArg] -> Either String MainContTail
checkDriverTail doc binders wanted target tactuals = do
  targetKey <- case bindingIdentity target of
    Just key -> Right key
    Nothing -> Left "stm-main sequencing driver result target is not a top-level value"
  if isOwnGlobal doc target
    then ownedContTail doc target targetKey tactuals
    else if target `elem` importedFunctions doc
      then driverImportTail doc binders wanted target targetKey tactuals
      else Left "stm-main sequencing driver result target is neither an owned global nor a declared import"

-- | Prove an imported driver tail up to the declaration, mirroring
-- 'importContTail' but with int positions drawn from the saved level
-- words instead of a single result binder.
driverImportTail :: AstDoc -> [AstIdent] -> LM.Identity -> AstIdent -> LM.Identity -> [AstArg] -> Either String MainContTail
driverImportTail doc binders wanted target targetKey tactuals = do
  extArity <- case
    [ arity
    | AstExternal ident arity lf _ _ _ <- astExternals doc
    , ident == target
    , lf == "function"
    ] of
    [arity] -> Right arity
    [] -> Left "stm-main sequencing driver import target lacks a unique function external declaration"
    _ -> Left "stm-main sequencing driver import target is declared more than once"
  unless (extArity == fromIntegral (length tactuals))
    (Left "stm-main sequencing driver import tail arity disagrees with its spine")
  mapM_ (checkDriverTailActual doc binders wanted) tactuals
  Right (ContTailImport targetKey tactuals)

-- | One driver-tail actual: erased at a void position, or exactly one
-- of the saved level words at an int position. Representation sides
-- are re-verified position by position against the validated import
-- declaration at lowering time.
checkDriverTailActual :: AstDoc -> [AstIdent] -> LM.Identity -> AstArg -> Either String ()
checkDriverTailActual doc binders wanted arg = case arg of
  AstVar v
    | v == voidPrimIdentity -> Right ()
    | v == voidFormal0 -> Right ()
    | isDeclaredErasedToken doc v -> Right ()
    | v `elem` binders -> Right ()
    | otherwise -> Left ("stm-main sequencing driver result actual is not a saved $wrun word: "
        ++ LM.identName wanted)
  _ -> Left ("stm-main sequencing driver result actual is not a variable: "
    ++ LM.identName wanted)

-- --------------------------------------------- print finale proof
--
-- The print finale is a nest of print levels, one per worker word in
-- nest order, ending in the erased @(##)@ constructor. Each level is
-- a sat-let pair around one @hPutStr2@ case:
--
-- > let satEven = updatable [ww] in let satInner = single-entry [ww]
-- >       in itos ww nil
-- >     in unpackAppendCString# mainK satInner
-- > in case hPutStr2 stdout satEven true void# of MkSolo# ipv -> <next>
--
-- Every callee is proved from the document's own externals table
-- (declared imported function of the right arity with a lifted
-- result, declared nullary constructor, declared imported thunk) or
-- from the document's own string statics (an owned address-bytes
-- static): no unit, module or name spelling selects this lane, so a
-- renamed helper module lowers identically. Anything outside this
-- exact shape is owed, never guessed.

-- | The print-closure scope rows shared across every level: the
-- three compiled print functions and the three value externals the
-- finale applies, proved once from the document tables, plus the
-- per-level rows in nest order.
data MainPrintFinale = MainPrintFinale
  { mpfItos :: AstIdent
  , mpfUnpack :: AstIdent
  , mpfHPut :: AstIdent
  , mpfNil :: AstIdent
  , mpfStdout :: AstIdent
  , mpfTrue :: AstIdent
  , mpfLevels :: [MainPrintLevel]
  } deriving (Eq, Show)

-- | One declared imported function external of the given arity with a
-- lifted result: the functionality contract every print callee must
-- carry. Identity, arity, lifecycle, result and liveness come from
-- the document's own externals table; the spelling plays no role.
printImportFun :: AstDoc -> LM.Identity -> AstIdent -> Integer -> Either String LM.Identity
printImportFun doc wanted fun arity = do
  key <- case bindingIdentity fun of
    Just found -> Right found
    Nothing -> Left (owedWMainMessage wanted)
  case [ (a, lf, reps, dead)
       | AstExternal ident a lf _ reps dead <- astExternals doc
       , ident == fun
       ] of
    [(a, "function", Just [AstRep "lifted"], dead)]
      | a == arity && dead /= Just True -> Right key
    _ -> Left (owedWMainMessage wanted)

-- | One declared imported thunk external with a lifted result (the
-- @stdout@ handle): any module, proved from the externals table.
printThunkExtern :: AstDoc -> LM.Identity -> AstIdent -> Either String LM.Identity
printThunkExtern doc wanted thunk = do
  key <- case bindingIdentity thunk of
    Just found -> Right found
    Nothing -> Left (owedWMainMessage wanted)
  case [ (a, lf, reps, dead)
       | AstExternal ident a lf _ reps dead <- astExternals doc
       , ident == thunk
       ] of
    [(0, "thunk", Just [AstRep "lifted"], dead)]
      | dead /= Just True -> Right key
    _ -> Left (owedWMainMessage wanted)

-- | One declared nullary constructor external with a lifted result
-- (the @[]@ nil, the @True@ flag): any module, proved from the
-- externals table.
printConExtern :: AstDoc -> LM.Identity -> AstIdent -> Either String LM.Identity
printConExtern doc wanted con = do
  key <- case bindingIdentity con of
    Just found -> Right found
    Nothing -> Left (owedWMainMessage wanted)
  case [ (a, lf, reps, dead)
       | AstExternal ident a lf _ reps dead <- astExternals doc
       , ident == con
       ] of
    [(0, "constructor", Just [AstRep "lifted"], dead)]
      | dead /= Just True -> Right key
    _ -> Left (owedWMainMessage wanted)

-- | One owned address-bytes string static of this document: a
-- top-level value of the source module whose item is an @addr@
-- string static. Module-relative (this document's own module), never
-- a fixture spelling.
printStringStatic :: AstDoc -> LM.Identity -> AstIdent -> Either String LM.Identity
printStringStatic doc wanted static = do
  key <- case bindingIdentity static of
    Just found
      | LM.identUnit found == astUnit doc
      , LM.identModule found == astModule doc -> Right found
    _ -> Left (owedWMainMessage wanted)
  case mainBindingMatches doc key of
    [AstString binder _]
      | binderReps binder == [AstRep "addr"] -> Right key
    _ -> Left (owedWMainMessage wanted)

-- | A fully qualified constructor identity: any unit, module and
-- name, so alternative constructors agree by identity, never by
-- fixture spelling.
qualifiedCon :: AstIdent -> Bool
qualifiedCon ident = case ident of
  AstIdent ConstructorEntity (Just unit) (Just modul) "d" name _ _ ->
    not (null unit) && not (null modul) && not (null name)
  _ -> False

-- | An erased constructor token: declared by the document's own
-- externals table with empty representations (the @(##)@ the capture
-- carries), hence carrying no runtime value. Compared on the
-- unit\/module\/name triple: the token's externals row decodes as a
-- binding-namespace identity while constructor positions decode as
-- constructor-namespace identities, and both spell the same value.
isErasedConToken :: AstDoc -> AstIdent -> Bool
isErasedConToken doc con =
  any erased (astExternals doc)
  where
    erased (AstExternal ident _ _ _ reps _) =
      reps == Just [] && sameValue ident con
    sameValue (AstIdent _ (Just u1) (Just m1) _ n1 _ _)
              (AstIdent _ (Just u2) (Just m2) _ n2 _ _) =
      u1 == u2 && m1 == m2 && n1 == n2 && not (null n1)
    sameValue _ _ = False

-- | A fresh lifted local binder: a local @v@-namespace identity
-- outside the given scope names.
freshLiftedLocal :: AstBinder -> [AstIdent] -> Bool
freshLiftedLocal binder scope =
  isLiftedLocal binder && binderIdent binder `notElem` scope

-- | One peeled print level before the shared-callee agreement: the
-- scope row, the level's alternative constructor, the applied
-- callees and externals, and the level tail.
data PrintLevelRaw = PrintLevelRaw
  { plrRow :: MainPrintLevel
  , plrAltCon :: AstIdent
  , plrItos :: AstIdent
  , plrUnpack :: AstIdent
  , plrHPut :: AstIdent
  , plrNil :: AstIdent
  , plrStdout :: AstIdent
  , plrTrue :: AstIdent
  , plrNext :: AstExpr
  } deriving (Eq, Show)

-- | Prove the print finale over exactly the worker binders in nest
-- order: one print level per worker word, each consuming its word,
-- then the erased @(##)@ constructor. The applied callees and the
-- alternative constructor must agree across every level (one print
-- combination, one alternative shape). Every sat and result binder
-- must be fresh and dead past its level (checked against the free
-- locals of each level tail), so no Haskell state leaks across a
-- print suspension except through the explicit frame words.
mainPrintFinaleProof :: AstDoc -> LM.Identity -> [AstIdent] -> AstExpr -> Either String MainPrintFinale
mainPrintFinaleProof doc wanted binders expr = do
  unless (not (null binders))
    (Left (owedWMainMessage wanted))
  (finalTail, raws) <- go binders expr
  case finalTail of
    AstCon con [] []
      | isErasedConToken doc con -> Right ()
      | otherwise -> Left (owedWMainMessage wanted)
    _ -> Left (owedWMainMessage wanted)
  case raws of
    [] -> Left (owedWMainMessage wanted)
    first : rest -> do
      unless (all ((== plrAltCon first) . plrAltCon) rest)
        (Left (owedWMainMessage wanted))
      unless (all ((== plrItos first) . plrItos) rest
        && all ((== plrUnpack first) . plrUnpack) rest
        && all ((== plrHPut first) . plrHPut) rest
        && all ((== plrNil first) . plrNil) rest
        && all ((== plrStdout first) . plrStdout) rest
        && all ((== plrTrue first) . plrTrue) rest)
        (Left (owedWMainMessage wanted))
      Right (MainPrintFinale (plrItos first) (plrUnpack first) (plrHPut first)
        (plrNil first) (plrStdout first) (plrTrue first) (map plrRow raws))
  where
    go [] cur = Right (cur, [])
    go (ww : rest) cur = do
      raw <- peelPrintLevel doc wanted ww cur
      let banned = plrRowIdents (plrRow raw)
      unless (all (`notElem` exprFreeLocals (plrNext raw)) banned)
        (Left (owedWMainMessage wanted))
      (finalTail, later) <- go rest (plrNext raw)
      Right (finalTail, raw : later)
    plrRowIdents row =
      [mplWord row, mplSatOuter row, mplSatInner row, mplResult row]

-- | Peel one print level over its worker word: the sat-let pair and
-- the @hPutStr2@ case, returning the raw level row and the level
-- tail. Every callee and external is proved from the document
-- tables; anything else is owed.
peelPrintLevel :: AstDoc -> LM.Identity -> AstIdent -> AstExpr -> Either String PrintLevelRaw
peelPrintLevel doc wanted ww expr = case expr of
  AstLet False [AstBind satEvenB rhsEven] caseExpr -> do
    unless (freshLiftedLocal satEvenB [ww])
      (Left (owedWMainMessage wanted))
    let satEven = binderIdent satEvenB
    innerLet <- case rhsEven of
      AstClosure "updatable" "current" [freeW] [] body (Just [AstRep "lifted"]) Nothing
        | freeW == ww -> Right body
      _ -> Left (owedWMainMessage wanted)
    (satInner, itosFun, nilVar, unpackFun, staticVar) <- case innerLet of
      AstLet False [AstBind satInnerB rhsInner] body -> do
        unless (freshLiftedLocal satInnerB [ww, satEven])
          (Left (owedWMainMessage wanted))
        let satInner = binderIdent satInnerB
        (itosF, nilV) <- case rhsInner of
          AstClosure "single-entry" "current" [freeW] [] appBody (Just [AstRep "lifted"]) Nothing
            | freeW == ww -> case appBody of
                AstApp fun [AstVar wordV, AstVar nilV]
                  | wordV == ww -> Right (fun, nilV)
                _ -> Left (owedWMainMessage wanted)
          _ -> Left (owedWMainMessage wanted)
        case body of
          AstApp fun [AstVar staticV, AstVar innerV]
            | innerV == satInner -> Right (satInner, itosF, nilV, fun, staticV)
          _ -> Left (owedWMainMessage wanted)
      _ -> Left (owedWMainMessage wanted)
    _ <- printImportFun doc wanted itosFun 2
    _ <- printImportFun doc wanted unpackFun 2
    _ <- printStringStatic doc wanted staticVar
    _ <- printConExtern doc wanted nilVar
    (hputFun, stdoutVar, trueVar, altCon, ipvIdent, next) <- case caseExpr of
      AstCase (AstApp fun [AstVar stdoutV, AstVar evenV, AstVar trueV, AstVar voidV]) dsB _
        [AstAlt (DataAlt con) [ipvB] tailRhs]
        | voidV == voidPrimIdentity && evenV == satEven
        , qualifiedCon con
        , binderReps dsB == [AstRep "lifted"]
        , freshLiftedLocal ipvB [ww, satEven, satInner] ->
            Right (fun, stdoutV, trueV, con, binderIdent ipvB, tailRhs)
      _ -> Left (owedWMainMessage wanted)
    _ <- printImportFun doc wanted hputFun 4
    _ <- printThunkExtern doc wanted stdoutVar
    _ <- printConExtern doc wanted trueVar
    Right (PrintLevelRaw (MainPrintLevel ww staticVar satEven satInner ipvIdent)
      altCon itosFun unpackFun hputFun nilVar stdoutVar trueVar next)
  _ -> Left (owedWMainMessage wanted)

-- --------------------------------------- print contract projection
--
-- The coordinator-side producer needs the exact print-call import
-- contracts and value-static keys without re-running the lowering:
-- the two pure projections below read them off the proven print
-- finale. Every element derives from the SELECTED driver proof scope
-- only (the 'MainPrintFinale' proof plus its levels and binders) and
-- the document tables -- no hardcoded arities and no global binder
-- scan -- and every failure carries the existing owed message, so an
-- unknown driver key or a forged external row refuses exactly like
-- the lowering itself. Scope-only matters: Export clears local
-- ordinals before each top-level RHS, so an unrelated function may
-- reuse a driver-scope local identity with a different
-- representation; the old whole-document binder scan let such a
-- collision move (or refuse) a valid driver's contracts.

-- | The proven print finale of the sequencing driver: the full driver
-- proof whose tail is the lazy print shape. A direct tail, a
-- malformed driver, or an unknown key refuses with the existing owed
-- message, never a new diagnostic.
wmainPrintFinale :: AstDoc -> LM.Identity -> Either String MainPrintFinale
wmainPrintFinale doc wanted = case mainWMainProof doc wanted of
  Left _ -> Left (owedWMainMessage wanted)
  Right proof -> case mwmTail proof of
    WMainPrint finale -> Right finale
    WMainDirect _ -> Left (owedWMainMessage wanted)

-- | The import contract of every proven print call -- the callee, its
-- arity, its argument representations and its expected result -- for
-- the coordinator import tables, in call order
-- (@itos@, @unpackAppendCString#@, @hPutStr2@). Each contract is
-- proven through 'printImportFun' over the document externals (no
-- unit, module or name spelling selects this lane, so a renamed
-- helper module yields identical contracts); the arity is the proven
-- call-site spine length, each argument representation projects the
-- canonical ABI spelling the complete finale proof selects (worker
-- words are @int@, sat closures and value externals are @lifted@,
-- prefix statics are @addr@, the erased token is @void@), and the
-- expected result reads off the proven externals row (the source
-- return contract, never a function value representation).
printCallImportContracts :: AstDoc -> LM.Identity -> Either String [(AstIdent, Integer, [String], [String])]
printCallImportContracts doc wanted = do
  finale <- wmainPrintFinale doc wanted
  row <- case mpfLevels finale of
    (first : _) -> Right first
    [] -> Left (owedWMainMessage wanted)
  itosContract <- printCallContract doc wanted finale (mpfItos finale)
    [mplWord row, mpfNil finale]
  unpackContract <- printCallContract doc wanted finale (mpfUnpack finale)
    [mplStatic row, mplSatInner row]
  hputContract <- printCallContract doc wanted finale (mpfHPut finale)
    [mpfStdout finale, mplSatOuter row, mpfTrue finale, voidPrimIdentity]
  Right [itosContract, unpackContract, hputContract]

-- | See 'printCallImportContracts'.
printCallContract :: AstDoc -> LM.Identity -> MainPrintFinale -> AstIdent -> [AstIdent] -> Either String (AstIdent, Integer, [String], [String])
printCallContract doc wanted finale fun actuals = do
  let arity = fromIntegral (length actuals)
      funRows =
        [ reps
        | AstExternal ident_ _ _ _ reps _ <- astExternals doc
        , ident_ == fun
        ]
  _ <- printImportFun doc wanted fun arity
  argReps <- mapM (printActualRep finale wanted) actuals
  resultReps <- case funRows of
    [Just [AstRep result]] -> Right [result]
    _ -> Left (owedWMainMessage wanted)
  Right (fun, arity, argReps, resultReps)

-- | The import-declaration representation of one proven print-call
-- actual, resolved through the SELECTED driver proof scope only: the
-- erased token carries the vocabulary of the exact erased formal the
-- family pins; a level worker word carries @int@ (the driver nest
-- binds every level word at @int@); a level sat closure, the level
-- result binder, or a proven value external (@[]@, @stdout@, @True@)
-- carries @lifted@ (every sat and result binder is proof-fresh at
-- @lifted@ and every value external is proof-declared at @lifted@);
-- a level prefix static carries @addr@ (proved as an owned
-- address-bytes string static). Anything outside the proven scope
-- refuses with the existing owed message. No whole-document binder
-- scan: unrelated top-level RHS reuse of a scope-local identity can
-- never move these spellings.
printActualRep :: MainPrintFinale -> LM.Identity -> AstIdent -> Either String String
printActualRep finale wanted actual
  | actual == voidPrimIdentity = Right (identName voidFormal0)
  | actual `elem` [mplWord row | row <- mpfLevels finale] = Right "int"
  | actual `elem` liftedScope = Right "lifted"
  | actual `elem` [mplStatic row | row <- mpfLevels finale] = Right "addr"
  | otherwise = Left (owedWMainMessage wanted)
  where
    liftedScope =
      [mplSatOuter row | row <- mpfLevels finale]
        ++ [mplSatInner row | row <- mpfLevels finale]
        ++ [mplResult row | row <- mpfLevels finale]
        ++ [mpfNil finale, mpfStdout finale, mpfTrue finale]

-- | The value-static identities the print finale needs, in call
-- order: the @[]@ nil, the @stdout@ thunk, the @True@ flag, then one
-- address-bytes prefix slot per print level in nest order. Proven
-- from the driver proof's finale (which proves every callee and
-- static through the document tables) plus the per-level rows; the
-- identities read off the proven finale through the total
-- top-level-identity gate.
printValueStaticKeys :: AstDoc -> LM.Identity -> Either String [LM.Identity]
printValueStaticKeys doc wanted = do
  finale <- wmainPrintFinale doc wanted
  nilKey <- staticKey (mpfNil finale)
  stdoutKey <- staticKey (mpfStdout finale)
  trueKey <- staticKey (mpfTrue finale)
  prefixKeys <- mapM (staticKey . mplStatic) (mpfLevels finale)
  Right (nilKey : stdoutKey : trueKey : prefixKeys)
  where
    staticKey ident = case printIdentityKey ident of
      Right key -> Right key
      Left _ -> Left (owedWMainMessage wanted)

-- | Check one driver result-combination spine against the validated
-- import declaration and project the word-reload plan: int actuals in
-- argument order take lanes @w[0]@ up from the named bank slots, void
-- positions take exactly the erased actuals. Returns the
-- @(destLane, srcBankSlot)@ pairs the final resume reloads.
checkDriverTailPositions :: AstDoc -> [AstIdent] -> LM.Identity -> LM.Import -> [AstArg] -> Either String [(Int, Int)]
checkDriverTailPositions doc binders target importDecl actuals = do
  unless (LM.importArity importDecl == length actuals)
    (Left ("stm-main sequencing driver import decl arity disagrees with its spine: "
      ++ LM.prettyIdentity target))
  unless (length (LM.importArgReps importDecl) == length actuals)
    (Left ("stm-main sequencing driver import decl reps disagree with its spine: "
      ++ LM.prettyIdentity target))
  let slots = zip binders [1..]
      laneOf (rep, arg) = case (rep, arg) of
        ("void", AstVar actual)
          | actual == voidPrimIdentity || actual == voidFormal0
            || isDeclaredErasedToken doc actual -> Right Nothing
        ("int", AstVar actual) -> case lookup actual slots of
          Just slot -> Right (Just slot)
          Nothing -> Left ("stm-main sequencing driver result position needs a saved $wrun word: "
            ++ LM.prettyIdentity target)
        _ -> Left ("stm-main sequencing driver result position disagrees with its import declaration: "
          ++ LM.prettyIdentity target)
  positioned <- mapM laneOf (zip (LM.importArgReps importDecl) actuals)
  Right [(lane, slot) | (lane, Just slot) <- zip [0..] positioned]

-- | Save the incoming worker word from the @w[0]@ result lane into
-- bank lane @slot@: the level's word stages there for the next
-- dispatch. Bank lanes are staging only, never suspension
-- survivors: every entered worker jumps (transitively) to an
-- imported callee, which may legally write any bank but @w[0]@
-- while returning its one @Int@, so caller-live words additionally
-- ride explicit Haskell frame word slots ('pushFrameWords') across
-- every suspension. Lanes exist 0-63 per @Abi.REGISTER_CAPACITY@.
saveWordBank :: Int -> [FinishedOp]
saveWordBank slot = moveWordBank slot 0

-- | Move one word bank lane to another with no Java-local carrier:
-- the exact bank window 'saveWordBank' pins, generalized to the
-- destination lane. Straight-line staging only: no suspension falls
-- between the load and the store.
moveWordBank :: Int -> Int -> [FinishedOp]
moveWordBank dest src =
  [ FLoadRef 1
  , FGetField fiberClass "w" "[J"
  , FLdcInt dest
  , FLoadRef 1
  , FGetField fiberClass "w" "[J"
  , FLdcInt src
  , FArrayLoadLong
  , FArrayStoreLong
  ]

-- | Restore frame-saved words into their bank lanes: the matching
-- pops for one predecessor's 'pushFrameWords'. Pops run deepest
-- push first (LIFO), so each lane restores from its own slot.
-- Straight-line staging only, exactly like the bank windows above.
restoreFrameWords :: [Int] -> [FinishedOp]
restoreFrameWords lanes = concatMap restore (reverse lanes)
  where
    restore lane =
      [ FLoadRef 1
      , FGetField fiberClass "w" "[J"
      , FLdcInt lane
      , FLoadRef 1
      , FInvokeVirtual fiberClass "popW" "()J"
      , FArrayStoreLong
      ]

-- | Frame-preserve live bank lanes across the entered call: each
-- lane's word rides an explicit Haskell frame word slot (@Fiber.pushW@,
-- the @ws@ stack the callee's bank writes cannot reach), popped by
-- the pushed resume with the matching @savedW@ metadata ('restoreFrameWords').
-- Never a Java local: locals die with the dispatching method.
pushFrameWords :: [Int] -> [FinishedOp]
pushFrameWords lanes = concatMap push lanes
  where
    push lane =
      [ FLoadRef 1
      , FLoadRef 1
      , FGetField fiberClass "w" "[J"
      , FLdcInt lane
      , FArrayLoadLong
      , FInvokeVirtual fiberClass "pushW" "(J)V"
      ]

-- | Stage one proven statics slot into a reference bank lane: the
-- exact @loadStaticWith@\/@bankWriteR@ window the existing R4 lane
-- emits ('ModuleRefTailLower.emitBank' for @StaticBank@), with the
-- owner threading through so the window names the owning module.
stageStaticRef :: String -> Int -> Int -> [FinishedOp]
stageStaticRef owner dest slot =
  [ FLoadRef 1
  , FGetField fiberClass "r" "[Ljava/lang/Object;"
  , FLdcInt dest
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt slot
  , FArrayLoad
  , FArrayStore
  ]

-- | Read one word bank lane as a stack value: the load half of the
-- exact bank window 'moveWordBank' pins. Straight-line staging
-- only: no suspension falls between the load and its consumer.
bankReadWord :: Int -> [FinishedOp]
bankReadWord lane =
  [ FLoadRef 1
  , FGetField fiberClass "w" "[J"
  , FLdcInt lane
  , FArrayLoadLong
  ]

-- | Write one word bank lane from a stack value: the store half of
-- the exact bank window 'moveWordBank' pins. Straight-line staging
-- only, exactly like the bank windows above.
bankWriteWord :: Int -> [FinishedOp] -> [FinishedOp]
bankWriteWord lane value =
  [ FLoadRef 1
  , FGetField fiberClass "w" "[J"
  , FLdcInt lane
  ] ++ value ++ [FArrayStoreLong]

-- | Write one reference bank lane from a method-local value: the
-- reference-bank parallel of 'bankWriteWord' over the same pinned
-- bank shape 'stageStaticRef' uses. Straight-line staging only.
bankWriteRef :: Int -> [FinishedOp] -> [FinishedOp]
bankWriteRef lane value =
  [ FLoadRef 1
  , FGetField fiberClass "r" "[Ljava/lang/Object;"
  , FLdcInt lane
  ] ++ value ++ [FArrayStore]

-- | Method-local slots for the captured-closure allocation: the
-- fresh thunk (published to the @hPutStr2@ call position or the
-- @unpackAppendCString#@ tail position), then the word and
-- reference prefix arrays the captured-array window copies. Slots
-- 0-1 are the receiver and fiber; max_locals is 5 wherever an
-- allocation lands.
thunkLocalSlot :: Int
thunkLocalSlot = 2

thunkWordsSlot :: Int
thunkWordsSlot = 3

thunkRefsSlot :: Int
thunkRefsSlot = 4

-- | Allocate one captured-word print @Thunk@ through the exact
-- captured-array window: scratch-stage the banked word into lane 0,
-- copy the @(1, 0)@ prefix through
-- @HeapClosureOps.captureWords@\/@captureRefs@ into method locals,
-- and construct @Thunk(Info, words, refs)@ against the owned
-- @infos@ window at the level's private THUNK index. Reuses only
-- the existing RTS constructor the lexical slice already pins
-- ('ModuleLexicalThunkMethods.thunkAllocation'); invents no new
-- factory. The scratch stage keeps the array-ctor window shape
-- identical at every site (a self-copy where the word already
-- rides lane 0). Straight-line allocation only: the caller stages
-- the fresh thunk into its call position before any suspension.
allocCaptureThunk :: String -> Int -> Int -> [FinishedOp]
allocCaptureThunk owner wordLane infoIdx =
  bankWriteWord 0 (bankReadWord wordLane)
  ++ [ FLoadRef 1
     , FGetField fiberClass "w" "[J"
     , FLdcInt 1
     , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J"
     , FStoreRef thunkWordsSlot
     , FLoadRef 1
     , FGetField fiberClass "r" "[Ljava/lang/Object;"
     , FLdcInt 0
     , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;"
     , FStoreRef thunkRefsSlot
     , FNew "ghcjvm.rts.Thunk"
     , FDup
     , FLoadRef 0
     , FGetField owner "infos" "[Lghcjvm/rts/Info;"
     , FLdcInt infoIdx
     , FArrayLoad
     , FLoadRef thunkWordsSlot
     , FLoadRef thunkRefsSlot
     , FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"
     , FStoreRef thunkLocalSlot
     ]

-- | Resolve one print operand through the statics table against its
-- call position: the slot must exist exactly once and carry the
-- kind the position demands (a lifted-compatible evaluated-value
-- kind at a value position, raw address bytes at an address
-- position), mirroring 'ModuleRefTailLower.staticOperand'. Raw
-- address bytes never bank at a value position and lifted values
-- never bank at an address position; imports members without such a
-- slot, and every other unknown identity, refuse as unproven.
requirePrintStatic :: RefContext -> LM.Identity -> String -> (RefStaticKind -> Bool) -> Either String Int
requirePrintStatic ctx ident role isValue =
  case [n | (n, slot) <- zip [0 :: Int ..] (rcStatics ctx), slot == ident] of
    [n] -> case lookup ident (rcStaticKinds ctx) of
      Just kind
        | isValue kind -> Right n
        | otherwise ->
            Left ("stm-main print " ++ role ++ " static kind disagrees with its call position: "
              ++ LM.prettyIdentity ident)
      Nothing ->
        Left ("stm-main print " ++ role ++ " has no proven static kind: "
          ++ LM.prettyIdentity ident)
    [] -> Left ("stm-main print " ++ role ++ " has no proven static slot: "
      ++ LM.prettyIdentity ident)
    _ -> Left ("stm-main print statics table duplicates " ++ LM.prettyIdentity ident)

-- | Resolve one print value operand: a proven statics slot with a
-- lifted-compatible evaluated-value kind.
requirePrintValueStatic :: RefContext -> LM.Identity -> String -> Either String Int
requirePrintValueStatic ctx ident role =
  requirePrintStatic ctx ident role isValue
  where
    isValue RefCafCell = True
    isValue RefEvaluatedClosure = True
    isValue RefConValue = True
    isValue _ = False

-- | Resolve one print address operand: a proven statics slot with
-- raw address bytes.
requirePrintAddrStatic :: RefContext -> LM.Identity -> String -> Either String Int
requirePrintAddrStatic ctx ident role =
  requirePrintStatic ctx ident role isAddr
  where
    isAddr RefAddressBytes = True
    isAddr _ = False

-- | Demand one print-call import declaration plus its imports-table
-- position: the coordinator-derived rows the R4 lane resolves,
-- reused unchanged here, with the call's exact arity and argument
-- contract verified position by position and the lifted result
-- pinned (the result rides @r[0]@ into the call's resume).
requirePrintImport :: RefContext -> LM.Identity -> String -> Int -> [String] -> Either String (LM.Import, Int)
requirePrintImport ctx target role arity reps = do
  (decl, pos) <- requireImport target ctx
  unless (LM.importArity decl == arity)
    (Left ("stm-main print " ++ role ++ " import decl arity disagrees with its call: "
      ++ LM.prettyIdentity target))
  unless (LM.importArgReps decl == reps)
    (Left ("stm-main print " ++ role ++ " import decl reps disagree with its call: "
      ++ LM.prettyIdentity target))
  unless (LM.importResultReps decl == Just ["lifted"])
    (Left ("stm-main print " ++ role ++ " import decl result disagrees with the lifted protocol: "
      ++ LM.prettyIdentity target))
  Right (decl, pos)

-- | Resolve one print-finale identity proved from the source: the
-- proof guarantees a total top-level identity, so only an internal
-- mismatch can fail here, never a source deviation.
printIdentityKey :: AstIdent -> Either String LM.Identity
printIdentityKey ident = case bindingIdentity ident of
  Just key -> Right key
  Nothing -> Left "internal: stm-main print finale identity is not a top-level value"

-- | Reload saved words into the positional int lanes for an imported
-- final tail: every needed bank slot lands in a scratch word local
-- first (Java locals are method-private scratch here -- no
-- suspension falls between the loads and the dispatch), then each
-- positional lane is stored. The two-phase order is sound against
-- overlapping lanes.
reloadWordBank :: [(Int, Int)] -> [FinishedOp]
reloadWordBank plan =
  concatMap (\src -> bankLoadWord src (localOf src)) srcs
  ++ concatMap (\(lane, src) -> bankStoreWord (localOf src) lane) plan
  where
    -- See Note [B3 Native Plan Stm Perf]: last-occurrence dedup plus
    -- one position index replace the quadratic 'nub' fold and the
    -- per-lane linear 'localOf' scans; missing lanes fall back to the
    -- old past-the-end slot exactly as before.
    srcs = ordNubLastOn id [src | (_, src) <- plan]
    srcPos = Map.fromList (zip srcs [0..])
    localOf src = 2 + 2 * Map.findWithDefault (length srcs) src srcPos
    bankLoadWord src local =
      [ FLoadRef 1
      , FGetField fiberClass "w" "[J"
      , FLdcInt src
      , FArrayLoadLong
      , FStoreWord local
      ]
    bankStoreWord local lane =
      [ FLoadRef 1
      , FGetField fiberClass "w" "[J"
      , FLdcInt lane
      , FLoadWord local
      , FArrayStoreLong
      ]

-- | Lower the sequencing driver through the NEW bounded multi-resume
-- family: the entry reserves its frame slot, pushes the first resume
-- and enters the first worker; each middle resume pops its frame and
-- its frame-saved words, saves its word, frame-preserves the live
-- words, pushes the next resume and enters the next worker; the
-- final resume pops its frame and its frame-saved words, saves its
-- word, and dispatches the proven tail. Caller-live words ride
-- explicit Haskell frame word slots (@pushW@\/@popW@ with truthful
-- @savedW@ metadata) across every entered call: the entered worker
-- jumps (transitively) to an imported callee, which may legally
-- write any bank but @w[0]@, so bank lanes alone never survive a
-- suspension. A direct tail reloads the saved words into the
-- positional lanes and jumps; the print finale allocates the
-- level's captured-word @Thunk@s and enters only the proven
-- @hPutStr2@ import per level ('lowerDriverPrintFinal'). No Haskell
-- state rides Java locals or frames across a safe point.
lowerMainWMainMethods :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainWMainMethods ctx docHash srcHash doc item = do
  validateRefContext doc ctx
  owner <- ownerOf doc
  key <- singleItemKey item
  proof <- mainWMainProof doc key
  entry <- requireDecl "driver entry" ctx key Function 1
  let levels = mwmLevels proof
      binders = map snd levels
      entryIdx = ridInfoIndex entry
  workerDecls <- mapM (\(worker, _) -> requireDecl "driver worker" ctx worker Function 2) levels
  resumeDecls <- mapM (\level -> requireRoleDecl ctx key (driverResumeRole level) (entryIdx + level))
    [1 .. length levels]
  (firstWorkerDecl, firstResumeDecl) <- case (workerDecls, resumeDecls) of
    (w : _, r : _) -> Right (w, r)
    _ -> Left "internal: stm-main sequencing driver has no proven workers"
  let entryInfo =
        MethodInfo entryIdx Function (ridLabel entry) 1 0 0 0 0 False
      entryCode =
        reserveBlock "reserve" 0 1 (ridLabel entry ++ "_ok")
        ++ pushResumeInfo owner (ridInfoIndex firstResumeDecl)
        ++ setNextOwned owner (ridInfoIndex firstWorkerDecl)
        ++ continueEpilogue
      entryMethod = mkMainMethod owner docHash srcHash key entry entryInfo entryCode 2
      midResume level resumeDecl nextResumeDecl workerDecl =
        mkMainMethod owner docHash srcHash key resumeDecl
          (MethodInfo (ridInfoIndex resumeDecl) ReturnPoint (ridLabel resumeDecl) 1 1 0 (level - 1) 0 False)
          ( reserveBlock "reserveCurrentSegment" level 1 (ridLabel resumeDecl ++ "_ok")
            ++ popFrameInfo
            ++ restoreFrameWords [1 .. level - 1]
            ++ saveWordBank level
            ++ pushFrameWords [1 .. level]
            ++ pushResumeInfo owner (ridInfoIndex nextResumeDecl)
            ++ setNextOwned owner (ridInfoIndex workerDecl)
            ++ continueEpilogue
          ) 2
      midMethods =
        [ midResume level resumeDecl nextResumeDecl workerDecl
        | (level, resumeDecl, nextResumeDecl, workerDecl)
          <- zip4 [1..] resumeDecls (drop 1 resumeDecls) (drop 1 workerDecls)
        ]
  tailMethods <- case mwmTail proof of
    WMainDirect directTail ->
      lowerDriverDirectFinal ctx docHash srcHash doc owner key binders levels directTail resumeDecls
    WMainPrint finale ->
      lowerDriverPrintFinal ctx docHash srcHash owner key entryIdx levels resumeDecls finale
  Right (entryMethod : midMethods ++ tailMethods)
  where
    zip4 (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4 as bs cs ds
    zip4 _ _ _ _ = []

-- | Lower the direct-tail end of the sequencing driver: the final
-- resume pops its frame and its frame-saved words, saves its word,
-- reloads the saved words into the positional int lanes and
-- dispatches the proven direct tail. The reload-then-jump is one
-- straight-line region with no suspension between, so the positional
-- banks are sound here; every earlier suspension crossed on frame
-- words.
lowerDriverDirectFinal :: RefContext -> String -> String -> AstDoc -> String -> LM.Identity -> [AstIdent]
  -> [(LM.Identity, AstIdent)] -> MainContTail -> [RefInfoDecl] -> Either String [FinishedMethod]
lowerDriverDirectFinal ctx docHash srcHash doc owner key binders levels directTail resumeDecls = do
  (finalDispatch, reloadPlan) <- case directTail of
    ContTailOwned target count -> do
      targetDecl <- requireDecl "driver result target" ctx target Function count
      Right (setNextOwned owner (ridInfoIndex targetDecl), [])
    ContTailImport target actuals -> do
      (importDecl, pos) <- requireImport target ctx
      plan <- checkDriverTailPositions doc binders target importDecl actuals
      Right (setNextImport owner pos, plan)
    ContTailRebox _ ->
      Left "internal: stm-main sequencing driver tail is never a rebox"
  finalResumeDecl <- case reverse resumeDecls of
    (r : _) -> Right r
    _ -> Left "internal: stm-main sequencing driver has no proven resumes"
  let finalSrcs = ordNubLastOn id
        [src | (_, src) <- reloadPlan]
      finalMaxLocals = 2 + 2 * length finalSrcs
      finalMethod = mkMainMethod owner docHash srcHash key finalResumeDecl
        (MethodInfo (ridInfoIndex finalResumeDecl) ReturnPoint (ridLabel finalResumeDecl)
          1 1 0 (length levels - 1) 0 False)
        ( popFrameInfo
          ++ restoreFrameWords [1 .. length levels - 1]
          ++ saveWordBank (length levels)
          ++ reloadWordBank reloadPlan
          ++ finalDispatch
          ++ continueEpilogue
        ) finalMaxLocals
  Right [finalMethod]

-- | Lower the print-finale end of the sequencing driver through
-- captured lazy closures: the final worker resume pops its frame and
-- its frame-saved words, saves its word, allocates the first
-- level's outer @Thunk@ and enters the proven @hPutStr2@ import with
-- it; each non-last @hPutStr2@ resume pops its frame, restores the
-- words still live, allocates the next level's outer @Thunk@ and
-- enters @hPutStr2@ again; the last @hPutStr2@ resume pops its frame
-- and returns the final result with @Abi.RETURN@ as the empty driver
-- value. Every allocating resume frame-preserves the words still
-- live past its call ('pushFrameWords' with the matching @savedW@
-- metadata). No resume enters @itos@ or @unpackAppendCString#@:
-- those imports run only inside the per-level private @THUNK@
-- bodies ('printLevelMethods'), so a callee that ignores its lazy
-- string argument never enters the raising inner closure. All three
-- callees are the compiled Haskell functions resolved through the
-- validated import declarations -- never reimplemented, never a
-- hand-coded printout.
lowerDriverPrintFinal :: RefContext -> String -> String -> String -> LM.Identity -> Int
  -> [(LM.Identity, AstIdent)] -> [RefInfoDecl] -> MainPrintFinale -> Either String [FinishedMethod]
lowerDriverPrintFinal ctx docHash srcHash owner key entryIdx levels resumeDecls finale = do
  let printLevels = mpfLevels finale
      count = length levels
  unless (length printLevels == count)
    (Left "internal: stm-main print finale levels disagree with the worker nest")
  finalResumeDecl <- case reverse resumeDecls of
    (r : _) -> Right r
    _ -> Left "internal: stm-main sequencing driver has no proven resumes"
  itosKey <- printIdentityKey (mpfItos finale)
  unpackKey <- printIdentityKey (mpfUnpack finale)
  hputKey <- printIdentityKey (mpfHPut finale)
  nilKey <- printIdentityKey (mpfNil finale)
  stdoutKey <- printIdentityKey (mpfStdout finale)
  trueKey <- printIdentityKey (mpfTrue finale)
  (_, itosPos) <- requirePrintImport ctx itosKey "itos" 2 ["int", "lifted"]
  (_, unpackPos) <- requirePrintImport ctx unpackKey "unpackAppendCString#" 2 ["addr", "lifted"]
  (_, hputPos) <- requirePrintImport ctx hputKey "hPutStr2" 4 ["lifted", "lifted", "lifted", "void"]
  nilSlot <- requirePrintValueStatic ctx nilKey "nil"
  stdoutSlot <- requirePrintValueStatic ctx stdoutKey "stdout"
  trueSlot <- requirePrintValueStatic ctx trueKey "true"
  staticSlots <- mapM (\row -> do
    staticKey <- printIdentityKey (mplStatic row)
    requirePrintAddrStatic ctx staticKey "prefix") printLevels
  printDecls <- mapM (\level -> do
    outerDecl <- requirePrintThunkDecl ctx key (printThunkRole level "outer")
      (entryIdx + count + 3 * (level - 1) + 1)
    innerDecl <- requirePrintThunkDecl ctx key (printThunkRole level "inner")
      (entryIdx + count + 3 * (level - 1) + 2)
    hputDecl <- requireRoleDecl ctx key (printResumeRole level "hput")
      (entryIdx + count + 3 * (level - 1) + 3)
    Right (outerDecl, innerDecl, hputDecl)) [1 .. count]
  let firstOuterIdx = case printDecls of
        ((outerDecl, _, _) : _) -> ridInfoIndex outerDecl
        _ -> ridInfoIndex finalResumeDecl
      firstHputDecl = case printDecls of
        ((_, _, hputDecl) : _) -> hputDecl
        _ -> finalResumeDecl
      firstResumeCode =
        reserveBlock "reserveCurrentSegment" (count - 1) 1 (ridLabel finalResumeDecl ++ "_ok")
        ++ popFrameInfo
        ++ restoreFrameWords [1 .. count - 1]
        ++ saveWordBank count
        ++ allocCaptureThunk owner 1 firstOuterIdx
        ++ bankWriteRef 1 [FLoadRef thunkLocalSlot]
        ++ stageStaticRef owner 0 stdoutSlot
        ++ stageStaticRef owner 2 trueSlot
        ++ pushFrameWords [2 .. count]
        ++ pushResumeInfo owner (ridInfoIndex firstHputDecl)
        ++ setNextImport owner hputPos
        ++ continueEpilogue
      firstResumeMethod = mkMainMethod owner docHash srcHash key finalResumeDecl
        (MethodInfo (ridInfoIndex finalResumeDecl) ReturnPoint (ridLabel finalResumeDecl)
          1 1 0 (count - 1) 0 False)
        firstResumeCode 5
      stageMethods =
        [ stage
        | (i, staticSlot, (outerDecl, innerDecl, hputDecl))
          <- zip3 [1..] staticSlots printDecls
        , stage <- printLevelMethods owner docHash srcHash key count i staticSlot
            nilSlot stdoutSlot trueSlot itosPos unpackPos hputPos printDecls (outerDecl, innerDecl, hputDecl)
        ]
  Right (firstResumeMethod : stageMethods)

-- | Mint the three print rows for one finale level: the @hPutStr2@
-- stager resume plus the level's two private captured-closure
-- bodies. The resume pops the @count - i@ words its predecessor
-- frame-preserved, consumes word @i + 1@ into the next level's outer
-- thunk, carries @count - i - 1@ words across its own call, and
-- pushes the next level's resume; the last level's resume instead
-- pops its frame and returns @Abi.RETURN@ with the final @hPutStr2@
-- result as the empty driver value (the @main1@ resume binds nothing
-- from it). The outer body is the entered updatable closure: it
-- allocates the inner thunk capturing the RTS-staged word and
-- tail-calls the proven @unpackAppendCString#@ import with the
-- level prefix and the inner thunk. The inner body is the entered
-- single-entry closure: it tail-calls the proven @itos@ import with
-- the RTS-staged word and the @[]@ static. Neither private body
-- pushes, pops or reserves: each is one straight-line transfer the
-- RTS ENTER stages the captured word for.
printLevelMethods :: String -> String -> String -> LM.Identity -> Int -> Int -> Int
  -> Int -> Int -> Int -> Int -> Int -> Int -> [(RefInfoDecl, RefInfoDecl, RefInfoDecl)]
  -> (RefInfoDecl, RefInfoDecl, RefInfoDecl) -> [FinishedMethod]
printLevelMethods owner docHash srcHash key count i staticSlot nilSlot stdoutSlot trueSlot
    itosPos unpackPos hputPos printDecls (outerDecl, innerDecl, hputDecl) =
  [ hputMethod, outerMethod, innerMethod ]
  where
    live = [i + 1 .. count]
    kept = [i + 2 .. count]
    -- The reserve covers the NEXT frame the resume pushes (the
    -- kept words plus the pushed resume), while the MethodInfo
    -- @savedW@ below describes the CURRENT frame the resume pops
    -- (the live words the predecessor pushed): the two differ by
    -- the consumed lane @i + 1@.
    saved = count - i - 1
    incoming = count - i
    nextHputDecl = case drop i printDecls of
      ((_, _, nextHput) : _) -> nextHput
      _ -> hputDecl
    nextOuterIdx = case drop i printDecls of
      ((nextOuter, _, _) : _) -> ridInfoIndex nextOuter
      _ -> ridInfoIndex outerDecl
    hputMethod
      | i < count = mkMainMethod owner docHash srcHash key hputDecl
          (MethodInfo (ridInfoIndex hputDecl) ReturnPoint (ridLabel hputDecl) 1 0 1 incoming 0 False)
          ( reserveBlock "reserveCurrentSegment" saved 1 (ridLabel hputDecl ++ "_ok")
            ++ popFrameInfo
            ++ restoreFrameWords live
            ++ allocCaptureThunk owner (i + 1) nextOuterIdx
            ++ bankWriteRef 1 [FLoadRef thunkLocalSlot]
            ++ stageStaticRef owner 0 stdoutSlot
            ++ stageStaticRef owner 2 trueSlot
            ++ pushFrameWords kept
            ++ pushResumeInfo owner (ridInfoIndex nextHputDecl)
            ++ setNextImport owner hputPos
            ++ continueEpilogue
          ) 5
      | otherwise = mkMainMethod owner docHash srcHash key hputDecl
          (MethodInfo (ridInfoIndex hputDecl) ReturnPoint (ridLabel hputDecl) 1 0 1 0 0 False)
          ( popFrameInfo
            ++ continueReturnEpilogue
          ) 2
    outerMethod = mkMainMethod owner docHash srcHash key outerDecl
      (MethodInfo (ridInfoIndex outerDecl) Thunk (ridLabel outerDecl) 1 1 0 1 0 True)
      ( allocCaptureThunk owner 0 (ridInfoIndex innerDecl)
        ++ stageStaticRef owner 0 staticSlot
        ++ bankWriteRef 1 [FLoadRef thunkLocalSlot]
        ++ setNextImport owner unpackPos
        ++ continueEpilogue
      ) 5
    innerMethod = mkMainMethod owner docHash srcHash key innerDecl
      (MethodInfo (ridInfoIndex innerDecl) Thunk (ridLabel innerDecl) 1 1 0 1 0 True)
      ( stageStaticRef owner 0 nilSlot
        ++ setNextImport owner itosPos
        ++ continueEpilogue
      ) 2

-- | The final epilogue returning @Abi.RETURN@ (2): the last print
-- result rides @r[0]@ as the empty driver value.
continueReturnEpilogue :: [FinishedOp]
continueReturnEpilogue = [FLdcInt 2, FIReturn]

-- --------------------------------------------- unit continuation
--
-- @main1@ cases on the driver application with the unit alternative
-- and rebuilds the lifted result: either a proven direct tail or the
-- source-declared nullary constructor (the @()@ the capture rebuilds
-- under the erased @MkSolo#@ wrapper) allocated through the
-- source-bound @cons@ window as @Con$C0@.

-- | The canonical @MkSolo#@ constructor identity: the erased wrapper
-- the unit continuation rebuilds under (see 'unitHashConIdent' for
-- why the comparison is a full identity).
mkSoloConIdent :: AstIdent
mkSoloConIdent =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "d" "MkSolo#" Nothing Nothing

-- | The proven @main1@ tail: a direct owned or imported tail over no
-- word binders (the driver returns empty), or the nullary
-- constructor rebuild whose @cons[]@ index resolves through the
-- validated source-bound constructor table.
data MainMain1Tail
  = Main1TailImport LM.Identity [AstArg]
  | Main1TailOwned LM.Identity Int
  | Main1TailUnit AstIdent
  deriving (Eq, Show)

-- | The complete source proof for a @main1@ unit continuation: the
-- proven sequencing driver it suspends on and the proven tail
-- implementing the lifted result.
data MainMain1Proof = MainMain1Proof
  { mm1Driver :: LM.Identity
  , mm1Tail :: MainMain1Tail
  } deriving (Eq, Show)

-- | Resume-role decl identity for the unit continuation: the single
-- resume row the coordinator places beside the entry FUNCTION decl
-- at entry+1.
mainMain1ResumeKey :: LM.Identity -> LM.Identity
mainMain1ResumeKey key = resumeRoleKey key "resume"

-- | Prove one identity is a @main1@ unit continuation: the loose
-- family classification first, then the exact spine -- one erased
-- formal, lifted result, no dead-end marker, a unit case over the
-- saturated driver application with the single @(##)@ alternative --
-- and a tail that is either a proven direct tail (over no words: the
-- driver returns empty, so int positions refuse) or the nullary
-- constructor rebuild of a source-declared constructor under the
-- erased @MkSolo#@ wrapper. The driver itself must prove as a full
-- sequencing driver: @main1@ can only enter a driver that lowers.
-- Anything else refuses with the kept owed message.
mainMain1Proof :: AstDoc -> LM.Identity -> Either String MainMain1Proof
mainMain1Proof doc wanted = do
  case classifyMainBinding doc wanted of
    Right KindMain1Unit -> Right ()
    Right _ -> Left ("stm-main entry is not a unit continuation: " ++ LM.identName wanted)
    Left why -> Left why
  item <- case mainBindingMatches doc wanted of
    [found] -> Right found
    [] -> Left "stm-main entry is missing from the source document"
    _ -> Left "stm-main entry is not unique in the source document"
  (binder, rhs) <- case item of
    AstBindGroup False [AstBind b r] -> Right (b, r)
    AstBindGroup True _ ->
      Left "stm-main source entry belongs to a recursive binding group"
    AstBindGroup False _ ->
      Left "stm-main entry is not a single binding"
    AstString _ _ ->
      Left "stm-main unit continuation is not a string static"
  entryKey <- checkMainTopBinder doc binder
  unless (entryKey == wanted)
    (Left "stm-main entry is not unique in the source document")
  (bodyReps, bodyDeadEnd, body) <- case rhs of
    AstClosure update _ free [void] bdy typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left "stm-main unit continuation is not a reentrant closure")
      unless (null free)
        (Left "stm-main unit continuation captures free variables")
      unless (isExactVoid void)
        (Left "stm-main unit continuation formal is not the erased void formal")
      Right (typeReps, deadEnd, bdy)
    AstClosure _ _ _ _ _ _ _ ->
      Left "stm-main unit continuation does not carry exactly one formal"
    AstConRhs _ _ _ _ ->
      Left "stm-main unit continuation is not a function closure"
  unless (bodyDeadEnd == Nothing)
    (Left "stm-main unit continuation closure carries a dead-end marker")
  unless (bodyReps == Just [AstRep "lifted"])
    (Left "stm-main unit continuation result is not lifted")
  (driverFun, caseBinder, altCon, tailRhs) <- case body of
    AstCase (AstApp fun [AstVar voidArg]) bndr _ [AstAlt (DataAlt con) [] unitTail]
      | voidArg == voidPrimIdentity -> Right (fun, bndr, con, unitTail)
      | otherwise -> Left "stm-main unit continuation actual is not the erased void#"
    AstCase _ _ _ _ ->
      Left "stm-main unit continuation body is not a unit case over the driver"
    _ -> Left "stm-main unit continuation body is not a case over the driver"
  unless (binderReps caseBinder == [])
    (Left "stm-main unit continuation case binder is not the unit result")
  unless (altCon == unitHashConIdent)
    (Left "stm-main unit continuation alternative is not the unit constructor")
  driverKey <- case bindingIdentity driverFun of
    Just key_
      | LM.identUnit key_ == astUnit doc
      , LM.identModule key_ == astModule doc
      , identParent driverFun == Nothing -> Right key_
    _ -> Left "stm-main unit continuation driver is not an owned Main driver"
  case mainWMainProof doc driverKey of
    Right _ -> Right ()
    Left _ -> Left (owedMain1Message wanted)
  tailProof <- case tailRhs of
    AstApp target tactuals -> checkMain1Tail doc wanted target tactuals
    AstCon outer [innerArg] _ -> checkMain1Rebuild doc wanted outer innerArg
    _ -> Left (owedMain1Message wanted)
  Right (MainMain1Proof driverKey tailProof)

-- | Prove the unit-continuation result is a direct tail over no
-- words: an owned void-only global jump or an imported tail with
-- erased-only actuals. Int positions refuse (no word is in scope),
-- as does any other target.
checkMain1Tail :: AstDoc -> LM.Identity -> AstIdent -> [AstArg] -> Either String MainMain1Tail
checkMain1Tail doc wanted target tactuals = do
  targetKey <- case bindingIdentity target of
    Just key -> Right key
    Nothing -> Left "stm-main unit continuation result target is not a top-level value"
  if isOwnGlobal doc target
    then case ownedContTail doc target targetKey tactuals of
      Right (ContTailOwned _ count) -> Right (Main1TailOwned targetKey count)
      Right _ -> Left "internal: stm-main owned tail proof changed shape"
      Left why -> Left why
    else if target `elem` importedFunctions doc
      then importMain1Tail doc wanted target targetKey tactuals
      else Left "stm-main unit continuation result target is neither an owned global nor a declared import"

-- | Prove an imported unit tail up to the declaration: unique
-- function external, matching arity, erased-only actuals.
importMain1Tail :: AstDoc -> LM.Identity -> AstIdent -> LM.Identity -> [AstArg] -> Either String MainMain1Tail
importMain1Tail doc wanted target targetKey tactuals = do
  extArity <- case
    [ arity
    | AstExternal ident arity lf _ _ _ <- astExternals doc
    , ident == target
    , lf == "function"
    ] of
    [arity] -> Right arity
    [] -> Left "stm-main unit continuation import target lacks a unique function external declaration"
    _ -> Left "stm-main unit continuation import target is declared more than once"
  unless (extArity == fromIntegral (length tactuals))
    (Left "stm-main unit continuation import tail arity disagrees with its spine")
  mapM_ (checkMain1TailActual doc wanted) tactuals
  Right (Main1TailImport targetKey tactuals)

-- | One unit-tail actual: erased only, since no word is in scope.
checkMain1TailActual :: AstDoc -> LM.Identity -> AstArg -> Either String ()
checkMain1TailActual doc wanted arg = case arg of
  AstVar v
    | v == voidPrimIdentity -> Right ()
    | v == voidFormal0 -> Right ()
    | isDeclaredErasedToken doc v -> Right ()
    | otherwise -> Left (owedMain1Message wanted)
  _ -> Left (owedMain1Message wanted)

-- | Prove the unit-continuation result rebuilds a source-declared
-- nullary constructor under the erased @MkSolo#@ wrapper: the lifted
-- result IS the allocated object. The constructor must be declared
-- in the source constructor table with no fields; its @cons[]@
-- index resolves at lowering through the validated table.
checkMain1Rebuild :: AstDoc -> LM.Identity -> AstIdent -> AstArg -> Either String MainMain1Tail
checkMain1Rebuild doc wanted outer innerArg = do
  unless (outer == mkSoloConIdent)
    (Left (owedMain1Message wanted))
  innerVar <- case innerArg of
    AstVar v -> Right v
    _ -> Left (owedMain1Message wanted)
  conIdent <- case [ con
                   | AstConstructor con _ _ _ (FieldReps reps) <- astConstructors doc
                   , null reps
                   , identUnit con == identUnit innerVar
                   , identModule con == identModule innerVar
                   , identName con == identName innerVar
                   ] of
    [found] -> Right found
    _ -> Left (owedMain1Message wanted)
  Right (Main1TailUnit conIdent)

-- | Check one unit-tail spine against the validated import
-- declaration: every position is void and takes exactly the erased
-- actuals (no word is in scope, so int positions refuse).
checkMain1TailPositions :: AstDoc -> LM.Identity -> LM.Identity -> LM.Import -> [AstArg] -> Either String ()
checkMain1TailPositions doc wanted target importDecl actuals = do
  unless (LM.importArity importDecl == length actuals)
    (Left ("stm-main unit continuation import decl arity disagrees with its spine: "
      ++ LM.prettyIdentity target))
  unless (length (LM.importArgReps importDecl) == length actuals)
    (Left ("stm-main unit continuation import decl reps disagree with its spine: "
      ++ LM.prettyIdentity target))
  mapM_ (checkMain1TailPosition doc wanted target) (zip (LM.importArgReps importDecl) actuals)

-- | See 'checkMain1TailPositions'.
checkMain1TailPosition :: AstDoc -> LM.Identity -> LM.Identity -> (String, AstArg) -> Either String ()
checkMain1TailPosition doc _wanted target (rep, arg) = case (rep, arg) of
  ("void", AstVar actual)
    | actual == voidPrimIdentity || actual == voidFormal0
      || isDeclaredErasedToken doc actual -> Right ()
  _ -> Left ("stm-main unit continuation result position disagrees with its import declaration: "
    ++ LM.prettyIdentity target)

-- | Lower one @main1@ unit continuation: the entry reserves its frame
-- slot, pushes the resume frame and enters the proven driver; the
-- resume pops its frame and implements the proven tail. Direct tails
-- dispatch with @CONTINUE@; the nullary rebuild allocates the @()@
-- object through the source-bound @cons@ window as @Con$C0@ and
-- returns it with @Abi.RETURN@. The rebuild needs the source
-- constructor table: use 'lowerMainMain1MethodsWith' with
-- validated 'MainTables'; the table-free entrypoint reports that
-- precisely instead of emitting against a guessed index.
lowerMainMain1Methods :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainMain1Methods ctx docHash srcHash doc item =
  lowerMainMain1General ctx Nothing docHash srcHash doc item

-- | See 'lowerMainMain1Methods': the full unit family including the
-- nullary constructor rebuild, whose @cons[]@ index resolves through
-- the validated source-bound constructor table.
lowerMainMain1MethodsWith :: RefContext -> MainTables -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainMain1MethodsWith ctx mctx docHash srcHash doc item =
  lowerMainMain1General ctx (Just mctx) docHash srcHash doc item

-- | Shared unit lowering. The nullary fragment is the existing
-- direct-shape allocation window op-for-op (see
-- 'FinishedMethod.validateFinishedMethodWithAlgebraicInfos'
-- @directShape 0 0@: @Con$C0@ over the table-resolved @cons@ info):
-- fresh @Con$C0@, the pinned one-word (8 B) logical charge after
-- successful construction (one header word, no payload -- cf. 16 B
-- for the header-plus-payload @Con$W1@), a Fiber @r[0]@ root before
-- any safe point, then @Abi.RETURN@ with the boxed lifted value.
lowerMainMain1General :: RefContext -> Maybe MainTables -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainMain1General ctx maybeTables docHash srcHash doc item = do
  validateRefContext doc ctx
  owner <- ownerOf doc
  key <- singleItemKey item
  proof <- mainMain1Proof doc key
  entry <- requireDecl "main1 entry" ctx key Function 1
  driverDecl <- requireDecl "main1 driver" ctx (mm1Driver proof) Function 1
  resumeDecl <- requireRoleDecl ctx key "resume" (ridInfoIndex entry + 1)
  (tailCode, tailEpilogue, resumeMaxLocals) <- case mm1Tail proof of
    Main1TailOwned target count -> do
      targetDecl <- requireDecl "main1 result target" ctx target Function count
      Right (setNextOwned owner (ridInfoIndex targetDecl), continueEpilogue, 2)
    Main1TailImport target actuals -> do
      (importDecl, pos) <- requireImport target ctx
      checkMain1TailPositions doc key target importDecl actuals
      Right (setNextImport owner pos, continueEpilogue, 2)
    Main1TailUnit con -> case maybeTables of
      Nothing -> Left (mainMain1TablesMessage key)
      Just mctx -> do
        conIdx <- mainTablesConIndex mctx con []
        Right (unitReturnCode owner conIdx, [FLdcInt 2, FIReturn], 3)
  let entryInfo =
        MethodInfo (ridInfoIndex entry) Function (ridLabel entry) 1 0 0 0 0 False
      resumeInfo =
        MethodInfo (ridInfoIndex resumeDecl) ReturnPoint (ridLabel resumeDecl) 1 0 0 0 0 False
      entryCode =
        reserveBlock "reserve" 0 1 (ridLabel entry ++ "_ok")
        ++ pushResumeInfo owner (ridInfoIndex resumeDecl)
        ++ setNextOwned owner (ridInfoIndex driverDecl)
        ++ continueEpilogue
      resumeCode =
        popFrameInfo
        ++ tailCode
        ++ tailEpilogue
  Right [ mkMainMethod owner docHash srcHash key entry entryInfo entryCode 2
        , mkMainMethod owner docHash srcHash key resumeDecl resumeInfo resumeCode resumeMaxLocals
        ]

-- | The nullary rebuild fragment: the incoming unit value IS the
-- fresh @Con$C0@ over the table-resolved @cons@ info. Reference
-- local 2 (slots 0-1 are the receiver and fiber) rooted at
-- @Fiber.r[0]@.
unitReturnCode :: String -> Int -> [FinishedOp]
unitReturnCode owner conIdx =
  [ FNew "ghcjvm.rts.Con$C0"
  , FDup
  , FLoadRef 0
  , FGetField owner "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt conIdx
  , FArrayLoad
  , FInvokeSpecial "ghcjvm.rts.Con$C0" "<init>" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLdcLong 8
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
      "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef 2
  , FLoadRef 1
  , FGetField fiberClass "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 2
  , FArrayStore
  ]

-- | Tables message for a proven nullary rebuild reaching the
-- table-free entrypoint: the shape is implemented, but its @cons[]@
-- index needs the validated source-bound constructor table.
mainMain1TablesMessage :: LM.Identity -> String
mainMain1TablesMessage entry =
  "stm-main unit continuation at " ++ LM.identName entry
  ++ " rebuilds its unit result through a nullary constructor allocation but the lowering"
  ++ " entrypoint carries no source constructor table: resolve the cons[] index"
  ++ " through ModuleStmMainTables.mkMainTables over the request constructors"
  ++ " and lower through lowerMainMain1MethodsWith; entry stays owed on"
  ++ " this entrypoint, never silently admitted"

-- | Fail-closed dispatch over every Main family: the three single
-- tails delegate to the existing lane, the wrappers, forwards,
-- continuations, drivers and unit continuations lower through the
-- new bounded families, and every other family reports its exact
-- owed piece and mints nothing. The table-free dispatch lowers every
-- family whose placement resolves without constructor tables; tails
-- needing a @cons[]@ index report their tables message here (use
-- 'lowerMainBindingMethodWith' with validated 'MainTables' for
-- the full dispatch).
lowerMainBindingMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainBindingMethod ctx docHash srcHash doc item = do
  key <- singleItemKey item
  kind <- classifyMainBinding doc key
  case kind of
    KindMainTail _ -> (: []) <$> lowerRefTailMethod ctx docHash srcHash doc item
    KindMain6Import _ _ -> (: []) <$> lowerRefTailMethod ctx docHash srcHash doc item
    KindWRunImport _ -> (: []) <$> lowerMainWRunImportMethod ctx docHash srcHash doc item
    KindRunForward _ -> (: []) <$> lowerMainRunForwardMethod ctx docHash srcHash doc item
    KindRunContinuation _ -> lowerMainRunContinuationMethods ctx docHash srcHash doc item
    KindWMainDriver -> lowerMainWMainMethods ctx docHash srcHash doc item
    KindMain1Unit -> lowerMainMain1Methods ctx docHash srcHash doc item
    KindTrNameCon -> Left (owedConStaticMessage key)
    KindModuleCon -> Left (owedConStaticMessage key)
    KindStringStatic -> Left (owedStringStaticMessage key)

-- | See 'lowerMainBindingMethod': the full dispatch including the
-- tails whose @cons[]@ index resolves through the validated
-- source-bound constructor table.
lowerMainBindingMethodWith :: RefContext -> MainTables -> String -> String -> AstDoc -> AstItem -> Either String [FinishedMethod]
lowerMainBindingMethodWith ctx mctx docHash srcHash doc item = do
  key <- singleItemKey item
  kind <- classifyMainBinding doc key
  case kind of
    KindMainTail _ -> (: []) <$> lowerRefTailMethod ctx docHash srcHash doc item
    KindMain6Import _ _ -> (: []) <$> lowerRefTailMethod ctx docHash srcHash doc item
    KindWRunImport _ -> (: []) <$> lowerMainWRunImportMethod ctx docHash srcHash doc item
    KindRunForward _ -> (: []) <$> lowerMainRunForwardMethod ctx docHash srcHash doc item
    KindRunContinuation _ -> lowerMainRunContinuationMethodsWith ctx mctx docHash srcHash doc item
    KindWMainDriver -> lowerMainWMainMethods ctx docHash srcHash doc item
    KindMain1Unit -> lowerMainMain1MethodsWith ctx mctx docHash srcHash doc item
    KindTrNameCon -> Left (owedConStaticMessage key)
    KindModuleCon -> Left (owedConStaticMessage key)
    KindStringStatic -> Left (owedStringStaticMessage key)

-- | Assembly re-derivation: re-lower the bound item through the
-- implemented Main lowering and demand the supplied method equal
-- one re-derived member, so a caller-supplied method can never slip
-- in uncompared. Singletons and continuation triples share this
-- gate; every owed family refuses here (mirrors
-- @ModuleStmAppLower.checkStmAppJoin@ and
-- @ModuleStmSeq.checkStmSeqJoin@ over the lane inputs). Tails
-- needing a @cons[]@ index re-derive only through
-- 'checkStmMainJoinWith' with validated 'MainTables'.
checkStmMainJoin :: RefContext -> String -> String -> AstDoc -> AstItem -> FinishedMethod -> Either String ()
checkStmMainJoin ctx docHash srcHash doc item supplied = do
  fresh <- case lowerMainBindingMethod ctx docHash srcHash doc item of
    Right methods -> Right methods
    Left _ -> Left "stm-main supplied alternative matches no implemented main lowering"
  unless (supplied `elem` fresh)
    (Left "stm-main supplied method disagrees with the re-derived method")

-- | See 'checkStmMainJoin': the full join including the tails whose
-- @cons[]@ index resolves through the validated source-bound
-- constructor table.
checkStmMainJoinWith :: RefContext -> MainTables -> String -> String -> AstDoc -> AstItem -> FinishedMethod -> Either String ()
checkStmMainJoinWith ctx mctx docHash srcHash doc item supplied = do
  fresh <- case lowerMainBindingMethodWith ctx mctx docHash srcHash doc item of
    Right methods -> Right methods
    Left _ -> Left "stm-main supplied alternative matches no implemented main lowering"
  unless (supplied `elem` fresh)
    (Left "stm-main supplied method disagrees with the re-derived method")

-- ------------------------------------------------------- owed messages

-- | Owed-work message for a proven @$wrun*@ import wrapper: kept
-- for the negative (non-member) path. Implemented wrappers lower
-- through 'lowerMainWRunImportMethod'; a wrapper whose import proof
-- fails still refuses loudly instead of falling into the generic
-- closure path.
owedWRunFormalsMessage :: LM.Identity -> LM.Identity -> String
owedWRunFormalsMessage entry callee =
  "stm-main $wrun wrapper at " ++ LM.identName entry
  ++ " resolves to the imported entry " ++ LM.identName callee
  ++ " but is not lowered: the existing REF/import lane admits only ord-0"
  ++ " erased VOID formals while this wrapper carries a second erased formal"
  ++ " at ord 1, so the lane declines; admission is owed on the caller-formals"
  ++ " pin (GOAL29-D follow-up), never a weakened gate here"

-- | Owed-work message for a proven @run*@ forward: kept for the
-- negative (non-member) path. Implemented forwards lower through
-- 'lowerMainRunForwardMethod'; a forward whose continuation proof
-- fails still refuses loudly.
owedRunForwardMessage :: LM.Identity -> LM.Identity -> String
owedRunForwardMessage entry callee =
  "stm-main run forward at " ++ LM.identName entry
  ++ " forwards its lifted formal to " ++ LM.identName callee
  ++ " but is not lowered: the VOID-only REF lane declines lifted-carrying"
  ++ " callers and the terminal-forward lane admits only proven terminal raise"
  ++ " callees; the target is an owed value continuation whose int result rides"
  ++ " Fiber.w[0] as signed64 with dispatcher status Abi.RETURN=2; entry stays"
  ++ " owed on the S4 value-continuation resume protocol, never silently admitted"

-- | Owed-work message for a proven @run*1@ continuation whose spine
-- the direct-tail shapes cannot carry: kept for the unhandled-shape
-- path. Continuations with a proven direct tail lower through
-- 'lowerMainRunContinuationMethods'.
owedRunContinuationMessage :: LM.Identity -> LM.Identity -> String
owedRunContinuationMessage entry scrut =
  "stm-main run continuation at " ++ LM.identName entry
  ++ " scrutinizes " ++ LM.identName scrut
  ++ " but is not lowered: case bodies are outside the REF/import lane and the"
  ++ " int unbox/rebox continuation needs the S4 resume protocol that keeps"
  ++ " Haskell state on the explicit Haskell stack (no Java-stack-carried Haskell"
  ++ " state); entry plus continuations stay owed, never silently admitted"

-- | Owed-work message for a @run*1@ result combination outside the
-- proven direct-tail shapes: the int rebox through a sat-let,
-- arithmetic or constructor allocation needs sat-capture slots and
-- constructor-table windows this family does not own, so the
-- continuation fails closed here.
owedRunContInnerMessage :: LM.Identity -> String
owedRunContInnerMessage entry =
  "stm-main run continuation at " ++ LM.identName entry
  ++ " scrutinizes its $wrun worker but its result combination is outside the"
  ++ " direct-tail shapes: the int rebox through a sat-let, arithmetic or"
  ++ " constructor allocation needs the S4 value-resume follow-up with"
  ++ " sat-capture slots and constructor-table windows; entry stays owed,"
  ++ " never silently admitted"

-- | Owed-work message for the @$wmain@ sequencing driver: nested int
-- cases over the @$wrun*@ workers plus a result combination outside
-- the direct-tail and print-finale shapes need coordinator import
-- tables and a follow-up resume protocol this family does not own.
owedWMainMessage :: LM.Identity -> String
owedWMainMessage entry =
  "stm-main sequencing driver at " ++ LM.identName entry
  ++ " is not lowered: nested int cases over the $wrun workers plus a result"
  ++ " combination outside the direct-tail and print-finale shapes need"
  ++ " coordinator import tables and a follow-up resume protocol;"
  ++ " entry stays owed, never silently admitted"

-- | Owed-work message for the @main1@ unit continuation over @$wmain@.
owedMain1Message :: LM.Identity -> String
owedMain1Message entry =
  "stm-main unit continuation at " ++ LM.identName entry
  ++ " is not lowered: the unit case over $wmain needs the same owed S4 resume"
  ++ " as its driver; entry stays owed, never silently admitted"

-- | Owed-work message for a proven @TrNameS@\/@Module@ constructor
-- static: facts only. Placement needs coordinator-supplied
-- authoritative import tables plus validated CAF\/address\/constructor
-- static kinds (the explicitly owed 'ModuleRefTailLower' follow-up).
owedConStaticMessage :: LM.Identity -> String
owedConStaticMessage entry =
  "stm-main constructor static at " ++ LM.identName entry
  ++ " has no tail-call method: constructor-static placement needs"
  ++ " coordinator-supplied authoritative import tables plus validated"
  ++ " CAF/address/constructor static kinds; facts only, never a dispatch"

-- | Facts message for an address-bytes string static: carried by the
-- statics table as @RefAddressBytes@, never banked at a lifted
-- position and never a method.
owedStringStaticMessage :: LM.Identity -> String
owedStringStaticMessage entry =
  "stm-main string static at " ++ LM.identName entry
  ++ " is address bytes for the statics table (never banked at a lifted"
  ++ " position); facts only, never a method"
