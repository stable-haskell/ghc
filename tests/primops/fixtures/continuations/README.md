<!-- SPDX-License-Identifier: Apache-2.0 -->
# Reusable continuation runtime preparation

Status: runtime/compiler preparation, with qualified independent native and
ordinary producer observations. Runtime checkpoint `9c799006` remains unchanged;
fixture checkpoint `45982859` appends T23513's nine mask observations to the
original eighteen-row policy. All 27 actual native results now match that policy
at O0 and O1. Existing runtime/helper Java sources also pass strict typechecking.
Completion slice 0028-controlport (base `92367ec5` + overlay `9e80a5705c7c`)
observes: `ContinuationFamily` compiles strict-clean;
`ContinuationEmitCheck PASS 257`; `ContinuationCheck PASS 6426` (including the
T23513 discriminators and lifted/mixed-under-mask regressions); native O0+O1
re-capture is byte-identical to the retained 157B `23f5d25f…` rows; ordinary
frontend O0/O1 exports succeed. The 27-row JVM consumer passes its native
pre-check then refuses at link on unregistered control0#/prompt#; shared
registration and bundle admission are staged, not stubbed (see
`CONTROLPORT-COMPLETION.md`, S1–S9).

This remains unregistered control0# preparation, without semantic-heap adoption,
a producer exception or a compatibility claim. Existing prompt/tag sources and
all shared compiler/runtime surfaces remain unchanged.

## Pinned primary meaning

GHC 9.14 revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`, store
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`:

| Source | SHA-256 |
|---|---|
| rts/Continuation.c | 768b01044bd4de9d28d1dd7d688e18454e4b92cbb9bef9369f0614a1bbb1ad54 |
| rts/ContinuationOps.cmm | f54c6a067471257bf887066823dc8e4b81cae065db4e99f3ef12520ef270c367 |
| compiler/GHC/Builtin/primops.txt.pp | 8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a |
| rts/Exception.cmm | b52a268567002fba850f5f6dd9b678f473cac66b557cdd5b7fbca6f090be90ed |
| testsuite/tests/rts/continuations/T23513.hs | 338d63dd0fa48b7468b1f0eb810eed42e7327a8f3bd6951590eccfd68ed86552 |

Continuation.c's overview and capture implementation (365 onward) specify:
nearest prompt with identical tag; copy only frames above it; remove that live
prefix and the matching prompt; retain other prompt frames; flatten structural
underflow links. STOP, UPDATE, ATOMICALLY, CATCH_RETRY and CATCH_STM before the
matching prompt reject capture. Its failure note explicitly calls these invalid
programs, unsuitable as portable positive native exception oracles. Capture does
not run arbitrary frame return/unwind cleanup. ContinuationOps.cmm applies the
handler to captured function REF plus State VOID; restoration copies frames
non-destructively then applies a supplied action to State VOID.

Continuation.c's masking note and ContinuationOps.cmm's restore path specify:
no captured mask frame means no mask adjustment; abort restores the outermost
captured saved mask; resume enters the mask active at capture and patches only
the outermost saved mask to the invoker's current mask. Inner saved masks remain
unchanged. Becoming unmasked must check pending async before applying work.

Primops PromptOp has lifted `a`, while Control0Op (3062 onward) has concrete
instantiations of `b_reppoly`. The #21868 note at 4460-4481 warns that catch#
continuation results must fit a single machine word; catch#, all three mask
operations and keepAlive# refer to that note or fixed pointer-return frames.
Control0Op does not refer to it, and the continuation restore path applies into
copied return frames without a fixed `b` return frame. Source evidence therefore
does not exclude concrete VOID/multiple control0 results. The actual native and
producer observations below now qualify this corpus's concrete empty and mixed
shapes. This corpus never passes a multiple/VOID result through
catch#/mask*/keepAlive#.

## Recorded qualification and exact limits

Root's preserved `.cache/root-control-mask-qualification-20261015` records
ordinary native GHC and frontend O0/O1 commands for source `45982859`. Both
native runs emit the exact 157-byte, 27-row predeclared policy, SHA-256
`23f5d25ffde4c1ca428b8b1b41874c9a70ee0f77c146a5da309a0359c37079d0`.
The combined receipt is
`5d54e3542f5e20aff97fc9673d76d6bf5c6a1aff107eeae66374550a3122dfdd`:
its first ten native/producer commands pass; its final Java command fails on
the separate MaskReturn consumer's checked Linker exception signature. That
failure remains preserved and was corrected separately at `e26c808c`.

Terminal `producer-validation-v3.json`, SHA-256
`bb5b9580ef028080782e9afe7a0a2a45befd813a4c54df90ff7484aa17576fbc`,
passes the full JSTG validator for all four captured home documents. At both
levels, actual control0 sites have arguments `[unlifted],[lifted],[void]` and
result bundles `[]`, `[lifted]`, `[int,double,lifted]`; entry is `[int]->[int]`.
This is ordinary producer capture, with no `--jstg-only` exception.

Root's separate spill-reservation qualification receipt, SHA-256
`f94fc3dca242638206da1733d21eb792a076690fb59d115d1144eefb5b722aa9`,
records successful `javac --release 25 -Xlint:all -Werror -implicit:none`
for the existing runtime helpers and ContinuationCheck, together with the
separately corrected mask consumer and candidate Fiber reservation repair.
That receipt also records the strict reserve parent-red/candidate-green and
unchanged StackClone/Underflow/Blackhole checks. It does not run
ContinuationCheck or compile this new family/emitter check. The candidate Fiber
and mask-consumer repairs are not edits made by this source slice.

The pinned profile is GHC 9.14 revision above, JSTG 2.2 draft, RTS 0.3 draft,
64-bit machine model and Temurin 25.0.3. These receipts do not prove registered
control0 lowering, target Haskell execution, semantic tracing or native/JVM
parity. Original failed receipts remain available; no expected policy changed.

## New fixed runtime contracts

`ContinuationOps.control0(Fiber,PromptTag,Object handler) -> int`, descriptor
`(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I`:

1. The executing owner must already have materialized its complete continuation,
   including the operation's actual result bundle, on the explicit stack.
2. Validate handler brand and copy/validate the prefix without live mutation.
3. Allocate complete immutable capture, continuation Pap and handler-work Pap
   before detachment. Allocation failure before commit leaves the stack intact.
4. Detach by raw pops/structural segment restoration, never exception unwind.
5. Root handler and captured function in one ordinary Pap REF environment,
   publish it in r[0] with a declared one-REF stage in next, adjust abort mask
   only if captured masks exist, and return CONTINUE. Dispatcher polls before
   the handler can run, including when the handler is a thunk.
6. The stage uses ordinary Apply.applyRef plus a marker-only ApplyFrame VOID to
   deliver handler arguments REF continuation, VOID State.

The captured function is an existing Pap with arityLeft 2: visible action REF,
then State VOID. A hidden immutable capture REF is already bound; its underlying
FUNCTION has formal arity 3 and physical two-REF entry. There is no ApStack
entered flag, one-shot claim, function-specific Apply kind, owner registry or
Java call-stack continuation.

`ContinuationOps.resume(Fiber,ContinuationCapture,Object action) -> int`,
descriptor `(Lghcjvm/rts/Fiber;Lghcjvm/rts/ContinuationCapture;Ljava/lang/Object;)I`:

1. Validate action/mask and guard count arithmetic; reserve the full captured
   W/R geometry in one existing Fiber.reserve call before installing any frame.
2. Copy frames bottom first into fresh live stack storage. Payload object
   identities remain shared. Patch only the outermost saved mask word.
3. Clear stale caller REF registers, root action in r[0], publish a declared
   one-REF stage in next, enter captured mask if needed, return CONTINUE.
4. Dispatcher polls before the stage calls Apply.applyVoid. The restored
   frames, not this helper, determine zero/word/reference/mixed result geometry.

ContinuationCapture privately owns a final top-first Frame array, with private
final Info/word-array/ref-array fields and no exposed arrays. Word bits are
copied unchanged, including raw FP bits; vector references retain identity.
Each restoration copies into independent Fiber storage without mutating the
capture. There is no stored Fiber/scheduler/live SavedSegment/outer frame.
Structural links are traversed only during owner-local preparation/detachment.
The package-local forEachSavedReference visitor exposes exactly copied payload
edges for future semantic tracing; providing it is not WeakTrace adoption.
Descriptor/code administration must follow the existing stack Info policy.

Invalid captures currently produce named target FAULT guards. They do not
pretend to implement GHC's noMatchingContinuationPrompt exception binding.
catchSTM# is refused at this base and has no runtime frame identity; its future
representation must add an exact CATCH_STM barrier. No frame-name guess is used.
The helper must run on the executing owner with no intervening mutation/yield
between prepare and detach. No concurrent owner-inbox or arbitrary cross-owner
call guarantee is claimed. Ordinary host allocation failure follows existing
RTS/Java handling; this slice does not introduce a new heap-exhaustion policy.

## Prepared runtime probes and current shared blockers

ContinuationCheck uses real Dispatcher, Pap/Apply and explicit stacks. Prepared
coverage includes:

- nearest repeated tags, different prompts retained, matching prompt excluded;
- actual 3/7 resumptions of a times-ten suffix giving 100, separate action count,
  suffix count and ordered effects, plus two resumptions in the same handler and
  same Fiber with explicit post-call frames, and an additional yielding resume;
- a captured catch handling normal and throwing resumptions independently;
- T23513's catch captured while interruptibly masked, then the same saved
  function invoked under each of the three current masking states, recording
  supplied-action, handler and actual post-invocation-frame masks separately;
- abandonment without frame run/unwind callbacks;
- copied stack storage independence and shared mutable/vector payload identity;
- VOID and mixed incoming word/reference geometry, raw negative-zero/NaN bits;
- real segmented capture/detach, flat restore, overflow before any frame copy;
- all three captured/invoker mask states, unchanged inner mask words and patched
  outer word, no-mask preservation, pending async delivered before abort handler
  or resumed supplied action after unmasking;
- strict spill-boundary hard caps with an exact success counterpart;
- intended passing lifted/mixed-result mask transport regressions.

The runtime probes are unexecuted. Four inherited shared dependencies are
identified from source and deliberately retain intended passing assertions:

1. MaskFrame's incoming refArgs is 0, although its run preserves r[0]. Dispatcher
   schedules that frame for a lifted result and liveExtentViolation rejects the
   live result reference before run; Fiber's dynamic receiver special case only
   handles UnderflowFrame. This is a checked-execution failure, not loss of r[0]
   from roots: resume snapshots still include the reference bank. Main must fix
   the transparent-frame receiver/metadata rule while preserving actual result
   geometry. This slice neither edits MaskFrame/Fiber nor marks FAULT acceptable.
2. Fiber.reserve checks logical depths before spillSegment adds a SavedSegment
   plus Underflow Info pair, both counted by stackDepthRefs. At INITIAL_STACK
   1024, depth1024, reserve(0,1), limit1025, the precheck passes but spilling and
   pushing reach1027. The regression requires either growth within the cap or
   refusal before changing extents/links; limit1027 is the success counterpart.
   Main must include prospective link overhead before mutation or choose legal
   growth in the existing policy. Resume keeps one full-geometry reserve; it
   does not copy a second allocation policy or weaken the hard cap.
3. Native Exception.cmm:579-620 enters a catch handler according to the masking
   state at the raise: Unmasked becomes MaskedInterruptible with an explicit
   restoration to Unmasked after the handler; masked contexts retain their
   interruptibility. Native stg_catch_frame has a handler payload, not a saved
   capture-time mask word. Existing CatchFrame.unwind instead assigns its saved
   word directly to f.mask, then enters the handler with no restoration to the
   invoker. A captured catch's old word must not be blindly rebased. Main owns
   this shared exception protocol; capture storage remains unchanged here.
4. Production Codegen.catchPopFrame declares incoming 0REF while forwarding a
   lifted result unchanged, so checking can reject that result before the
   generated <catch-pop> runs. The direct-runtime CatchPop test frame declares
   incoming 1REF and cannot prove production lowering correct. Existing actual
   Haskell catches rows6/7 and the new catch-mask corpus retain real catch#;
   they do not substitute that custom frame for compiled output. Main owns the
   production return-extent correction.

The source assertions are not executed reproducer receipts. Native masks use
lifted results within the pinned single-word scope; target mixed-under-mask
storage probes remain useful independently of native mask ABI restrictions.

## Predeclared actual Haskell observations

ContinuationEntry uses GHC.Exts only and exports `entry :: Int# -> Int#`.
NOINLINE boundaries now have the ordinary producer evidence recorded above.
State threads and mutable observations are explicit. Native Main is a
separate ordinary-base printing launcher and is not a target dependency.

Each selector runs a fresh complete program. Inputs and meanings are fixed
before any native/target execution:

| Selector | Individual observation | Expected Int# |
|---:|---|---:|
| 0 | two resumptions of times-ten suffix, inputs 3 and 7 | 100 |
| 1 | independent supplied-action effect log, decimal append 3 then 7 | 37 |
| 2 | independent captured-suffix visit count | 2 |
| 3 | nearest identical nested tag, discard inner suffix, retain outer +10 | 15 |
| 4 | skip different inner tag and abort to outer matching tag | 5 |
| 5 | restore different inner prompt and both +1/+10 suffixes | 16 |
| 6 | same captured catch, normal result5 plus caught payload9 | 14 |
| 7 | independent count of actual caught exceptions | 1 |
| 8 | abandon captured suffix/catch; return handler result | 55 |
| 9 | independent abandoned suffix/catch effect count | 0 |
| 10 | lifted mask observations: abort1, resumed2, invoker-after0 | 120 |
| 11 | no captured mask: invoker uninterruptible during/after, 1/1 | 11 |
| 12 | concrete zero-lane control0 result resumes suffix | 61 |
| 13 | concrete mixed control0 result: Int# field | 7 |
| 14 | same mixed result: Double# raw negative-zero bits as signed Int# | -9223372036854775808 |
| 15 | same mixed result: lifted WHNF pointer identity | 1 |
| 16 | ordinary default | 77 |
| -1 | negative default | 77 |
| 17 | captured catch invoked Unmasked: supplied action mask | 0 |
| 18 | same Unmasked invocation: handler mask | 2 |
| 19 | same Unmasked invocation: mask after k returns | 0 |
| 20 | captured catch invoked MaskedInterruptible: supplied action mask | 2 |
| 21 | same MaskedInterruptible invocation: handler mask | 2 |
| 22 | same MaskedInterruptible invocation: mask after k returns | 2 |
| 23 | captured catch invoked MaskedUninterruptible: supplied action mask | 1 |
| 24 | same MaskedUninterruptible invocation: handler mask | 1 |
| 25 | same MaskedUninterruptible invocation: mask after k returns | 1 |

The mixed shape is `(# Int#,Double#,Int #)`; its three fields are observed
separately, not collapsed into a checksum. Its supplied lifted payload is forced
to WHNF before the prompt and compared after resumption. The zero shape is the
empty unboxed tuple. These control0 results are decoded into the prompt's lifted
Int result before prompt return; no reppoly shape is forced through a fixed
mask/catch/keepAlive return frame. Mask rows10/11 remain present despite the
separate inherited target checking defect.

Rows17-25 reproduce the shape of pinned T23513.hs using primitives only: a
MutVar stores the actual captured K under outer maskAsyncExceptions#/prompt#/
catch#; that outer mask has returned before invocation. No MaskFrame belongs to
the captured prefix. The supplied action records its current mask then raises;
the retained catch handler records its current mask; the caller records its mask
immediately after K returns, inside the invocation's selected masking context.
Three MutVars hold these individual observations, and each selector runs a fresh
complete program and reads one cell. A missing stored continuation raises rather
than manufacturing a mask result. The handler's return is one lifted Int, within
the pinned catch/mask single-word scope.

The expected triples (action, handler, after) are fixed from T23513 and native
Exception.cmm, with enum values verified by stg_getMaskingStatezh at lines301-312:

| Invocation context | Action | Handler | After |
|---|---|---|---|
| Unmasked | Unmasked (0) | MaskedInterruptible (2) | Unmasked (0) |
| MaskedInterruptible | MaskedInterruptible (2) | MaskedInterruptible (2) | MaskedInterruptible (2) |
| MaskedUninterruptible | MaskedUninterruptible (1) | MaskedUninterruptible (1) | MaskedUninterruptible (1) |

The Java discriminator uses Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE and
Abi.MASKED_UNINTERRUPTIBLE directly. It runs all three contexts before checking
the table, retains the saved CatchFrame word, and observes a real explicit
post-K return frame without assigning a corrective mask. These remain strict
intended-success assertions against the inherited shared protocol.

ContinuationNativeMain prints actual results in this fixed order, exactly
27 ASCII/LF rows (157 predeclared bytes). The original eighteen rows remain an
unchanged 112-byte prefix; nine new rows follow the existing negative default:

```
0 100
1 37
2 2
3 15
4 5
5 16
6 14
7 1
8 55
9 0
10 120
11 11
12 61
13 7
14 -9223372036854775808
15 1
16 77
-1 77
17 0
18 2
19 0
20 2
21 2
22 2
23 1
24 1
25 1
```

This is the unchanged source-predeclared policy, now matched by the captured
native outputs above; no expected file is committed here.
Invalid/missing-tag/barrier guard cases are excluded from this positive native
list. No protected oracle is changed.

## Prepared compiler family and local emitter checks

ContinuationFamily supplies the local `control0#` handler and a refusing ordinary
emitter. Logical operands are tag UNLIFTED, handler LIFTED and State VOID;
physical operands are two REF locals, with State consuming no local/register.
Exact logical operand types and external zero-width declarations remain Reader/
Admission obligations: the frozen handler SPI exposes local lane/VOID proof,
not the external declaration table.

The normalized operation results are its complete concrete bundle, including
empty results. Each physical word/reference bank independently allows up to
Abi.REGISTER_CAPACITY (32); a 32-word plus 32-reference bundle is not reduced to
32 total. Vector results use Rep.isRef's one-carrier-reference rule. Explicit
VOID result placeholders and abstract BOXED Spec placeholders are refused.
Non-tail results must equal the actual ToBlock/Scrut receiver representations;
the frozen pushReturnFrameIfNeeded seam saves the full receiver and live caller
banks before capture. Tail lowering preserves the existing caller frame.
The helper's int status is returned unchanged. No fixed-result Spec is supplied.

The prepared no-argument `ghcjvm.compiler.ContinuationEmitCheck` uses the
existing private Codegen harness without registry mutation. It prepares real
classfile verification and exact helper-descriptor checks, malformed operand/
State/result/continuation refusals, and adjacent per-bank capacity boundaries.
Real generated tail and non-tail callers capture/resume through Pap/Apply for
empty, lifted, mixed Int/raw-Double/REF and raw-Float/vector-carrier bundles.
Each result lane and both caller W/R sentinels are observed separately; two
invocations include an actual action yield, raw negative zero and NaN bits, and
reference identity. A real captured receiver's metadata/payload is inspected
before the supplied action returns. No phantom result lane is accepted.

These new Java files remain uncompiled/unexecuted. Their local harness bypasses
shared admission only to exercise the family seam; it cannot prove registered
program compilation, actual Haskell target execution or production tracing.

## Main-owned adoption and qualification still pending

- Exact ContinuationCapture saved-reference classification/edges in WeakTrace,
  rooted through ordinary Pap environments and stack/suspended frame payloads;
  no global registry or unknown-class fallback can substitute for that proof.
- control0# complete result-bundle admission/ABI adoption. Current Admission
  compares resultReps.size with fixed Spec.resultSlots before per-lane
  resultRepPoly. The existing singleton lane-polymorphism hook cannot admit
  concrete zero/multiple results honestly. No one-REF control0 Spec/handler is
  added here, and the representation hold remains in force. The new local
  family handler consumes actual bundles without changing that shared gate.
- Family/Spec/Codegen/Loader/generator/metadata/build/reg-suite integration by
  Main, including materializing every live result-bundle continuation before
  capture. No registered generated caller currently reaches these new helpers.
- The inherited checked MaskFrame, spill-reservation, CatchFrame masking and
  production catch-pop extent corrections above.
- Strict compilation/execution of the new family/emitter check, focused runtime
  execution (including the retained strict inherited discriminators), then an
  actual compiled-Haskell target consumer and whole-closure comparison. Native
  O0/O1, ordinary producer/full-schema and existing helper Java typechecking
  results above are reusable while their exact inputs remain unchanged. No new
  --jstg-only route is authorized by this slice.

No target test consumer, compatibility inventory, expectation file, goal or ADR
is added. Source research and prepared probes do not lift the admission hold or
constitute native/JVM, semantic reachability or owner-concurrency qualification.
