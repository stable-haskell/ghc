<!-- SPDX-License-Identifier: Apache-2.0 -->
# Prompt tag allocation and lifted-result prompt# preparation

Status: completion slice 0028-controlport, based on integration commit
`daafa9fde5293dba5800dd44eadf46cf9c7683c4`. Allocator checkpoint
`adc626f2dcb7f1a0ccbb04cec8712da16967d2e9` remains preserved; the later
source slice adds only the fixed lifted-result prompt# delimiter, focused
probes and its separate Haskell corpus. It implements no control0#,
continuation capture or resume. It adds no compatibility claim.
Observed since (base `92367ec5` + overlay `9e80a5705c7c`): strict javac
(`--release 25 -Xlint:all -Werror`) green; `PromptTagCheck PASS 128`,
`PromptCheck PASS 1122`, `PromptTagEmitCheck family PASS 20`,
`PromptEmitCheck family PASS 44`; pinned-oracle native O0+O1 match the
5-row (21B `d6f76ccd…`) and 6-row (30B `7eb01c68…`) policies; ordinary
frontend O0/O1 exports succeed. The helper and family remain unregistered:
both Haskell consumers pass their native pre-checks then refuse at
compile/link (`primop newPromptTag#/prompt# is not supported`); shared
registration is staged, not stubbed (see
`../continuations/CONTROLPORT-COMPLETION.md`, S1–S3,S5–S7,S9).

## Pinned meaning and helper contract

GHC 9.14 source revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`, in the
pinned source store `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`:

- `compiler/GHC/Builtin/primops.txt.pp:3043-3048`: NewPromptTagOp,
  `State# RealWorld -> (# State# RealWorld, PromptTag# a #)`, out-of-line,
  ReadWriteEffect. The state dependency prevents treating allocation as pure.
- `rts/ContinuationOps.cmm:38-49`: stg_PROMPT_TAG is header-only PRIM, zero
  payload; stg_newPromptTagzh allocates and returns a fresh object.
- `rts/Continuation.c:409-410`: prompt-frame tag comparison uses pointer identity.
- `compiler/GHC/Builtin/Types/Prim.hs:1426-1430`: PromptTag# is boxed unlifted.
- `libraries/ghc-internal/src/GHC/Internal/Prim/PtrEq.hs:132-133`:
  samePromptTag# delegates to pointer equality. The primops pointer-comparison
  note permits boxed unlifted operands and does not enter them.

`ghcjvm.rts.PromptTag` is a final runtime-private brand with zero fields and a
private constructor. Its sole public operation is
`public static PromptTag fresh()` / descriptor `()Lghcjvm/rts/PromptTag;`.
Every call executes `new PromptTag()`. There is no singleton, payload, numeric
identity, identity hash, counter or registry. Identity is Java reference identity.
JVM-managed allocation follows the existing newMutVar# allocation convention;
it introduces no new explicit Haskell safe point or allocation retry protocol.

`PromptTagFamily` has id `prompttag`. Its unchanged allocation emitter is
`newPromptTag# -> invokestatic PromptTag.fresh; astore suppliedResultSlot`.
Allocation owns no Codegen handler or control effect; JSON NewPromptTagOp declares
`codegen_owned=false`, `parks=false`, `control_effect=false`. Descriptor constants
are self-contained and never read Codegen static fields. Normalized slot arrays
must contain zero arguments and exactly one reference result local, 0..65534.
The family refuses malformed arrays before emission and respects relocation.

Logical shape is `[VOID] -> [VOID,UNLIFTED]`: Spec arity 1, results 2.
State# is erased only from physical emitter slots, leaving zero inputs and one
REF output. Neither State# nor the tag becomes a word lane or lifted closure.

## Predeclared actual-Haskell acceptance

`PromptTagEntry` imports GHC.Exts only. NOINLINE `newTag` calls the actual
newPromptTag#; NOINLINE `entry :: Int# -> Int#` uses runRW# and two sequential
state-threaded newTag calls. It compares the resulting unlifted values directly
with reallyUnsafePtrEquality#, without unsafeCoerce or model substitution.
Native capture must establish the primitive survives at O0/O1 with the actual
state/tag shape; NOINLINE is source intent until that capture exists.

The selector list and expected meanings are fixed before any execution:

| Selector | Actual pointer comparison | Expected Int# |
|---:|---|---:|
| 0 | a/a | 1 |
| 1 | a/b | 0 |
| 2 | b/a | 0 |
| 3 | b/b, ordinary default | 1 |
| -1 | b/b, negative default | 1 |

`PromptTagNativeMain` is the separate ordinary-base native printing launcher. It
prints actual entry results in that order, ASCII LF, one `selector result` row:

```
0 1
1 0
2 0
3 1
-1 1
```

This is 21 predeclared bytes, not a captured native expectation file. No expected
file is added here. Future native O0/O1 capture must retain source/tool hashes,
flags and both independent outputs. A mismatch is evidence to investigate, not
permission to change the policy, selector order or protected expectations.

The actual target consumer links `PromptTagEntry.entry` with formal arity 1 and
`[int] -> [int]`. It takes either every target home document together through
current Main.compile or an actual program JAR. The native printing Main is not
a target dependency; target compilation need not import Haskell Main/IO code.
Under Main's eventual existing bounded compiler-test driver/classpath:

```
ghcjvm.compiler.PromptTagHaskellCheck --jstg PromptTagEntry.jstg.json [HOME.jstg.json ...] NATIVE.out
ghcjvm.compiler.PromptTagHaskellCheck --haskell PROGRAM.jar NATIVE.out
```

The consumer validates the native file's exact five rows before compiling or
executing a target. Both modes use the real Linker and fail on missing or refused
closure; they do not inject a Spec or substitute helper calls for Haskell code.
It executes each selector through a fresh checking Scheduler, compares the
actual returned word with its predeclared meaning and emits exactly the five
matched `selector result` rows, no PASS trailer. Unknown or partial arguments,
extra native bytes or a mismatch fail; no post-failure normalizer is used.

The bridge uses the existing explicit-stack/Dispatcher protocol: fresh banks,
one-word/zero-reference result STOP frame, returned-word receipt captured once,
100000 fuel, 1000 explicit-stack slots and at most 500 dispatches per selector.
Ordinary YIELD resumes via the scheduler (RUNNING or READY between steps).
BLOCK, FAULT, raise, idle/no result, repeated/unclean result or exhausted budget
fails. Every run unbinds its carrier and shuts down its own scheduler even on
failure, preserving primary errors. External wall/CPU/RSS caps remain required.
No reflection, mocked entry or fabricated completion is used by this bridge.

## Prepared focused checks and integration boundary

- `PromptTagCheck` retains 128 fresh tags, checks exact brand/non-nullness,
  alias/self identity and pairwise distinct allocation identities.
- `PromptTagEmitCheck [family]` uses a local proposed Spec to exercise the actual
  family emitter without pretending shared registration exists. It prepares a
  real classfile, JDK verification, exact fresh descriptor, relocated REF store
  at slot 6, neighboring word/reference sentinels, two generated allocations
  and malformed slot-array refusals. Its generated class is defined with the
  existing test MethodHandles idiom, not the production Loader allowlist.
- `PromptTagEmitCheck registered` additionally requires the live Main-owned
  Spec, exact family emitter and non-control-effect registration. Before that
  integration it must fail as unsupported; no test repairs the shared registry.
- `PromptTagHaskellCheck` prepares the real compiled-Haskell/native differential
  consumer. All these checks remain unexecuted and Java/GHC typechecking pending.

Main must integrate the following shared hooks before claiming this slice works:

1. Register PromptTagFamily and logical
   `new Spec(1, 2, List.of(VOID), List.of(VOID,UNLIFTED), emitter)` for newPromptTag#,
   plus `new Spec(3, 2, List.of(UNLIFTED,LIFTED,VOID),
   List.of(VOID,LIFTED), emitter)` and the family handler/control effect for prompt#.
2. Allowlist the exact PromptTag/fresh and PromptTagOps/prompt calls and tag cast
   in Loader's existing policy. The runtime owns PromptFrame; generated callers
   do not install it themselves.
3. Teach spec_gen that PromptTag# maps to UNLIFTED, retaining State# positions.
4. Add exact PromptTag semantic LEAF classification in WeakTrace. The brand has
   no Haskell child edges. Unknown-class fallback is not evidence of tracing.
5. Own generated names/counts, family metadata adoption, build/Make and reg-suite
   wiring, followed by focused native/frontend/classfile/JVM qualification.

Current argRepPoly for reallyUnsafePtrEquality# already permits UNLIFTED values;
its MutVarFamily identity emitter and Admission singleton-unlifted handling are
reused, without modifying them. Allocating and comparing tags still requires no
prompt#/control0# support. The new prompt acceptance below additionally requires
the fixed PromptOp shared adoption; it does not unblock control0#. Tracing,
application behavior, native differential results and compatibility remain
unqualified until the explicit shared hooks and actual execution evidence exist.

## Fixed prompt# runtime and compiler contract

Pinned `compiler/GHC/Builtin/primops.txt.pp:3050-3060` gives PromptOp exactly
`PromptTag# a -> (State# RealWorld -> (# State# RealWorld,a #)) ->
State# RealWorld -> (# State# RealWorld,a #)`, with lifted `a`, ReadWriteEffect
and out-of-line lowering. This is not control0#'s RuntimeRep-polymorphic result.
`rts/ContinuationOps.cmm:63-74` returns a lifted pointer through a tag-bearing
RET_SMALL prompt frame and applies the action through `stg_ap_v_fast`.

The fixed entry is
`public static int PromptTagOps.prompt(Fiber,PromptTag,Object)`, descriptor
`(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I`. It validates the
non-null tag and applicable action brand before stack mutation, reserves 0W/2R,
pushes the tag then PromptFrame Info, and calls existing Apply.applyVoid. A
later void-apply reserve failure leaves a complete frame for ordinary unwind.
After installing the frame it clears stale caller REF registers before Apply
installs the action's bank; thunk and formal-0 bodies must see their exact live
extent. No continuation value relies on the cleared caller bank.
The helper introduces no masking, safe point, capture, cleanup or park protocol;
the applied action can yield, raise or suspend through existing RTS machinery.

PromptFrame is stateless immutable code plus one immutable descriptor:
RETURN_POINT, incoming 0W/1R, saved payload 0W/1R (Info excluded). Its only guest
edge is the tag in existing semantic stack storage. Normal return pops Info and
tag, preserves all result registers and returns RETURN. Inherited Code.unwind
pops the declared payload and propagates RAISE, preserving the existing exception
and mask. AsyncUnwind's generic frame snapshot path also uses these extents; no
new async-delivery semantics are claimed. Faults use ordinary owner cleanup.

The family owns one prompt# handler/control effect and a refusing ordinary
emitter. PromptOp JSON declares `codegen_owned=true`, `control_effect=true`,
`parks=false`. Logical shape is `[UNLIFTED,LIFTED,VOID] -> [VOID,LIFTED]`;
normalized OpE resultReps is exactly `[LIFTED]`. The handler validates arity,
result lane, reference operands and zero-width State#, then calls the existing
pushReturnFrameIfNeeded before the helper can mutate the stack. It casts the tag
to its exact brand, invokes the fixed helper and returns its status. Descriptor
initialization never reads Codegen static constants. The allocator's emitter,
shape and freshness policy remain unchanged.

Current StackClone.walkFrames copies arbitrary declared Info payloads, including
the saved tag. StackDecodeItbl.nativeTypeFor maps this generic RETURN_POINT with
one reference to RET_SMALL. PromptCheck prepares clone/decode and segmented
return probes; this source inspection is not execution evidence. Main still
owns exact PromptTag semantic LEAF tracing; generic stack tracing already visits
saved REF payloads. No registry, generator, Loader, shared metadata or goal was
changed by this slice.

## Separate predeclared prompt acceptance

PromptHaskellEntry imports only GHC.Exts, with NoImplicitPrelude. NOINLINE newTag,
runPrompt and action helpers keep the intended newPromptTag#/prompt#/yield#/
raiseIO#/catch# sites visible in source. Actual primitive survival and ABI at
O0/O1 must be checked on future ordinary frontend captures. The caught exception
is an ordinary lifted Int payload passed through primitive catch#/raiseIO#;
there is no typed SomeException-matching claim or target dependency on Main/IO.

| Selector | Observation | Expected Int# | Required target yield |
|---:|---|---:|---|
| 0 | boxed Int returned through prompt | 40 | no |
| 1 | WHNF object identity preserved through yielding prompt action | 1 | at least one |
| 2 | yielding action returns 42; enclosing continuation adds 1 | 43 | at least one |
| 3 | exception payload 43 unwinds prompt into catch; continuation adds 1 | 44 | no |
| 4 | ordinary default returns boxed 77 | 77 | no |
| -1 | negative default returns boxed 77 | 77 | no |

PromptNativeMain prints actual entry results in exactly this order, 30 ASCII/LF
bytes, fixed before execution:

```
0 40
1 1
2 43
3 44
4 77
-1 77
```

These are source-predeclared meanings, not a captured oracle or expected file.
The original allocator source, native launcher, five-row policy and target
consumer are unchanged. No protected oracle is edited or created here.

```
ghcjvm.compiler.PromptHaskellCheck --jstg PromptHaskellEntry.jstg.json [HOME.jstg.json ...] NATIVE.out
ghcjvm.compiler.PromptHaskellCheck --haskell PROGRAM.jar NATIVE.out
```

This separate consumer requires exactly the six predeclared native rows before
target compilation/execution. It passes all target home docs to actual
Main.compile, or reads a real program JAR, and links PromptHaskellEntry.entry at
formal arity 1, `[int] -> [int]`. It prints only the six matched actual target
results. No local family/Spec injection occurs in this path. Unknown arguments,
partial documents, extra oracle bytes or mismatches fail closed.

PromptHaskellBridge captures the real returned word once in an exact 1W/0R STOP
frame using a fresh checking Scheduler per selector. It also checks root.yields
is positive for selectors 1 and 2, without manufacturing completion or counting
a source assertion as execution. Bounds are 100000 fuel, 1000 stack slots and
500 dispatches per call. Ordinary scheduler YIELD is resumed; BLOCK, FAULT,
raise, idle/no result, repeated/unclean result and exhausted bounds fail. Cleanup
always unbinds/shuts down, preserving the primary failure. External wall/CPU/RSS
caps remain required. The bridge uses no reflection or runtime hook.

Prepared focused checks, all unexecuted:

- PromptCheck: real frame/tag observations for Info/PAP/thunk/formal-0 actions, lifted
  identity and unchanged masks, generic exception unwind/catch, malformed-input
  refusal before mutation, exact/failed reserve bounds, one scheduler yield,
  an actual MVar BLOCK/ordinary put handoff/resume with the delimiter/tag still
  explicit, nested delimiters, segment rollover and cold clone/decode compatibility.
- PromptEmitCheck [family]: actual family handler, strict lifted-result guards,
  State# erasure, exact helper descriptor, real generated classfile verification
  and tail/non-tail execution probes. The non-tail probe saves both a word and a
  reference across normal/yielding actions and observes the restored values.
  The existing private Codegen test harness is used only here; its loader does
  not stand in for production Loader policy.
- PromptEmitCheck registered: additionally requires Main's live exact Spec and
  control-effect registration. Unsupported before adoption is expected.
- PromptHaskellCheck: real Haskell/native differential path above. Native O0/O1,
  ordinary frontend captures, Java typechecking/classfile execution and actual
  target JVM comparison all remain pending; no new producer exception is used.

control0# stays held: its actual zero/multiple/polymorphic result bundle needs
Admission/ABI adoption before implementation. No one-reference shortcut,
continuation capture, multishot resume or prompt/control compatibility claim is
part of this source slice.
