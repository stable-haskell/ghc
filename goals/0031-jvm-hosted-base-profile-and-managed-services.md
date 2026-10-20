<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0031 — JVM-hosted Base Profile and Managed Services

- **Status:** active (S0 planning; dependent implementation awaits the concrete prerequisites below)
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Integration owner:** the existing project integration owner, currently Muse
- **Target branch:** master
- **Depends on:** the pinned matching GHC sources, an executable compiler/RTS baseline, and the per-milestone profile, interface and lifetime prerequisites below
- **Phase:** target-library and runtime implementation, parallel to compiler-host migration
- **Initial execution dependency:** a scoped ADR 0015 overlay/profile decision and a reproducible target-library build before overlaid code executes; the managed-call proof precedes dependent service implementations

## Context

The existing native-compatible library profile reaches C-shaped fingerprint,
device and buffer contracts even where the target JVM already provides suitable
services. The hosted-base audit recommends retaining Haskell library policy and
the explicit-stack RTS while substituting qualified public JDK services at
selected platform boundaries. It is a research input, not executable evidence.

This goal concerns the generated application's libraries and runtime. Goals
0029/0030 concern the compiler's host deployment. A native compiler can produce
an application JAR that uses JDK services. Target service descriptors and assets
remain declared compiler inputs; they do not authorize compiler-side Java
execution or provider discovery in Goal 0030.

Use the existing GHC source pin, currently stable-ghc-9.14 at
`2c2ebfa8a18a017f023d3681efc98e6731281abd`, and Java 25 target. S0 binds the
actual baseline's JSTG/RTS ABIs, machine model, OS, architecture, provider and
asset requirements. Do not copy an older worktree's ABI label onto new output.
The hosted profile needs its own identity; `hosted-jdk25-v1` is a candidate
name, not an adopted profile. Preserve the native-compatible profile and its
independent native-GHC oracles.

## Objective and completion boundary

Deliver a separately identified hosted base/ghc-internal profile through S0–S6:
managed fingerprint/Typeable support, real Haskell Handle output, qualified
completion and buffer ownership, input and ordinary files in declared domains,
and standalone packaging for the selected services. Keep unsupported boundaries
explicit. Optional native capabilities in S7 are separate extensions, not a
requirement to port every POSIX or base operation before useful slices land.

The first useful milestone is compiled fingerprintString/fingerprintFingerprints
and runtime Typeable operations, followed by Hello through the compiler-recorded
runMainIO root. Each demonstrated slice may integrate before the whole goal is
complete. Focused results do not complete Goals 0013 or 0017.

## Relationship to existing goals

| Goal | Responsibility and boundary |
|---|---|
| [0026](./0026-xunit-build-abi-roots-prim-routing.md) | Profile-specific boot-library artifacts, unit/import ABI identities, RTS roots and service routing. Bind overlays and rebuilt target interfaces through these mechanisms. |
| [0023](./0023-unify-rts-wait-wake-ownership.md) | Reuse owner-applied completion, park/wake and cancellation semantics. Blocking hosted IO claims require the relevant protocol to be demonstrated. |
| [0012](./0012-semantic-reachability-weak-finalizers-deadlock.md), [0027](./0027-haskell-reachability-pass-and-weak-firing.md) | Supply relevant semantic rooting, weak/finalizer and deadlock behavior. Prove the actual hosted lifetime edges; permanent service roots must not conceal deadlock. |
| [0013](./0013-primop-completeness-and-boot-libraries.md) | Consume demonstrated hosted boot-library support in broader coverage. Its status and completeness criteria remain separate. |
| [0015](./0015-ffi-and-native-platform-profiles.md) | Retain ordinary C FFI and explicit native capabilities for contracts not supplied by hosted services. |
| [0016](./0016-cabal-and-package-ecosystem.md), [0017](./0017-conformance-qualification-and-tooling.md) | Later package and compatibility qualification names the exact hosted profile and its supported/unsupported domains. |
| [0029](./0029-minimal-jdk-haskell-backend.md), [0030](./0030-no-jdk-classfile-writer.md) | Continue native compiler migration independently; compile/package the selected target profile through existing resource and emission contracts. |

These are ownership and evidence relationships, not blanket dependencies on
completion of every listed goal. S0/S1 can proceed on their concrete admitted
interfaces while other goals remain open. Later IO, reachability or packaging
claims wait for their own required behavior. Adding this goal changes no other
goal's status or acceptance criteria.

## Prerequisites and protected contracts

- ADR 0015 currently prohibits patching ghc-internal. Record a scoped amendment
  before applying target overlays. Adding this goal does not amend that ADR or
  admit new foreign labels, calling conventions or runtime behavior.
- Rebuild affected target .hi files, JSTG and dependent target units from the
  same pinned sources. Bind overlay/configuration hashes and unit identities;
  reject mixed-profile imports. Keep host compiler tools and the unmodified
  native oracle's package databases separate from overlaid target packages.
- Prove the source-to-RTS managed byte-span boundary. Candidate representations
  are existing ByteArray#/MutableByteArray# lanes with checked offsets/lengths
  and typed resource/request tokens. Do not expose raw JVM objects as Ptrs or
  assume Addr identity tokens are byte spans.
- Preserve source/Core-visible safe/interruptible effects through optimization,
  producer, JSTG, admission and emission. Unsafe calls are bounded synchronous
  leaves; a late backend tag cannot authorize suspension in an unsafe call.
- Preserve runMainIO, explicit Haskell stacks, CAFs, masking/throwTo, RTS
  scheduling, Loader/Linker checks, shutdown, physical native borrows and
  semantic reachability. No Java interruption-as-Haskell-exception shortcut.
- Keep protected expected outputs, native oracles, thresholds and the existing
  native-compatible raw foreign contracts unchanged. Use established digest
  libraries; do not implement cryptography by hand.

## Runnable milestones

| Slice | Runnable outcome and genuine prerequisites |
|---|---|
| **S0 — profile and managed-call proof** | Adopt the scoped profile/overlay decision, reproduce target package/interfaces, then compile a Haskell array/span round trip at O0/O1/O2 through the actual frontend and RTS. Refuse wrong label, safety, shape, profile, overflow and stale/wrong-kind/cross-program tokens. Record representation, rooting and physical borrow lifetimes before consumers depend on the interface. |
| **S1 — fingerprints and Typeable** | After S0, implement the high-level fingerprint overlay and managed digest service. Compile fingerprintString, fingerprintFingerprints and applied/kinded Typeable cases that actually reach runtime hashing; then run real Hello. Preserve exact serialized bytes and distinguish unit-identity changes. Pure digest state must survive duplication/abandonment correctly; explicitly owned IO state has bounded release. Keep raw-context/Ptr compatibility and its length-domain checks separate. |
| **S2 — Handle output** | Use ordinary Haskell stdout/stderr Handles, existing codecs, buffering and explicit/shutdown flush. Prove exact text/binary bytes, short writes, failure after a prefix, error policy and owned/borrowed close behavior. Transitional native buffers are permitted and remain declared dependencies. Blocking operations require S4; no special Java printing helper substitutes for Haskell IO. |
| **S4 — completion, waits and cancellation** | Develop in parallel with S1/S2 after the relevant S0 interface proof. Reuse RTS owner/wait protocols; prove parked-input wakeup separately from EOF, timers, throwTo/masking, selected/late/stale completions, alias ordering, partial progress, request roots and shutdown. Service-produced resources transfer to Handle ownership explicitly; canceled or unadopted results receive alias-safe cleanup. |
| **S3 — managed buffers and input** | After S2 and the required S4 lifetime/cancellation behavior, implement managed backing, checked spans and input/UTF8 paths. Prove chunk boundaries, split characters, aliases, freeze/shrink/offset failures and Ptr boundary copies/leases. A canceled host operation cannot mutate a reused buffer; preserve physical ordering and account for consumed input or partial output. |
| **S5 — files and selected environment domains** | After S3/S4, qualify ordinary open/read/write/append/truncate/seek, getFileHash and duplicate/shared-position ownership. Declare exact path, error, close and environment/CWD domains. Cached JDK reads cannot silently mix with native mutation; retain a coherent native family or refuse unsupported combinations. |
| **S6 — capability-based packaging** | Analyze alongside implementation; change packaging only after the required services and dependency graph are proven. Test fresh-source standalone JARs, arguments, exceptions, exit status, profile/ABI refusals and two-launch cleanup. Omit BC, providers or native assets only when semantic roots, physical emitted classes, initialization, failure and cleanup paths no longer require them. Preserve full-export library behavior. |
| **S7 — optional native capabilities** | Maintain separately declared raw descriptors, terminals, signals, real C FFI, mutable process state and unported platform/math contracts. Qualify each claimed capability or refuse it clearly. Existing bootstrap/native dependencies stay until omission is demonstrated. |

S0 is the common entry point. S1, the IO overlay and completion work become
parallel lanes once their shared interfaces are proven. S3/S5 follow the IO
dependencies; S6 consumes the selected services. S7 is not a prerequisite for
S1. Current-profile compiler work, pruning and startup measurement continue
independently; no size or speed improvement follows from this goal record.

## Acceptance and evidence

1. Reproduce the selected hosted target units from pinned source/configuration
   inputs. Record source, overlay, unit/import, JSTG/RTS ABI, JVM/classfile,
   machine, OS/architecture, provider and native-capability bindings. Wrong or
   mixed target/host/profile artifacts refuse deterministically.
2. Compile actual Haskell acceptance programs freshly through the qualified
   installed source-to-JAR route. Copy only each JAR outside the checkout and
   compare bytes, stderr, exit status and errors with independent pinned native
   GHC evidence. Constant-only Typeable output or a Java harness is insufficient.
3. Demonstrate S1 fingerprint edge cases: empty/NUL/BMP/non-BMP strings, digest
   block boundaries, fingerprint-list order, concurrent/duplicated/abandoned
   evaluation, cancellation and provider failure. Preserve raw ABI coverage.
4. Demonstrate real Hello stdout exactly `Hello JVM!\n`, empty runtime stderr
   and exit 0 through runMainIO; also changed source, stderr and flush cases.
   Prove the S3/S5 supported buffer/input/file domains with compiled examples.
5. For every blocking claim, demonstrate S4 cancellation, masking, lifetime,
   request-root, resource-adoption and shutdown behavior, including negative
   deadlock cases. Declare unsupported devices or interruptibility explicitly;
   selecting a native fallback alone is not qualification.
6. Preserve standalone launch validation, integrity/lifetime checks, owned
   processes and extracted-asset cleanup. Any claimed asset omission has both
   semantic and physical dependency evidence, including failure paths.
7. Keep a per-family supported/unsupported/incomplete matrix and retain original
   regressions in existing repository suites. Completion requires the selected
   S0–S6 domains together; early milestone success is not whole-base or Goal 0017
   compatibility. Claims for S7 remain capability-specific.
8. Instrument first and compare matched inputs before claiming startup, memory
   or size improvements. Metadata pruning alone does not prove bytecode or
   native-asset removal. Reuse passed evidence while relevant bindings hold.

## Ownership, resources and integration

Use the existing project status/backlog for actual owners, paths, next runnable
results, dependencies and completed/queued/qualification states. No workers are
assigned by this goal record. Reconcile current deliveries before dispatch.
Muse retains shared profile, frontend, Admission/Codegen/Loader, RTS lifecycle,
build/install, inventory and manifest integration ownership. Family writers own
isolated disjoint overlays, services and focused tests; keep authors for fixes.

Use existing Make targets and regression suites. Current BUILD policy applies:
focused checks, continuous integration and one broader relevant check on an
assembled batch when warranted. No separate goal or approval packet per slice.
Keep at most six total writers including every descendant and integrator,
fewer under contention, and one heavy build/test job globally. Preserve the
hard resource limits, restricted generated-program execution, no network and
owned cleanup. Investigate after two failures at the same blocker. No push.

## Non-goals

- Replacing Haskell base policy with Java implementations or introducing public
  Haskell/Java interop, JNI, Unsafe, private JVM APIs or a packed guest heap.
- Changing source pins, weakening oracles or silently replacing the current
  native-compatible profile under its existing identities.
- Removing all native application capabilities, Bouncy Castle or assets merely
  because one high-level service has a hosted implementation.
- Completing all primops/base packages, activating blocked Goals 0013/0015, or
  claiming Goal 0017 qualification from these selected examples.
- Changing Goals 0029/0030's native compiler deployment requirements, requiring
  a JVM-hosted compiler, or making this work block current functional lanes.

## Completion record

Scope adopted 2026-10-17. S0 profile/interface preparation is the initial scope;
no hosted profile, service implementation, executable acceptance or performance
result is established by this record. The ADR amendment, target build and
managed-call proof remain concrete execution prerequisites. Record exact
commands, bindings, outcomes, unresolved defects and unsupported domains in the
existing implementation status/evidence source as milestones execute.

## Research input

`docs/research/JVM-HOSTED-BASE-AUDIT.md`, research branch
`audit/jvm-hosted-base-20261017`, commit
`4416dd6258fb81f1941ab2b5c3dad9f6060dbfbf`, SHA-256
`95530d68bc818a6d6775c256956c0cbbddcbc1532cfa2004685a7aedd658e0ec`.
The report is retained in the separate hosted-base audit worktree. This
goal-only change does not merge that report. Its S0–S7/G1–G8 planning and
evidence limits are inputs; historical implementation status is not a current
assignment or qualification claim. Rebind the selected report and implementation
baseline before dependent execution.

## S0 profile/managed-call candidate (Muse integrator, 2026-10-20; PROPOSAL ONLY, UNRUN, no push)

Reviewable candidate, not adoption: no interface is frozen, no
overlay/service implementation starts, and no accepted ADR,
registry, product, build, schema, or oracle changes here. Sole
integration owner/doc writer is Muse; FP and the runtime author
are readers, completed idle retained. Native Goals 29/30 and
the current 46-check qualification stay independent; no
BC/native asset removal and no size/speed/compatibility claim.

Evidence (Root's two bounded read-only investigations at
413117a6f, reconciled; S0 rebinds the actual runnable baseline
— OS/arch/JDK 25.0.3 plus target units — before execution, and
the labels below are inspected records/source expectations, not
a new qualified executable baseline):
pinned GHC `2c2ebfa8`; installed G51153 index `4592d704`;
header profile `stable-ghc-9.14`, `jstg-2.2-draft`, `jvm64`,
`word64`; RTS `Abi.java` constants `JSTG2.2` /
`ghc-jvm-rts-0.4-draft`; emitted codegen 8043 / checked linker
229. Export maps `BoxedRepUnlifted` to unlifted, `IntRep` to
int, `AddrRep` to addr, retaining primop/primcall/foreign
convention, safety, target label, and function bit; JSTG-V2
keeps the existing three operation forms (primop, primcall,
foreign) with no full source signature/unit in the record. Pinned primops admit
`ByteArray#`/`MutableByteArray#` FFI under `UnliftedFFITypes`;
safe native FFI needs pinned storage plus keep-alive rooting
— a physical native pin, distinct from the RTS Pin monitor,
and not a requirement on every bounded managed leaf;
`contents#` is an address/pinned-pointer route, not a managed
span, and no managed-array primop exists. RTS `ByteArrayOps`/`ByteArray`
already check negatives/narrowing/logical length/widened
addition, with whole-span snapshot/write under pin and
mutability guards; freeze/thaw share storage/length/pin and
shrink updates the logical bound. `Addr.MANAGED` is an opaque
closure identity that refuses memory/FFI use; `StableTable`
offers stale-ID/carrier-identity precedent but its global
`RUNTIME` assumes one program per JVM (no service
kind/generation/program-realm contract); `NativeOpLease` is
physical storage only, not a semantic root. Suspension
materializes continuations before park, and safety is preserved
at admission — a late backend tag cannot authorize suspending
an unsafe call. Carrier availability admits no service/token
semantics; a valid array reference is not a revocable token.

Proposal (candidates only; each needs independent review
before any consumer depends on it):
1. Scope an ADR0015 overlay exception narrowly: separately
identified target profile plus explicit overlaid
modules/labels. Candidate name `hosted-jdk25-v1` stays a
candidate. Current native profile, raw MD5/device contracts,
native GHC package DB, and oracles are untouched. Bind
overlay/config/unit/import/ABI/required-feature/provider
assets; unknown or mixed profiles refuse. State per label
whether the existing foreign encoding with new profile-bound
exact labels is proposed, or a new JSTG form — with the
semantic-feature and ABI-validation change each needs. Never
reuse old POSIX/GMP/MD5 labels with different meaning; no
blanket generic-FFI admission and no public Java interop.
2. Minimal managed array+offset+length bounded leaf over the
existing unlifted lanes and checked operations, with full
source effect and keep-alive rooting obligations. OPEN:
typed token kind, incarnation, program realm,
owner/release/revocation, and logical-vs-physical root
classification (fiber lanes/stacks supply semantic roots;
array leaves do not; new token holders need an explicit
semantic-vs-physical edge classification). No invented wire
format, token implementation, or opaque-`Addr` shortcut; the
global stable table is not proof.
3. One falsifiable compiled-Haskell O0/O1/O2 array-span
roundtrip: nonzero offset, unchanged outside sentinels,
native-oracle agreement; bad shape/label/safety/profile/
overflow/frozen-destination and stale/wrong-kind/
cross-program-token cases must refuse. Array copy alone does
not complete S0. A bounded synchronous leaf may be an initial
subslice, never a waiver of the token/lifetime/effect
requirements. Later IO/suspension and S1 consumers wait for
their actual prerequisites.
4. Implementation paths and owners stay CANDIDATES until the
profile/interface is adopted and target units build; no
dispatch before genuine prerequisites.

Next falsifiable S0 milestone: the adopted profile plus the
O0/O1/O2 span roundtrip with native-oracle agreement and the
refusal cases above, all bound to a rebound runnable baseline
— not array copy alone, and not this proposal text.
