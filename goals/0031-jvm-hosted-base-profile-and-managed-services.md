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

## Completion record reconciliation (Phase 26, release packaging turn)

S0 compiler/codegen admission, lowering, and round-trip slice delivered (`70efee213`). Exact commands and results this turn: `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK). Verified artifacts: `docs/release/RELEASE-MANIFEST.json` (profile `ghc-9.14-jstg-v1-jvm25-64bit`, platform profiles `pure-jvm`, `native-ffm-posix`), `docs/release/SBOM.spdx.json`, `docs/release/PATCH-INVENTORY.md`, `docs/release/NEXT-GHC-ADAPTER-DRILL.md`; ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live. Delegated runs: none; direct single-writer turn, no subagent branches. Review: Fable review owed; working tree left ready and uncommitted. Defects: 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn. Detached clean-checkout result: deferred: tree retained uncommitted for Fable review; rerun at commit time.

- **Outcome:** active implementation slices landed on master; goal status in state/goal-state.json is active; in-scope slices: S0 compiler/codegen admission, lowering, and round-trip check (`70efee213`); S0 RTS managed byte-span snapshot table and lease protocol (`bc02ea6ef`); boot-library admission (`14eaac9ec`)
- **Final commit:** pending (status in state/goal-state.json is active); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `bc02ea6ef` (Goal 0031 S0 RTS managed byte-span snapshot table and lease protocol); `70efee213` (Goal 0031 S0 compiler/codegen admission, lowering, and round-trip check); `14eaac9ec` (Phase 21 boot-library closure)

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

## S0 profile/managed-call candidate (Muse integrator, 2026-10-20; concrete S0 revision; PROPOSAL ONLY, UNRUN, no push)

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

Candidate source/ABI (concrete; adopts nothing, freezes
nothing, implements nothing — each item needs independent
review before any consumer depends on it):

1. Four NEW profile-bound exact `ccall unsafe` STATIC
function labels in the target-only module
`GHC.JVM.Internal.ManagedSpan`, carried by the existing
JSTG `foreign` encoding (closed k/conv/safety/target/label/
is_function keys; exact new strings need no reader change,
no new JSTG operation, and no ghc-internal patch for a new
module):
`foreign import ccall unsafe "ghcjvm_s0_realm_v1" cRealm
:: IO Word`
`foreign import ccall unsafe "ghcjvm_s0_capture_v1" cCapture
:: ByteArray# -> Int# -> Int# -> IO Word`
`foreign import ccall unsafe "ghcjvm_s0_writeback_v1"
cWriteback :: Word# -> Word# -> MutableByteArray# RealWorld
-> Int# -> Int# -> IO Int`
`foreign import ccall unsafe "ghcjvm_s0_release_v1" cRelease
:: Word# -> Word# -> IO Int`
Expected lanes: void->word; unlifted,int,int,void->word;
word,word,unlifted,int,int,void->int; word,word,void->int.
Actual O0/O1/O2 export shape is UNPROVED (first milestone).
The pinned compiler accepts primitive unlifted FFI args and
passes them unchanged, and the `MutableByteArray# RealWorld
-> IO ()` shape has a real in-tree declaration precedent;
safe-FFI physical pin/keepAlive stays distinct from the
bounded unsafe leaf. Never reuse old POSIX/GMP/MD5 labels
with different meaning; no blanket generic-FFI admission and
no public Java interop. Reader-verified pinned-compiler fact:
native unlifted-array FFI formals lower closure to payload
pointer — a JVM intrinsic lowering MUST pass the managed
`ByteArray` object through the unlifted lane, so the same
Haskell signature does not imply ordinary native FFI
compatibility, and the native C payload oracle cannot
establish the JVM object path (actual O0/O1/O2 proof owed).
`Codegen.emitForeign` is a closed per-label chain over
`Admission` predicates: the four labels each need an explicit
profile row, emitter, and loader-runtime reachability — new
source FFI declarations cannot run a generic ccall, foreign
rows are not `Primops.spec` entries, and the native profile
must refuse the new labels.

2. Word domains, failure codes, and the bounded lease
protocol (replaces the earlier validation-time linearization:
a SUCCESSFUL release while a looked-up writeback is still
in flight had undefined revocation meaning). Realm and
incarnation are positive 63-bit serials, 1..Long.MAX_VALUE
— no 0, no overflow, no reuse — represented `Word64`; no
full-`Word` counter-wrap claim. Realm serials are
JVM-lifetime unique, incarnation serials per-realm unique,
so a stale handle can never alias a later snapshot. Realm
and capture return 0 on any refusal (bad source, bounded
exhaustion at one outstanding snapshot per realm):
capture 0 is the documented generic refusal. Writeback/
release return `Int` under a fixed source-defined mapping:
0 success; writeback -1 length mismatch, -2
offset/bounds/narrowing, -3 frozen destination or
mutability violation, -4 registered lifted cells in the
DESTINATION span (the old "source span" code was
impossible — writeback takes no original source argument
(cCapture DOES take the source ByteArray); capture-side bad
source already returns 0), -5 stale/
revoked token, -6 realm mismatch or closed realm, -7 BUSY
(concurrent entry use or closing realm); release 0
invalidated, -1 stale/repeated/unknown token, -2 realm
mismatch or closed realm, -7 BUSY while a borrow is
active. Haskell decodes the raw `Int` through a total
function into `Either S0Failure ()`; unknown future codes
map to a catch-all failure (fail closed). Runtime expected
failures return defined codes, never uncaught Java
exceptions across the FFI ABI.
Writeback, under the SAME realm monitor, atomically looks
up the LIVE entry and increments activeOps, then drops the
monitor BEFORE DestPin; the whole preflight (length,
offset, bounds, narrowing, mutability, destination
lifted-cell scan) runs BEFORE the first store, then a
bounded copy, then finally Pin release followed by
activeOps decrement under the monitor. Release, under the
monitor, returns BUSY without changing entry liveness
while activeOps > 0, and atomically revokes/removes on 0
for success. Thus NO write lands after a SUCCESSFUL
release, with no waiting, parking, or spinning inside
UNSAFE — and release can never falsely succeed while a
borrow is active. Owned close runs only after scheduler
quiescence plus allowed flush/finalizer uses: it
transitions CLOSING first (new leases refuse), and with
activeOps > 0 reports cleanup BUSY as failure — no
clean-close claim, no force clear, no automatic retry or
wait inside unsafe; the final active op's finally may
dispose the physical detached bytes after Pin release. A
normal quiescent close observes 0, then revokes and
closes. Haskell single-owner bracket sequencing means
writeback returns after the lease finally, so release then
expects SUCCESS; a BUSY cleanup failure is surfaced and
recorded while preserving the primary exception — never a
silent release claim and never freeing the one-outstanding
entry early. The bounded abandoned 4096-byte entry is
retained until owned close. Release and realm-close never
take DestPin (invalidation is table-state only): SourcePin
is released before token publication, the table lock
before DestPin, no dual-pin lock and no table-monitor to
Pin inversion. Capture copies at most 4096 bytes of a
strong plain span into an isolated RTS byte[] under the
SAME Pin, refusing a registered lifted-cell intersection
before the copy, and retains no original array/closure/
fiber; the snapshot is physically-owned data with no guest
semantic edge and no guest refs (the existing unchecked
vector snapshot is not authorization; pure fingerprint
state stays S1-open). Abandoned bytes are reclaimed only
by owned runIO final cleanup after allowed flush/finalizer
uses (shutdown precedes finalizer drain, so no early
clear). A realm that fails linker resolution behaves as
closed (capture 0, writeback -6, release -2); callers never
select a realm. No separate close label in this candidate;
whether one is needed stays OPEN. Concurrent token use is
outside the S0 compiled claim; the lease protocol gets
Java controlled-race fixtures, not multiprogram or
cross-JVM transport claims.

3. Descriptor plan (binds before execution; no claimed
implementation). A new distinct hosted-service profile
field/descriptor (candidate name `hosted-jdk25-v1`), never a
relabel of stable-ghc-9.14/jvm64/jdk-25. The JSTG profile
object and producer record are closed-key
(`checkProfile`/`checkProducer`), and the Java reader
enforces closed top/profile keys, the V2.6 profile gate,
and V2.4 unknown-feature refusal (read at `Reader.java`
top/profile keys, profile gate, and requires admission —
the current reader already rejects a new profile, no
Java-gate assumption). Use the EXISTING `profile_id` with
the hosted candidate value distinct from `source_profile`
`stable-ghc-9.14` (machine `jvm64`/word 64 unchanged) —
no invented field just to represent the target ID; if the
descriptor hash needs a genuinely NEW field, it is named
as proposed with its closed-schema and semantic
obligation defined, never claimed implemented. The new
closed required feature/version candidate
`managed-snapshot-v1` travels through `requires`, which
old consumers refuse as unknown. Verified strict readers
are facts; anything beyond them is obligation, not
automatic — every production path needs target
profile/feature preflight, and no automatic old-consumer
refusal is claimed for a path that does not enforce it.
Producer CLI, resource bindings (`expectedProfile`,
bootlib index), manifests, and the linker must all carry
the hosted feature; the current markers lack the contract
and gain no silent default. The whole validated
target-program unit closure is allowlisted from the
program record — no synthetic origin-declaring unit, and
no retagging of old cached native JSTG as hosted. The scoped ADR0015 exception names the target profile
plus explicit overlaid modules/labels only; current native
profile, package DB, and oracles are untouched. The
target-only probe unit avoids patching ghc-internal now,
but later S1 overlays still need explicit exceptions, and
unproven mixed native/hosted units refuse. Unchanged exact
shareable units vs affected rebuilds: explicitly OPEN.

4. Next source-preparation paths (CANDIDATES, no dispatch)
and milestones. Paths: target-only ManagedSpan probe unit;
RTS snapshot table plus the four label implementations;
descriptor/reader seams above; O0/O1/O2 export-shape plus
roundtrip fixture. Milestones, all bound to a rebound
runnable baseline: actual compiled export lanes as
declared; profile-bound label resolution with mixed-profile
refusals; the O0/O1/O2 span roundtrip (nonzero offset,
unchanged outside sentinels, native-oracle agreement) with
every refusal case above including stale/repeated release
and realm mismatch; wrong-kind honesty stays helper-level
(one admitted kind) — a compiled-Haskell wrong-kind PASS is
not claimed. Cross-realm helper tests establish the lease
protocol only, not concurrent-multiprogram or cross-JVM
qualification. The native oracle uses the exact scalar ABI
with ordinary payload pointers copied INSIDE the unsafe
call, never retained; spans guarded and negatives refused in
Haskell so C never sees them. Oracles stay protected. A
bounded synchronous leaf may be an initial subslice, never
a waiver of token/lifetime/effect requirements.

Open consequential decisions: the shareable-vs-rebuilt unit
split; whether the one-outstanding bound generalizes beyond
S0; whether a realm-close label is needed; proof of the
pin/lock ordering and the hosted-mode reader gate at
implementation time. Actual O0/O1/O2 export shape, target
profile/unit descriptor binding, and build are UNQUALIFIED:
this is a source candidate only. The recorded basis is
Root's full 257-delta review plus FP's consequential
adversarial review with the bounded lease correction — not
a runtime PASS. No source implementation dispatch until
genuine adoption and prerequisites; no operator question is
needed for this routine correction. Only this candidate
text commits — no freezing and no delivery claim.

Read-only review record (scoped, evidence-backed; narrows
the descriptor claim above, changes no prerequisite).
Java Reader: closed top/profile keys, V2.6 profile gate,
and V2.4 unknown-feature refusal verified in tree — the
current reader blanket-rejects the hosted profile, which
is a coherent refusal but not a hosted-aware gate; the
planned Reader edit (admit `hosted-jdk25-v1` +
`managed-snapshot-v1`) is the gating item for coherence.
Haskell validator: closed keys hold and abi/machine/word
values are gated, but profile_id/source_profile values
are NOT — any such string passes structurally — so the
fail-closed claim covers `requires` and the Java side
only; a Haskell-side hosted value gate is OWED, not
established. `parseBootIndex` parses and enforces schema,
exact ghc_version/jstg_abi values, frontend SHA, and doc
path/SHA rows (discovery adds existence/digest checks) —
that existing validation stands — but it never reads
profile_id/source_profile/requires: a same-toolchain
hosted index passes, so the hosted target profile/feature
preflight must precede reuse. Production intake gates
ghc/ABI exactly, never profile identity. I-A/I-B/I-C
yielded unwired drafts as scoped; shared wiring stays
Muse-owned and lands only after this review.

## S0 preparation plan/scope revision (Muse integrator, 2026-10-20; SOURCE PREP ONLY, UNRUN, no push)

Existing Goal31 criteria are unchanged. This revision records
what source preparation may proceed while native
qualification waits on disk: new files only, no compilation,
no service/runtime implementation, no qualification claim,
no S0 completion, no activation of Goals 13/30. The ADR0015
scoped decision stays a prerequisite of any overlay
application; no ghc-internal overlay is applied and no new
service executes in this preparation. Native Goals 29/30
and the current-profile compiler stay primary; hosted prep
never becomes a prerequisite of FIRST46 or native Hello.

STABLE candidate interfaces (decided here, frozen for
parallel prep; shared wiring stays Muse-serialized after
the read-only review below — no exclusive path loans):
I-A producer config: new typed helper
`frontend/src/GhcJvm/Frontend/S0Profile.hs` plus focused
fixtures under `frontend/test/s0-profile/` — profile
descriptor type and renderer for
profile_id `hosted-jdk25-v1`, source_profile
`stable-ghc-9.14`, jvm64/word64, requires
[`managed-snapshot-v1`]; default current-native bytes and
behavior preserved; unknown profile/feature inputs fail
closed. `Main.hs`/`Export.hs` wiring is Muse-owned and
lands only after review. I-B target artifact: new files
only under `s0-prep/target-artifact/` — recipe
parameterization reusing the existing export derivation,
retained rebuilt `.hi`/needed `.o`/native import
resources, actual matching ghc-pkg registration (never
fabricated ABI hashes or NULL fields), private TARGET
package DB and unit-closure binding, hosted output paths
separate from the native oracle DB; Nix/Makefile wiring is
Muse-owned. I-C probe fixture: new files only under
`s0-prep/managed-span/` — target-only ManagedSpan unit
draft with the exact four candidate labels/signatures,
Haskell O0/O1/O2 fixture sources (UNRUN), and bounded
native payload-oracle prep in portable C11 (author reads
`~/.config/ai/C_GUIDELINES.md` first; SPDX headers;
LICENSE-compatible; no hand crypto; no unsafe
out-of-bounds calls; no fake Hello; no generated numbered
entry selection). Profile/wrong-kind/cross-realm coverage
is honest helper-vs-compiled. Writers never touch shared
Spec/Codegen/carriers/manifests/registration/driver/
install paths, `SourceToJar`, `StagePolicyIO`, FIRST46
sources, or the frozen batch worktree; zero new primop
compatibility claims.

Owners and bounds: Muse integrates (sole shared-path
writer); Root coordinates qualification and owns status;
retained FP/Chr stay available for qualification
corrections (never duplicated); the compiler-policy and FP
readers are complete/idle. Prep writers run ≤15min each,
≤8MiB new files, isolated worktrees, disjoint allowlists,
source only, no compilation; narrow non-compiling static
checks with pinned tools only, never a false PASS as
acceptance. One fresh scoped READONLY adversarial review
of the profile/config/unit-binding decision lands before
any shared wiring is adopted; the reviewed 4-label/failure
code/span/lease assumptions carry unchanged. Writers do
not cross the unfrozen interface and S1/runtime/services
do not start before S0 proof. Next runnable result is
unchanged: FIRST46 PASS, then fresh native build/install/
JAR subject to caps.

## S0 prep correction intake (Muse integrator, 2026-10-20; SOURCE ONLY, UNRUN, no push)

Queue A and C corrections (workflow `s0-prep-corrections`,
task `01a15a1c-95c6-7bd3-8db3-2592ec5fbe2c`, both lanes
completed) intaken from isolated writer worktrees; the
writers could not commit (sandbox denies worktree git-lock
writes), so Muse copied the 9 corrected files verbatim and
commits them here. Corrections authored by lane writer SDK
`native_v112_java_check_fixes`; reviewer read-only, no
shared-path edits by writers. No other file touched.

Queue A (`frontend/src/GhcJvm/Frontend/S0Profile.hs`,
`frontend/test/s0-profile/check.py`,
`requires-hosted-jdk25-v1.json`): closed vocabulary is the
sorted-unique union of the computed Export feature set
(`bignat`, `ffi`, `prim-call`, `profiling`, `rubbish`,
`ticks`, `vec`) plus the hosted minimum
(`managed-snapshot-v1`); native requires keeps `ffi`,
hosted requires `ffi` plus `managed-snapshot-v1`;
`renderS0Requires` normalises to the sorted-unique union.
`check.py` compares parsed JSON objects, dispatches
fixtures by plain-string `profile_id`, reads the five
`profileJ` key/value pairs literally from `Export.hs`,
and asserts admittance of both ids and both features.
Pure controls: `py_compile` PASS, both JSON fixtures
parse; compiled Haskell/driver checks UNRUN.

Queue C (`s0-prep/managed-span/`, 6 files): fixtures are
loud acceptance sources (named checks, stderr report,
non-zero exit); writeback/release refusal matrices assert
every documented code plus `maxBound`/`minBound`/`-8`/`-99`
fail-closed boundaries and unchanged-on-refusal bytes.
`ManagedSpan.hs` adds the source-level oracle adapter
(`OracleCaptureArgs`/`OracleWritebackArgs`,
`s0MaxSnapshot = 4096`, validated constructors) and the
ABI-truth note: `ghcjvm_s0_*` (managed-object) and `s0_*`
(native-payload-ptr) are DIFFERENT interfaces sharing only
status/token domains; negatives refused in Haskell, C
paths are backstops. Oracle `.h`/`.c` changes are
comment-only. Exact runnable commands, `-main-is` entry
selection, link prerequisite, and the no-numbered-entry /
no-JVM-qualification fences are recorded in the README.
All compiled acceptance UNRUN.

Remaining deps: fresh FIRST46 + native build/install/JAR
qualification (Root-owned, subject to resource admission);
pinned-GHC export-shape proof for O0/O1/O2; milestone
harness with actual array lengths, RTS/probe
implementations, and JDK runtime. No qualification
claimed; interfaces stay frozen for prep.

## S0 prep second intake + maintained test targets (Muse integrator, 2026-10-20; SOURCE ONLY, UNRUN, no push)

Queue A revision (`afe9c858`, in-tree `703fdd5fd`): the
requires API now takes caller-computed features —
`composeS0Requires` validates both lists and returns the
sorted-unique union, `renderS0Requires` renders it or
refuses with no JSON value. Native minimum is empty (`ffi`
arrives only through the computed list); hosted minimum is
`[managed-snapshot-v1]`. `check.py` (225 lines) drives a
pinned-GHC `-Wall -Werror` base-only Haskell helper over
actual lists (empty / ffi / other / unsorted duplicates /
hosted insertion / unknown computed / unknown minimum /
`checkRequires` order preservation) and pins each expected
profile id and fixture independently of the rendered id
(ID-swap catching). All source-reads verified: sorted-keys
canonical bytes match `Json.render` (`sortOn fst`, compact
separators), `checkRequires = mapM checkFeature` preserves
order, `S0Profile (..)` exports fields for the record
update, fixture parses to `["managed-snapshot-v1"]`.

Queue C probe (`041d5d2`, in-tree `0bbe865a6`; wording fix
`0f30a2e`, in-tree `8102f98d8`): new
`NativeOracleProbe.hs` (128 lines) calls the four actual
`s0_*` C functions with live `Ptr Word8` buffers and true
`Int64` lengths — realm/entry admission, wrong-realm and
length-mismatch refusal with unchanged bytes, nonzero-offset
writeback, release/stale/double-release, zero-length spans,
4096/4097 capacity boundary — with per-check PASS/FAIL
lines and nonzero exit on any failure. No JVM-label calls,
no concurrency or managed-runtime claim. The `0f30` fix adds
the missing parentheses around `pure (list ++ dstChecks)`
and re-labels the fixture sketches as non-linking decoder
sketches (they cannot link: `ManagedSpan.hs` needs absent
`ghcjvm_s0_*` implementations).

Maintained targets (Makefile, dry-run verified, never
executed): `make s0-profile-check` runs the existing
`check.py --ghc "$(PINNED_GHC)"` under `timeout -k 10 390`;
`make native-s0-oracle-probe-check-build` compiles
`s0_oracle.c` with the recorded clang
(`-O2 -std=c11 -Wall -Werror`) and the probe with the
pinned oracle GHC (`-O0 -Wall -Werror`, base-only), all
objects under `$(BUILD_ROOT)/s0-prep/oracle-probe-obj`
and the binary under `$(BUILD_ROOT)/native-cli/bin`;
`make native-s0-oracle-probe-check` builds then runs it
bounded (`timeout -k 10 120`). README command sections now
point at these targets with a native-only scope note.

KNOWN UNQUALIFIED REFERENCE-MODEL DEFECT (useful
failing-first coverage, not evidence): `s0_oracle.c`
`s0_release_v1` returns `S0_REALM_MISMATCH_CLOSED`
(enum -6, comment says "-2") and `S0_STALE_REVOKED`
(enum -5, comment says "-1"), but the Goal31 contract
(lines 299-301) requires release -2 (realm mismatch) and
-1 (stale) — distinct from writeback -6/-5. The new probe
correctly expects -2/-1 and will expose this on its first
run. Do NOT weaken the probe, alter the protected C
oracle, change goal criteria, or claim a C-probe PASS:
preserve the first failing native run before a separate
justified oracle-contract correction and review.

Qualification owed (Root-owned, leased batch while native
authors work): `s0-profile-check` and
`native-s0-oracle-probe-check-build`/`-check` assembly and
execution; pinned-GHC export-shape proof for O0/O1/O2;
unchanged pure17/IO21 are NOT rerun (no affected helper
changed; old archived receipts stay immutable). Native
critical path stays primary; no profile/service/runtime
expansion; no S0 completion claim.

## S0 first native run + release-contract correction (Muse integrator, 2026-10-20; SOURCE RECORD ONLY, UNRUN after fix, no push)

First run (Root27149 EXIT1, CLOSED/FREE; raw preserved at
`/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-s0-profile-oracle-first-20261020-zoo_n4i0`,
`batch-outcome.json` sha256 `d3ca0d44aae5bead…`):
`s0-profile` component PASS, exit 0, wall 3.43s. Native
component exit 2 (make-level): C11 strict + pinned-GHC
build PASS, 16 FFI rows with exactly the predicted 2
failures — `FAIL wrong-realm release refused` and
`FAIL double release is stale` — 14 PASS otherwise,
stdout sha256 `bbdc30a6a361f7d1…`, stderr
`20ce4646216ed3f8…` (empty), wall 6.03s. The KNOWN
reference-model defect above is now observed (not
hand-transcribed): probe expectations -2/-1 stood, model
returned -6/-5. No JVM/service/profile claim; first
failure retained, never replayed for this scope.

Separate contract correction intaken (`20db27cc0`, in-tree
`636a066ac`, Moritz author, byte-identical .c/.h):
`s0_release_v1` realm-mismatch and stale branches now
return distinct `S0_RELEASE_REALM_MISMATCH_CLOSED` (-2)
and `S0_RELEASE_STALE_UNKNOWN` (-1); writeback -6/-5,
order/state/tokens/payload/bounds/BUSY unchanged; Goal31
contract lines and probe expectations unchanged. The
separate-review condition is satisfied; this correction
is SOURCE ONLY and UNRUN — it qualifies only on a fresh
rebuild + rerun (Root-owned), not by this intake.

Owed next (Root-owned): rerun
`native-s0-oracle-probe-check` against the corrected
model; pinned-GHC O0/O1/O2 export-shape proof; broader
S0 deps unchanged. No S0 completion claim.

Rerun complete (Root90370 exit 0, CLOSED/FREE
`2026-10-20T17:52:27.437001Z`, within hard deadline; raw
at `.../jvm-ghc-s0-oracle-status-first-20261020-u9qpc4dp`,
stdout sha256 `c6d0f71bfe84e69e…`): maintained
`native-s0-oracle-probe-check` strict C11 + GHC 9.14
ALL 16 PASS, wall 4.23s, exit 0 — the two corrected
release branches included. Sources byte-identical 3-way
(author `20db`, integrated `636a066ac`, live). Original
native 14 PASS / 2 FAIL retained as the separate first
failure; contract correction reviewed separately. No
JVM/profile adoption, no S0 completion claim. Profile
helper 3.43s PASS carries (no affected change, no
rerun). Still owed: O0/O1/O2 export-shape proof.

## S0 export-shape route checker intake + ordinary-export trial scope (Muse integrator, 2026-10-20; SOURCE ONLY, UNRUN, no push)

Intaken `e89e3118b` (author branch `agent/grok/0031-s0-export-route-20261020`
commit `bc2132ba`, Moritz author, exact 2 paths byte-identical):
`s0-prep/managed-span/check_export_shapes.py` (+42/-10) now requires
an explicit `--route ordinary|conservative-jstg-only` bound BEFORE
reading documents, with one exact pinned producer record per route
(ordinary `ghc-jvm-frontend 0.1`, conservative with the
`-jstg-only` suffix); unchanged CALLs/profile/flags/graph/shapes.
New `s0-prep/managed-span/test_export_shapes.py` (76 lines, 5 pure
controls, no compiler/child). Root FULL-diff + FP route-contract
reviews CLEAR before this decision. NOT intaken: branch follow-up
`9605b47fd` (field-term identities, unreviewed) — stays on the
author branch for a separately reviewed intake.

Carried: Root6820 capture7 PASS 17.80s / build 5.74s (CLOSED/FREE
`2026-10-20T18:58:54.928697Z`, clean `ff3e23e8f…`, no drift);
machinery3 PASS 13.77s carries; installed-Hello R98650 stays CLOSED
(GMP deny; install PASS preserved, no replay).

Trial scope (Root-owned GO after this intake, existing Goal31 actual
shape milestone; no new goal/cap raise/hosted activation): FIRST
ordinary-export run under `normal240 = 150 + 90` (auto0/infra0):
three fresh ordinary-route module exports O0/O1/O2 (30s each) +
checker (10s), fixed `--route ordinary`, owned source/output/stub/
tmp/HOME, actual frontend single SBPL, no Main/C-link/service.
Exact qualified 830 binary unchanged; producer/source profile
bindings (1857 inputs) carried. Heavy use fills the independent
heavy while product tool-runtime fixes proceed. Result recorded on
completion; no S0 completion claim from this trial.

## S0 follow-up intake + ordinary-export trial result (Muse integrator, 2026-10-20; SOURCE RECORD, no push)

Intaken `7919029a2` (author branch tip `9605b47fd`, Moritz author,
exact 2 paths byte-identical, `py_compile` clean): valid TERM
record selector (`ns:f` + required string parent keeps parent
identity), malformed/non-term ids refuse, `nsv` FFI wrappers
strict; no CALLS/profile/route/graph weakening. 9 pure controls
(author-reported PASS; Root reran — see below).

Trial S (Root46533 exit 1, CLOSED/FREE `2026-10-20T19:17:11.083679Z`,
1923 bindings, no drift, scratch clean; raw at
`.../jvm-ghc-s0-ordinary-export-first-20261020-ejjbr1vh`, 1880 exact
H1 source/tool bindings in receipt): fresh ordinary-route 830
module exports O0/O1/O2 ALL PASS (1.013s/0.587s/0.628s), then the
bc213-era reader returned UNSUPPORTED on the first actual `ocLen`
fterm — ORIGINAL FAILURE PRESERVED, no replay. This is the
concrete evidence that motivated the `9605` reader correction.

Trial F (Root90358 exit 0, CLOSED/FREE `2026-10-20T19:22:50.787624Z`,
1254 bindings, no drift, within hard caps; raw at
`.../jvm-ghc-s0-field-reader-first-20261020-x5znm3p5`, cleanup
`62aa7f41…`): 9 pure controls PASS (0.450s); changed reader on the
actual 3 SAME hash-bound docs PASS (0.275s) — all 4 labels exact
shapes, one occurrence each, `ByteArray#`/`MutableByteArray#`
unlifted preserved. Authoritative:
`s0-export-shapes-outcome.json` = `PASS_NATIVE_HEADER_EXPORT_SHAPES`
(`producer_route` ordinary, `source_commit` 9605b47f…, producer
aeffd14c5…). Fresh FIRST120 = 30+90, source 9605, 0 retry; S240 +
F120 = 360 reserved explicit, old windows spent, no time credit.
Goal31 actual-shape proof now qualifies NATIVE HEADER ONLY — source
exports are observable (milestone, not just prep); no hosted/JVM/
native-ABI/lifetime/S0-completion claim, genuine prereqs held.
