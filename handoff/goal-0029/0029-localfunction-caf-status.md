# 0029 local-function CAF status + REQUEST (Muse branch delivery)

Slice: `0029-local-functions` actual008 end-to-end compiler ownership.
Branch: `agent/muse/0029-local-functions-20261030` (integration branch and
Root working index are NOT this branch; do not merge or push).
Base: Root `60fa4098e8` intake plus five cherry-picked Root commits in order
`060c79e05`, `3af505fdf`, `80369ea43`, `e57f4e3ce`, `90d68a19c`
(equivalent `624`/`29bf`/`9a` already carried, not redone).
Failure owned: actual emission3 declines `collection CAF resume group
disagrees with source-owned word geometry` at the envelope join; evidence
retained under `/private/tmp/jvm-ghc-cgrun008-finished-emission-3` and
`/private/tmp/jvm-ghc-0029-admitted/shell-tmp/cgrun008-finished-emission-3`.

## Owned changes (uncommitted working tree, for Root review)

- `native-hs/plan-model/ModuleScaffold.hs` — new exported
  `joinCafRegistrationsWithLocalFunctions` before the unchanged
  `joinCafRegistrationsWithAlgebraic`: refuses on duplicate labels, then
  hides ONLY exact typed owned matches (`fmName == b<label>`,
  `fmBinding == lfiOwner`, `fmInfos == [localFunctionMethodInfo row]`;
  unknown/missing/duplicate/wrong-kind/wrong-owner/mismatched-Info
  refuses). Existing algebraic/private/lexical hiding plus legacy CAF
  validation run UNCHANGED on remaining public methods; all physical
  methods stay emitted. `assembleCollection` now passes
  `concatMap bodyAltLocalFunctionInfos (mrBodyAlts req)` first.
- `native-hs/plan-model/ModuleEnvelope.hs` — `runLibraryJoin` uses the
  same wrapper with the same first argument (import extended; old join
  still imported, behavior unchanged).
- `native-hs/plan-model/ModuleLocalFunctionCafCheck.hs` — NEW maintained
  synthetic check (no fixtures/IO/JVM): actual008-shape positive (1 public
  THUNK + 2 exact FUNCTIONs join to exactly the public CAF; legacy
  unfiltered view refuses; CAF count unchanged), eight targeted negatives
  (counterfeit arity, duplicate labels, foreign owner, THUNK kind at local
  label, declared row without method, mismatched banks, mismatched index,
  missing static cell), empty-rows equivalence control.

## Children (both done, <=2, no grandchildren)

- Java CAF/Info/Loader join + controls: NO GAP, no files changed. Java
  already excludes local functions from every CAF/resume-group join
  (`ModuleCodeWriter.java:629-637` validate-then-union into
  `nonPublicPositions`; `640-641` + `909-917` full-set discovery gate).
- Native regression child: wrote ONLY the new check file above; no other
  writes; no builds (forbidden to source agents).

## Evidence (honest: NOT run)

No GHC/javac/JVM/build/sandbox ran on this branch (Root-only by
exception-revoked order). Wrapper, wirings, native check file and Java
fixture fix verified by reading only: import-cycle free
(`ModuleLocalFunctionInfo` never imports Scaffold/Envelope/Request),
all names in scope, constructor arities checked against
`LinkMetadata.Identity` (7 fields), `LexicalCapture` (2),
`LocalFunctionCapture` (2), `AstIdent`/`Entity` (`BindingEntity`
present), `MethodInfo` (9), `FinishedMethod` (9),
`bodyAltLocalFunctionInfos` exported by `ModuleRequest`,
`joinCafRegistrations` statics-first order, legacy refusal path
re-traced for the synthetic triple. Root qualifies.

## Java fixture fix (this batch, production checks untouched)

- `LocalFunctionInfoContextCheck.method()` synthetic provenance now
  satisfies `FinishedModuleReplay.verify`: doc `"0".repeat(64)`,
  source `"1".repeat(64)` (same convention as
  `AlgebraicInfoContextCheck`), max_locals `1` -> `2`
  (receiver+fiber minimum; synthetic body uses no further slots).
  `checkHexHash`/`hexHash` production gates unchanged.
- Note: `ROOT-CHECKS.json` / `REQUEST-RESPONSE.md` were not reachable
  from this worktree (`find` over workspace and `/private/tmp` empty);
  the failure signature above is taken from the retained continuation
  order itself (testSameOwnerGroup doc_sha256 refusal). Root owns the
  external copies.

## REQUEST (Root next, in order; source window ends 19:22 KST)

1. Review the three files above; apply the proposed Make stanza below
   (Makefile is Root-owned; agent proposes only).
2. `make native-module-envelope-build` — rebuild FULL187-module producer
   with this coherent batch (single heavy job).
3. `make native-local-function-caf-check` (new) and
   `make native-local-function-plan-check` — focused native gates.
4. Rerun Root's admitted actual-emission (emission-3 procedure, full-guard
   source JSTG `ad081...` exact pinned) with rebuilt producer/Java; on
   success run class collector, installed 008, two-JAR, official harness
   as inputs permit. Do NOT rerun broad historical suites.
5. If any NEW real diagnostic appears after the CAF join, the agent owns
   the full chain (no per-edit done reports); Root returns diagnostics.

## Proposed Makefile stanza (Root applies)

```make
.PHONY: native-local-function-caf-check
.NOTPARALLEL: native-local-function-caf-check
native-local-function-caf-check: ## Check local-function CAF join hiding and refusals without rebuilding the envelope CLI
	@mkdir -p "$(BUILD_ROOT)/native-cli/local-function-caf-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleLocalFunctionCafCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/local-function-caf-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/local-function-caf-check"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/local-function-caf-check" +RTS -M384m -RTS
```



## REPORT b6a (author, 2026-10-30 ~20:40 KST) — production Loader PASS, lease RELEASED

Source: HEAD `1109a6096` (one-file delta `ModuleLexicalInfo.hs`: save scope
= syntactic frees union transitive physical captures of invoked known
callees; strict Loader kept). `git status`: only this file modified plus the
two untracked symlink discoveries (NOT committed). `tests/` diff empty;
pinned `cgrun008.stdout` (`12` LF) and JSTG `ad081...` unchanged; bad-195913B
fixture retained as negative evidence, untouched.

- BUILD b6a (exact guarded `build_argv`, N=`b6a` absent output):
  guard exit 0, wall ~100.1s, peak RSS ~572MB, 7 procs.
  `native-module-envelope-build` + `native-local-function-caf-check` both
  rebuilt; `ModuleLocalFunctionCafCheck: focused checks passed`.
  Log: `/private/tmp/jvm-ghc-muse-b6-build-b6a/stdout.log`.
- PROBE b6a (exact guarded `probe_argv`): guard exit 0.
  `native-emission exit 0`; `production-collector-Loader exit 0`:
  `PASS native local-function envelope: 11 methods, 2 local functions;
  production collector and Loader accepted 1 classes (no Haskell execution
  claim)`. First Loader acceptance of the b6 class (prior: Bad local
  variable type @613 slot 4). Log:
  `/private/tmp/jvm-ghc-muse-b6-probe-b6a/stdout.log`.
- New envelope: `/private/tmp/jvm-ghc-0029-admitted/shell-tmp/muse-b6-author-probe-b6a/envelope.json`
  SHA256 `58c31e7730c72e89b2f4b30d5bc8e87d80d49248805ae68bf87bbfd2b5c67de1`
  (class `hs/main/Main`). Producer `module-envelope` SHA256
  `09f0b7cf326a5c5c2d6c8e20ade2c70df39928c5acc128464bbda37473747465`.
  Bindings/result: same dir `bindings.json` (author_head `1109a6096`),
  `result.json`. Guard results:
  `/private/tmp/jvm-ghc-muse-b6-build-b6a/result.json`,
  `/private/tmp/jvm-ghc-muse-b6-probe-b6a/result.json`.

Checked (ran): BUILD b6a, PROBE b6a via exact outer-guard argv. UNRUN
(honest): install, fresh actual008 / copied-JAR acceptance, full gate —
Root-owned, not attempted.

## REQUEST (stale prior REQUEST superseded)

Heavy lease RELEASED now: author starts no further heavy job. Root owns
next: intake source `1109a6096`, refresh ONE installation, run actual
fresh008 / copied-JAR acceptance. No author regression child spawned (BUILD
first, PASS first attempt; Loader PASS closes the diagnostic loop — no
second blocker, no matrix).

## SCHEDULING OUTCOME (Muse, source-complete 2026-10-31 ~02:55 KST)

Implemented (this branch, uncommitted until next commit): the MVar-sequencing
spine family for the maintained scheduling example. No shared files touched.
No heavy job run (SOURCE ONLY while Root qualifies the ByteArray compiler).

New source (mine, reviewable):
- `native-hs/plan-model/ModuleSchedSeq.hs`: generic sequencing-spine
  analysis. Single-alternative case nests over external lifted calls,
  MVar enters (source-proven `GHC.Internal.MVar` tycon/con layouts),
  primops `newMVar#`/`takeMVar#`/`putMVar#`/`fork#` with exact
  arg/result contracts, one sat-let level (VOID-formal reentrant
  closures capturing only in-scope locals, `catch#` terminal), tail
  call / `MkSolo# ()` / `catch#`. All identities source-proven
  (externals, tycon/constructor tables, sibling bindings, scope); no
  stdout/binding/arity hardcodes. Fork actions must be spine sat
  binders. Refuses ticks, foreign ops, primcalls, multi-alternative
  cases, unproven callees/layouts.
- `native-hs/plan-model/ModuleRuntimeMVar.hs`: pure `FinishedOp`
  builders mirroring qualified Java `MVarFamily`/`ForkFamily` (block
  via `MVar.put`/`take` status return, `newMVar#` alloc, `fork#`
  spawn, bank-fed `Con$R1` field read), existing opcodes only, plus
  the exact 5-triple admission list as data.
- `native-hs/plan-model/ModuleRefCaseLower.hs` (retained-author edits):
  `caseShape` admits the spine last (established families keep
  priority); `caseResumeLayout` delegates layout (one triple per site,
  depth-first); `caseGlobalRefs` gains primop-operand and sat-closure
  traversal (safe: admitted old bodies contain neither);
  `lowerRefCaseMethods` gains a scheduling branch emitting entry plus
  one resume per site through the same banks/placement/discipline,
  reusing `callCode`/`loadVar`/Apply staging; constructor-typed
  actuals (`True`/`()`) resolve via lifted static declarations. Sat
  lets, `fork#`, `catch#` refuse with precise staged messages (need
  the Pap-capture vehicle plus the exception-family handler frame).
- `native-hs/plan-model/ModuleSchedSeqCheck.hs`: synthetic miniature
  (5-site `child1` shape: layout `[(1,2,0),(1,1,0),(0,1,0),(0,0,0),(0,0,0)]`,
  refs, tail, 8 refusals incl. unknown-primop/tag-drift/undeclared-call,
  exact builder op sequences, exact 5-triple proposal) plus captured
  JSTG assertions (`child1` 5 sites + same layout, `main1` 8 parent
  sites + sat let + tail call, wrappers outside the family).

Verified (source-only means available): bracket balance on all four
files; refusal-message and layout arithmetic by construction. NOT run
(any GHC/JVM/Nix job needs Root's lease): no compile, no check binary,
no JAR. No new goals/approvals/universal proofs; passed evidence
reused unchanged.

GENUINE CONFLICT (returned, not worked around): the retained
`child1` spine needs 2 live REFs across its first suspension, but
shared `FinishedMethod.checkSavedRefPopWindows` admits exactly one
saved REF per resume (payload pop window). The frame-discipline
window is N-agnostic, so the fix is a faithful generalization of the
one window (repeat the exact per-payload pop/store/`r[0]`-publish
shape N times in order), NOT a weakening. Root review required; I did
not touch the shared file.

REQUEST (exact, one coherent patch set for Root):
1. Grant the exclusive bounded lease for ONE focused check after
   intake: add Makefile stanza `native-sched-seq-check` mirroring
   `native-local-function-caf-check` (ghc `--make -Wall -Werror`
   on `ModuleSchedSeqCheck.hs`, then run with no args plus once with
   the admitted scheduling capture
   `/private/tmp/jvm-ghc-0029-admitted/shell-tmp/production-scheduling-frontend-capture-1/jstg/Main.jstg.json`).
2. Review the shared-wiring proposal for the sat-free slice: admit
   `MVar.<init>/put/take` + `Con$R1` checkcast/getfield (mirroring
   the `Con$R2` bank-fed window), `MVar` receiver-cast carve-out,
   `MVar` allocation window in `checkPrivateThunkWindows`, and the
   N-saved-REF generalization above. sat/`fork#`/`catch#` stay staged
   for the Pap-capture + exception-family slices.
3. Parked-input (`waitRead#`/`threadStatus#`/`yield#` + foreign
   `c_write`/`c_belch` + recursive poll loop with `==#` back-edge)
   is analyzed as the NEXT spine, not yet implemented: it needs the
   same windows plus foreign-op and loop-resume policy — I propose it
   as the follow-up slice once this one lands, reusing
   `ModuleSchedSeq` infrastructure.

Parked-input and EOF-only notes: frozen
`tests/e2e/test_packaged_stdin_wakeup.py`
(SHA1 `a56a5244...`) untouched; stronger wakeup test and scheduling
test need no changes (they bind the JAR behavior this slice stages
toward). No push. No owner collision: one writer (Muse), no child.

Follow-up (Muse, 03:25-03:30KST, clean context): retained-author
corrections, no new scope. (1) Resume descriptor now mirrors the
established REF resume contract exactly (`incoming 0 incoming
(crSavedW r) (crSavedR r)` instead of recomputing from the walked
site; values equal by the validated alt/layout agreement). (2) The
emitted-resume regression had an off-by-one: enter resumes are b2
(site 1) and b4 (site 3), not b3/b5 (b3/b5 serve the VOID putMVar#
sites and bind nothing); assertions renamed, slot comment corrected
(void=4, s2a=11). Hand-simulated all synthetic assertions against
the implementation (site saved-sets, layout, bind/pop order,
no-republish prefix). (3) The 03:15 leased-check slot lapsed while
Root's batch held the lease, so `native-sched-seq-check` is NOT yet
run: next step, when the lease is free, is
/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3.12 /private/tmp/jvm-ghc-apply-batch-supervise.py ABS_UNIQUE_OUT normal /bin/sh -c 'cd YOURWT && exec /usr/bin/make -j1 native-sched-seq-check PINNED_GHC=/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14/bin/ghc'
with YOURWT this worktree path. No push. One writer, no child.

Strict check PASS (Muse, leased slot): `native-sched-seq-check`
exit 0 on `yvg3dxx4` GHC — synthetic suite (5-site miniature, 13
refusals, MVar/fork builders, bank-first multi-save emission
regression, sat formal/ordinal regressions) plus the production
scheduling capture (`child1` 5 sites/layout/refs/TailCon, `main1`
8 parent sites with nested sats, `fork#`, `takeMVar#`, bare-`catch#`
terminal, wrappers outside the family). Fixes since 819f4aef3:
slash escapes, spineArgs/spineBody rename, external triple, catch
4th field, tailV renames, missing when/zip4/head-totality, hoisted
Apply descriptors, putBody signature, dot-typo descriptor, MVar
tag-drift isolation, Solo# row-removal test, source-proven VOID sat
formals at any ordinal with renamed/ordinal-free refusals,
UnboxedLayout Solo#/(##) + Unit# tycon matching the pinned
frontend, sat-let terminal continuations (walkCont). Makefile
`SCHEDULING_JSTG ?=` parameterized (no /private/tmp in target).
Committed 762609365. No push. Next: sat/fork/catch emission slice
(Pap-capture + exception-handler vehicles are shared-owned; exact
request to follow) then parked-input analysis.

Shared-wiring request (Muse, post strict PASS 762609365; for Root
integration; no shared paths written here):
R1 N-savedREF pop protocol (FinishedMethod/JavaReplay, Root-owned):
established per-pop `storeRef 0` republish overwrites the incoming
`f.r[0]` whenever saved refs exist, so it cannot generalize by
repeating. Proposed protocol, already emitted by
`lowerSchedSpineMethods`: bind the incoming result FIRST from
`f.r[0]` into its slot(s); then pop each saved ref as exactly
`[FLoadRef 1, popR, FStoreRef s]` in reverse-save order with NO
`storeRef 0` republish. Requested validator change: generalize the
saved-REF pop window from exactly-one to N>=0 pops of that exact
shape, plus zero `FArrayStore` to bank 0 inside the resume restore
prefix (discard + result binds + pops + enter-alias). Stack/CAF/
Loader contracts unchanged; failure branch and refusal controls
unchanged.
R2 MVar/fork/Con$R1 windows: DEFERRED to the MVar writer outcome on
its separate tree (no duplicate proposal from here). My emission
uses only the `proposedAdmissions` triples in
`ModuleRuntimeMVar.hs`; unblocks when their admissions land.
R3 Sat Pap vehicle: `Pap.ofFunction(Info)Pap` is established
(Codegen emits it; `Pap.java:110` requires FUNCTION Info, arity>=1).
Request: scaffold Info-table entries for sat action closures
(reentrant, one VOID formal, FUNCTION kind, formalArity 1,
placement after the parent method infos) plus admission of the
`Pap.ofFunction` triple for sat actions. My `fork#` emission then
is `schedLoad action` + existing `forkOps` builder; sat sites stay
staged until this lands.
R4 catch# vehicle: `CatchFrame.push(Fiber,Info,int)Z`
(`CatchFrame.java:50`) exists in RTS; no plan-model emitter exists
yet. Request: admission of the push triple for `TailCatch`
emission, plus the mask-operand contract decision (Root: which
`savedMask` the compiler passes — current `f.mask` or a pinned
constant) and handler-Info resolution through the existing external
statics. `TailCatch` stays staged until this lands.
Parked input is next in my files (analysis only, no shared
dependency): `waitRead#`/`threadStatus#`/`yield#` + foreign
`c_write`/`c_belch` + recursive `==#` loop needs cycle-aware
analysis beyond linear `walkSites`; survey then new module.

Children delivered (Muse parent): sat-capture helper
(`ModuleSchedSat.hs` 148 lines: SatCapture plan, word/ref lane
resolution by full-ident lookup with ambiguity/VOID refusals,
private FUNCTION info descriptor, staged Pap construction with
exact FNewWordArray/FNewRefArray/FNewByteArray proposal) and
catch-frame helper (`ModuleSchedCatch.hs` 124 lines: pushCompiled
sequence mirroring emitCatch with current-mask getfield,
fixed pop body, applyVoid enter) plus focused checks (88 + 167
lines). Files copied into native-hs/plan-model, Makefile gains
`native-sched-sat-check` + `native-sched-catch-check` (additive).
Parent MVar transfer-contract corrections + WHNF-enter redesign +
lazy regression implemented in owned files. All held uncommitted
for compile at the next granted heavy slot; no child heavy ran.
