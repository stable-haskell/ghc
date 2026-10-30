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
