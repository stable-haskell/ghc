# SPDX-License-Identifier: Apache-2.0
# Goal 0002 slice-2: dump the frozen corpus at -O0 and count class needles
# through patches/ghc/sentinel/observe.py (no second comparison tool).

.DEFAULT_GOAL := help

ROOT       := $(abspath ../../..)
CORPUS     := $(ROOT)/oracle/0002/corpus
OBSERVE_PY := $(ROOT)/patches/ghc/sentinel/observe.py
# The patched overlay compiler. A missing one is a hard failure, never a
# silent fallback to the oracle: that would regenerate the wrong phase.
OVERLAY_GHC ?= $(ROOT)/.worktrees/0002-overlay/.cache/ghc-overlay/src/_build/dist/bin/ghc
ORACLE_GHC ?= /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
PYTHON     ?= python3
OBSERVE    := $(PYTHON) $(OBSERVE_PY)
IDENTITY   := $(PYTHON) $(ROOT)/patches/ghc/identity/identity.py
BOUNDARY   := $(PYTHON) $(ROOT)/patches/ghc/identity/boundary.py
REFUSE     := $(PYTHON) $(ROOT)/patches/ghc/adapter/refuse.py
BUNDLE     := $(PYTHON) $(ROOT)/patches/ghc/adapter/bundle.py
# 2026-09-06 eighth AC10 review, finding 3. EMIT was hardcoded to the
# COMMITTED path and not derived from OUT, so `make check OUT=<scratch>` still
# rewrote seven git-tracked files -- refuse.py classify --emit does mkdir,
# write_text and unlink there. Redirecting OUT was believed to make the corpus
# targets safe to run; it did not. EMIT now follows OUT, keeping the canonical
# location only for the default build.
EMIT       ?= $(if $(filter observed,$(OUT)),$(ROOT)/patches/ghc/adapter/emit,$(OUT)/emit)
# 2026-09-06 periodic review. This was `:=`, which IGNORES the environment,
# while EMIT below is `?=`, which honours it. So `OUT=/tmp/x make refuse`
# redirected EMIT but not OUT and rewrote the 108 tracked files under
# observed/, while `make refuse OUT=/tmp/x` worked. An operator who exported
# OUT believing they had redirected the run was not warned. Both honour the
# environment now.
OUT        ?= observed
BUILD      := build
# 2026-09-06 tenth AC10 review, finding 3. -v0 is defensive, not cosmetic.
# observe.stg_body refuses any non-whitespace before the banner, and while the
# round-9 sidecar moved stderr out of the dump, `--make` writes
# "[1 of 1] Compiling ..." and -ddump-timings writes timing lines to STDOUT,
# ahead of it. Verified: --make gives "FAIL-CLOSED: 54 bytes before the
# 'GHC-JVM-ADAPTER-STG:' banner", and -v0 clears it. These rules use -c, which
# is already quiet, so nothing committed changes -- this stops anyone
# regenerating with --make from meeting a failure with no hint of its cause.
GHC_FLAGS  := -O0 -c -fforce-recomp -dsuppress-uniques -v0

.PHONY: help verify-oracle verify-overlay dumps counts compare-c5 selftest-count identity identity-complete identity-empty identity-collide identity-dangle boundary boundary-empty refuse refuse-c7 refuse-six refuse-empty refuse-unknown cmm-check cmm-empty bundle bundle-disabled bundle-empty check clean

help: ## Show this help
	@awk 'BEGIN {FS = ":.*## "; printf "Goal 0002 corpus STG needles:\n"} /^[a-zA-Z0-9_.-]+:.*## / {printf "  %-16s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

verify-oracle: ## Confirm the Goal 0020 oracle binary hash
	$(OBSERVE) --verify-oracle $(ORACLE_GHC)

ifeq ($(strip $(OUT)),)
$(error OUT is empty; refuse.py --emit would write to /emit and unlink there)
endif
ifeq ($(strip $(BUILD)),)
$(error BUILD is empty)
endif

$(OUT) $(BUILD):
	mkdir -p $@

$(BUILD)/%.hi $(BUILD)/%.o: $(CORPUS)/%.hs | $(BUILD) verify-oracle
	$(ORACLE_GHC) $(GHC_FLAGS) -i$(BUILD) -i$(CORPUS) -odir $(BUILD) -hidir $(BUILD) $< \
	  > $(BUILD)/$*.compile 2>&1; \
	R=$$?; echo $$R > $(BUILD)/$*.compile.exit; exit $$R

# Compile order: C6Xmod needs C1Prim and C2Data interfaces.
$(BUILD)/C6Xmod.hi: $(BUILD)/C1Prim.hi $(BUILD)/C2Data.hi

# 2026-09-06 sixth AC10 review, finding 2. This rule used to build %-stg.txt
# with $(ORACLE_GHC) -ddump-stg-from-core, i.e. PRE-unarise, while the pipeline
# reads POST-unarise. `make dumps` therefore silently reverted the re-base and
# destroyed the committed AC4/AC6/AC8 evidence, recoverable only by git
# checkout. Worse, the procedure that PRODUCED that evidence existed nowhere in
# the tree. Both phases now have a rule.
$(OUT)/%-stg.txt: $(CORPUS)/%.hs | $(OUT) $(BUILD) verify-overlay
	@# 2026-09-06 ninth review, finding 3. stderr was merged into the dump,
	@# but the dump is on stdout. An ordinary default-on warning
	@# (-Woverlapping-patterns needs no -Wall) therefore prefixed the file and
	@# made observe.stg_body FAIL-CLOSED in refuse, bundle and identity alike.
	@# Diagnostics go to a sidecar; stg_body stays strict.
	$(OVERLAY_GHC) $(GHC_FLAGS) -ddump-adapter-stg \
	  -i$(BUILD) -i$(CORPUS) -odir $(BUILD) -hidir $(BUILD) $< \
	  > $@ 2> $@.diag; \
	R=$$?; echo $$R > $(OUT)/$*.stg.exit; exit $$R

# Pre-unarise, kept because AC8 compares BOTH phases.
$(OUT)/%-stg-initial.txt: $(CORPUS)/%.hs | $(OUT) $(BUILD) verify-oracle
	$(ORACLE_GHC) $(GHC_FLAGS) -ddump-stg-from-core \
	  -i$(BUILD) -i$(CORPUS) -odir $(BUILD) -hidir $(BUILD) $< \
	  > $@ 2> $@.diag; \
	R=$$?; echo $$R > $(OUT)/$*.stg-initial.exit; exit $$R

$(OUT)/C5Unar-post.txt: $(CORPUS)/C5Unar.hs | $(OUT) $(BUILD) verify-oracle
	$(ORACLE_GHC) $(GHC_FLAGS) -ddump-stg-unarised \
	  -i$(BUILD) -i$(CORPUS) -odir $(BUILD) -hidir $(BUILD) $< \
	  > $@ 2>&1; \
	R=$$?; echo $$R > $(OUT)/C5Unar.post.exit; exit $$R

$(OUT)/C3Clos-final.txt: $(CORPUS)/C3Clos.hs | $(OUT) $(BUILD) verify-oracle
	$(ORACLE_GHC) $(GHC_FLAGS) -ddump-stg-final \
	  -i$(BUILD) -i$(CORPUS) -odir $(BUILD) -hidir $(BUILD) $< \
	  > $@ 2>&1; \
	R=$$?; echo $$R > $(OUT)/C3Clos.final.exit; exit $$R

# Both phases are listed. The *-stg-initial.txt files were reachable only by
# naming them explicitly, so `make dumps` would not have regenerated the
# pre-unarise half -- and AC8's committed-artifact arm compares exactly that
# half against the post-unarise dumps.
dumps: $(OUT)/C1Prim-stg.txt $(OUT)/C2Data-stg.txt $(OUT)/C3Clos-stg.txt \
	$(OUT)/C4Rec-stg.txt $(OUT)/C5Unar-stg.txt $(OUT)/C6Xmod-stg.txt \
	$(OUT)/C7Reject-stg.txt $(OUT)/C5Unar-post.txt $(OUT)/C3Clos-final.txt \
	$(OUT)/C1Prim-stg-initial.txt $(OUT)/C2Data-stg-initial.txt \
	$(OUT)/C3Clos-stg-initial.txt $(OUT)/C4Rec-stg-initial.txt \
	$(OUT)/C5Unar-stg-initial.txt $(OUT)/C6Xmod-stg-initial.txt \
	$(OUT)/C7Reject-stg-initial.txt ## STG dumps at -O0, both phases

# $(OUT)/C6Xmod-stg.txt must compile after C1/C2 objects exist.
$(OUT)/C6Xmod-stg.txt: $(BUILD)/C1Prim.hi $(BUILD)/C2Data.hi

verify-overlay: ## The overlay compiler must exist; no silent fallback
	@test -x "$(OVERLAY_GHC)" || { \
	  echo "MISSING OVERLAY COMPILER: $(OVERLAY_GHC)" >&2; \
	  echo "  %-stg.txt is POST-unarise and needs the patched compiler." >&2; \
	  echo "  Regenerating with the oracle would silently revert the phase." >&2; \
	  exit 2; }

counts: dumps ## Count one-or-more class needles via observe.py
	$(OBSERVE) --count $(OUT)/C1Prim-stg.txt --header "GHC-JVM-ADAPTER-STG:" \
	  --needle 'INTSHARP=GHC.Internal.Prim.Int#' \
	  --needle 'DOUBLESHARP=GHC.Internal.Prim.Double#' \
	  --needle 'BOXED_INT=GHC.Internal.Types.Int' \
	  --needle 'BOXED_DOUBLE=GHC.Internal.Types.Double' \
	  > $(OUT)/C1Prim.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C1Prim.counts.exit; exit $$R
	$(OBSERVE) --count $(OUT)/C2Data-stg.txt --header "GHC-JVM-ADAPTER-STG:" \
	  --needle 'NIL=C2Data.Nil' \
	  --needle 'ONE=C2Data.One' \
	  --needle 'CONS=C2Data.Cons' \
	  --needle 'STRICT_ONE=Str=<SL>' \
	  --needle 'LAZY_CONS=Str=<L><L>' \
	  > $(OUT)/C2Data.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C2Data.counts.exit; exit $$R
	$(OBSERVE) --count $(OUT)/C3Clos-final.txt --header "Final STG:" \
	  --needle 'RET_LAM={x, y} \r [z]' \
	  --needle 'UNSAT=\r [f a b] f a b' \
	  > $(OUT)/C3Clos.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C3Clos.counts.exit; exit $$R
	@# Control: a needle that is absent must FAIL the count check.
	@#
	@# 2026-09-06 eighth AC10 review, finding 4. This asserted `test $$R = 2`
	@# and nothing else, so it passed on exit 2 from ANY cause -- a missing
	@# header, an empty file, unrelated text. It was green for a while purely
	@# because the header was wrong. An exit code alone cannot say WHY a
	@# control fired, which is the same defect as a control that fires without
	@# measuring. The recorded diagnostic must name the needle.
	$(OBSERVE) --count $(OUT)/C3Clos-stg.txt --header "GHC-JVM-ADAPTER-STG:" \
	  --needle 'BOGUS_ETA=C3Clos.capture usePap_sat usePap_sat eta' \
	  > $(OUT)/C3Clos-bogus.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C3Clos-bogus.counts.exit; \
	test $$R = 2
	@grep -q "FAIL-CLOSED: BOGUS_ETA" $(OUT)/C3Clos-bogus.counts || { \
	  echo "CONTROL FIRED FOR THE WRONG REASON: exit 2 but no BOGUS_ETA" >&2; \
	  echo "  (a missing header or unrelated text also exits 2)" >&2; \
	  exit 2; }
	@grep -q "header=.*present=True" $(OUT)/C3Clos-bogus.counts || { \
	  echo "CONTROL FIRED FOR THE WRONG REASON: header not present" >&2; \
	  exit 2; }
	$(OBSERVE) --count $(OUT)/C4Rec-stg.txt --header "GHC-JVM-ADAPTER-STG:" \
	  --needle 'SELF_REC=C4Rec.fac fac_sat' \
	  --needle 'MUTUAL_EVEN=even parity_sat' \
	  --needle 'MUTUAL_ODD=odd parity_sat' \
	  --needle 'KNOT=:! [ones1 C4Rec.ones]' \
	  > $(OUT)/C4Rec.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C4Rec.counts.exit; exit $$R
	@# 2026-09-06 seventh review, finding 3. These three needles are
	@# unarise-SENSITIVE: they are absent from the exported dump BY
	@# CONSTRUCTION -- that absence is the AC8 property. Counting them in the
	@# post-unarise dump asserted min=1 on something guaranteed to be 0, so
	@# the target could never pass. They belong on the pre-unarise phase.
	$(OBSERVE) --count $(OUT)/C5Unar-stg-initial.txt --header "Initial STG:" \
	  --needle 'SUM_CON_LEFT=(# _| #)' \
	  --needle 'SUM_CON_RIGHT=(# |_ #)' \
	  --needle 'TUPLE_PAT=(#,#) a' \
	  > $(OUT)/C5Unar.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C5Unar.counts.exit; exit $$R
	$(OBSERVE) --count $(OUT)/C6Xmod-stg.txt --header "GHC-JVM-ADAPTER-STG:" \
	  --needle 'IMP_C1=C1Prim.addPrim' \
	  --needle 'IMP_C2=C2Data.size' \
	  --needle 'IMP_T=C2Data.T' \
	  > $(OUT)/C6Xmod.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C6Xmod.counts.exit; exit $$R
	$(OBSERVE) --count $(OUT)/C7Reject-stg.txt --header "GHC-JVM-ADAPTER-STG:" \
	  --needle 'UNPACK=unpackClosure#' \
	  > $(OUT)/C7Reject.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C7Reject.counts.exit; exit $$R

# 2026-09-06. After the re-base, C5Unar-stg.txt IS post-unarise, so comparing
# it against the oracle's -ddump-stg-unarised dump was post-vs-post and no
# needle could differ. The comparison that carries meaning is the one AC8
# makes: the pre-unarise dump against what the hook exports.
compare-c5: dumps ## C5Unar pre-unarise vs exported adapter STG must differ
	$(OBSERVE) --compare $(OUT)/C5Unar-stg-initial.txt $(OUT)/C5Unar-stg.txt \
	  --witness C5Unar.swapTup \
	  --pre-header "Initial STG:" --post-header "GHC-JVM-ADAPTER-STG:" \
	  > $(OUT)/C5Unar.compare 2>&1; \
	R=$$?; echo $$R > $(OUT)/C5Unar.compare.exit; exit $$R

selftest-count: | $(OUT) ## Count-mode negative controls must fire
	$(OBSERVE) --selftest-count > $(OUT)/selftest-count.txt 2>&1; \
	R=$$?; echo $$R > $(OUT)/selftest-count.exit; exit $$R

identity: dumps ## Canonical module.occ identity set from dumps + export lists
	$(IDENTITY) extract --corpus $(CORPUS) --dumps $(OUT) --out $(OUT)/identity.txt \
	  > $(OUT)/identity.extract 2>&1; \
	R=$$?; echo $$R > $(OUT)/identity.extract.exit; exit $$R

identity-complete: dumps ## C6Xmod refs must resolve to exports
	$(IDENTITY) complete --corpus $(CORPUS) --dumps $(OUT) \
	  > $(OUT)/identity.complete 2>&1; \
	R=$$?; echo $$R > $(OUT)/identity.complete.exit; exit $$R

identity-dangle: dumps ## Injected dangling ref must be a named error
	$(IDENTITY) complete --corpus $(CORPUS) --dumps $(OUT) --dangle C1Prim.nope \
	  > $(OUT)/identity.dangle 2>&1; \
	R=$$?; echo $$R > $(OUT)/identity.dangle.exit; \
	test $$R = 2

identity-collide: dumps ## Duplicate C2Data.size must be a named COLLISION
	$(IDENTITY) collide --corpus $(CORPUS) --dumps $(OUT) --ident C2Data.size \
	  > $(OUT)/identity.collide 2>&1; \
	R=$$?; echo $$R > $(OUT)/identity.collide.exit; \
	test $$R = 2

identity-empty: | $(OUT) ## Empty dump dir must not pass
	$(IDENTITY) empty --corpus $(CORPUS) --dumps $(OUT)/empty-dumps \
	  > $(OUT)/identity.empty 2>&1; \
	R=$$?; echo $$R > $(OUT)/identity.empty.exit; \
	test $$R = 2

boundary: | $(OUT) ## GHC-internal imports forbidden under backend/
	$(BOUNDARY) --repo $(ROOT) --print-paths > $(OUT)/boundary.paths 2>&1; \
	R=$$?; echo $$R > $(OUT)/boundary.paths.exit; exit $$R
	$(BOUNDARY) --repo $(ROOT) \
	  > $(OUT)/boundary.check 2>&1; \
	R=$$?; echo $$R > $(OUT)/boundary.check.exit; exit $$R

boundary-empty: | $(OUT) ## Empty deny-root must be non-zero
	$(BOUNDARY) --repo $(ROOT) --deny $(OUT)/empty-backend \
	  > $(OUT)/boundary.empty 2>&1; \
	R=$$?; echo $$R > $(OUT)/boundary.empty.exit; \
	test $$R = 2

refuse-c7: dumps ## C7Reject must be refused with location + unpackClosure#
	$(REFUSE) classify --corpus $(CORPUS) --dumps $(OUT) --module C7Reject \
	  > $(OUT)/refuse-c7.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/refuse-c7.exit; \
	test $$R = 2

refuse-six: dumps ## The other six modules must be accepted
	$(REFUSE) classify --corpus $(CORPUS) --dumps $(OUT) --module C1Prim \
	  > $(OUT)/accept-C1Prim.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/accept-C1Prim.exit; exit $$R
	$(REFUSE) classify --corpus $(CORPUS) --dumps $(OUT) --module C2Data \
	  > $(OUT)/accept-C2Data.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/accept-C2Data.exit; exit $$R
	$(REFUSE) classify --corpus $(CORPUS) --dumps $(OUT) --module C3Clos \
	  > $(OUT)/accept-C3Clos.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/accept-C3Clos.exit; exit $$R
	$(REFUSE) classify --corpus $(CORPUS) --dumps $(OUT) --module C4Rec \
	  > $(OUT)/accept-C4Rec.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/accept-C4Rec.exit; exit $$R
	$(REFUSE) classify --corpus $(CORPUS) --dumps $(OUT) --module C5Unar \
	  > $(OUT)/accept-C5Unar.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/accept-C5Unar.exit; exit $$R
	$(REFUSE) classify --corpus $(CORPUS) --dumps $(OUT) --module C6Xmod \
	  > $(OUT)/accept-C6Xmod.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/accept-C6Xmod.exit; exit $$R

refuse: dumps ## Six accepted, C7 refused; write emit for AC3
	$(REFUSE) classify --corpus $(CORPUS) --dumps $(OUT) --emit $(EMIT) \
	  > $(OUT)/refuse-corpus.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/refuse-corpus.exit; exit $$R

refuse-empty: | $(OUT) ## Empty dump dir must be non-zero
	$(REFUSE) empty --corpus $(CORPUS) --dumps $(OUT)/empty-dumps \
	  > $(OUT)/refuse-empty.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/refuse-empty.exit; \
	test $$R = 2

refuse-unknown: | $(OUT) ## Unclassified primop is refused, not unpackClosure#
	$(REFUSE) unknown --dump $(ROOT)/patches/ghc/adapter/fixtures/unknown-stg.txt \
	  > $(OUT)/refuse-unknown.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/refuse-unknown.exit; \
	test $$R = 2

cmm-check: refuse ## Adapter emit contains no Cmm-level tokens
	$(BOUNDARY) --repo $(ROOT) --cmm-root $(EMIT) \
	  > $(OUT)/cmm-check.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/cmm-check.exit; exit $$R

bundle: dumps ## Canonical adapter bundle; membership before hash
	$(BUNDLE) build --corpus $(CORPUS) --dumps $(OUT) --out $(OUT)/bundle.txt \
	  > $(OUT)/bundle.build 2>&1; \
	R=$$?; echo $$R > $(OUT)/bundle.build.exit; exit $$R

bundle-disabled: | $(OUT) ## Exporter off: no bundle file
	$(BUNDLE) build --corpus $(CORPUS) --dumps $(OUT) --out $(OUT)/bundle-disabled.txt --disabled \
	  > $(OUT)/bundle.disabled 2>&1; \
	R=$$?; echo $$R > $(OUT)/bundle.disabled.exit; exit $$R
	test ! -f $(OUT)/bundle-disabled.txt

bundle-empty: | $(OUT) ## Empty dumps must not yield a bundle
	$(BUNDLE) empty --corpus $(CORPUS) --dumps $(OUT)/empty-dumps \
	  > $(OUT)/bundle.empty 2>&1; \
	R=$$?; echo $$R > $(OUT)/bundle.empty.exit; \
	test $$R = 2

cmm-empty: | $(OUT) ## Missing emit root must be non-zero
	$(BOUNDARY) --repo $(ROOT) --cmm-root patches/ghc/adapter/missing-emit \
	  > $(OUT)/cmm-empty.log 2>&1; \
	R=$$?; echo $$R > $(OUT)/cmm-empty.exit; \
	test $$R = 2

check: verify-oracle selftest-count counts compare-c5 identity identity-complete identity-dangle identity-collide identity-empty boundary boundary-empty refuse-c7 refuse-six refuse refuse-empty refuse-unknown cmm-check cmm-empty bundle bundle-disabled bundle-empty ## Needles + identity + refuse + Cmm + bundle
	@echo "corpus: needles, identity, C7 refuse, six accept, Cmm check, bundle"

clean: ## Remove dumps and compiler products
	@# 2026-09-06 periodic review. This deleted TRACKED files: 106 of them
	@# under these paths. `make clean` reads as a safe local operation and is
	@# the sort of thing run without thinking; recovering needed `git checkout`
	@# and nobody was told. Tracked paths are now refused unless FORCE=1.
	@tracked=$$(git ls-files $(OUT) $(BUILD) 2>/dev/null | wc -l | tr -d " "); \
	if [ "$$tracked" != "0" ] && [ "$(FORCE)" != "1" ]; then \
	  echo "REFUSING: $$tracked tracked files under $(OUT) $(BUILD)" >&2; \
	  echo "  these are committed evidence, not build output" >&2; \
	  echo "  re-run with FORCE=1 if you really mean it" >&2; \
	  exit 2; \
	fi
	rm -rf $(OUT) $(BUILD)
