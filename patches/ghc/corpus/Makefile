# SPDX-License-Identifier: Apache-2.0
# Goal 0002 slice-2: dump the frozen corpus at -O0 and count class needles
# through patches/ghc/sentinel/observe.py (no second comparison tool).

.DEFAULT_GOAL := help

ROOT       := $(abspath ../../..)
CORPUS     := $(ROOT)/oracle/0002/corpus
OBSERVE_PY := $(ROOT)/patches/ghc/sentinel/observe.py
ORACLE_GHC ?= /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
PYTHON     ?= python3
OBSERVE    := $(PYTHON) $(OBSERVE_PY)
IDENTITY   := $(PYTHON) $(ROOT)/patches/ghc/identity/identity.py
BOUNDARY   := $(PYTHON) $(ROOT)/patches/ghc/identity/boundary.py
OUT        := observed
BUILD      := build
GHC_FLAGS  := -O0 -c -fforce-recomp -dsuppress-uniques

.PHONY: help verify-oracle dumps counts compare-c5 selftest-count identity identity-complete identity-empty identity-collide identity-dangle boundary boundary-empty check clean

help: ## Show this help
	@awk 'BEGIN {FS = ":.*## "; printf "Goal 0002 corpus STG needles:\n"} /^[a-zA-Z0-9_.-]+:.*## / {printf "  %-16s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

verify-oracle: ## Confirm the Goal 0020 oracle binary hash
	$(OBSERVE) --verify-oracle $(ORACLE_GHC)

$(OUT) $(BUILD):
	mkdir -p $@

$(BUILD)/%.hi $(BUILD)/%.o: $(CORPUS)/%.hs | $(BUILD) verify-oracle
	$(ORACLE_GHC) $(GHC_FLAGS) -i$(BUILD) -i$(CORPUS) -odir $(BUILD) -hidir $(BUILD) $< \
	  > $(BUILD)/$*.compile 2>&1; \
	R=$$?; echo $$R > $(BUILD)/$*.compile.exit; exit $$R

# Compile order: C6Xmod needs C1Prim and C2Data interfaces.
$(BUILD)/C6Xmod.hi: $(BUILD)/C1Prim.hi $(BUILD)/C2Data.hi

$(OUT)/%-stg.txt: $(CORPUS)/%.hs | $(OUT) $(BUILD) verify-oracle
	$(ORACLE_GHC) $(GHC_FLAGS) -ddump-stg-from-core \
	  -i$(BUILD) -i$(CORPUS) -odir $(BUILD) -hidir $(BUILD) $< \
	  > $@ 2>&1; \
	R=$$?; echo $$R > $(OUT)/$*.stg.exit; exit $$R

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

dumps: $(OUT)/C1Prim-stg.txt $(OUT)/C2Data-stg.txt $(OUT)/C3Clos-stg.txt \
	$(OUT)/C4Rec-stg.txt $(OUT)/C5Unar-stg.txt $(OUT)/C6Xmod-stg.txt \
	$(OUT)/C7Reject-stg.txt $(OUT)/C5Unar-post.txt $(OUT)/C3Clos-final.txt ## STG dumps at -O0

# $(OUT)/C6Xmod-stg.txt must compile after C1/C2 objects exist.
$(OUT)/C6Xmod-stg.txt: $(BUILD)/C1Prim.hi $(BUILD)/C2Data.hi

counts: dumps ## Count one-or-more class needles via observe.py
	$(OBSERVE) --count $(OUT)/C1Prim-stg.txt --header "Initial STG:" \
	  --needle 'INTSHARP=GHC.Internal.Prim.Int#' \
	  --needle 'DOUBLESHARP=GHC.Internal.Prim.Double#' \
	  --needle 'BOXED_INT=GHC.Internal.Types.Int' \
	  --needle 'BOXED_DOUBLE=GHC.Internal.Types.Double' \
	  > $(OUT)/C1Prim.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C1Prim.counts.exit; exit $$R
	$(OBSERVE) --count $(OUT)/C2Data-stg.txt --header "Initial STG:" \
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
	# Control: the saturated eta-wrapper rejected by review is absent.
	$(OBSERVE) --count $(OUT)/C3Clos-stg.txt --header "Initial STG:" \
	  --needle 'BOGUS_ETA=C3Clos.capture usePap_sat usePap_sat eta' \
	  > $(OUT)/C3Clos-bogus.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C3Clos-bogus.counts.exit; \
	test $$R = 2
	$(OBSERVE) --count $(OUT)/C4Rec-stg.txt --header "Initial STG:" \
	  --needle 'SELF_REC=C4Rec.fac fac_sat' \
	  --needle 'MUTUAL_EVEN=even parity_sat' \
	  --needle 'MUTUAL_ODD=odd parity_sat' \
	  --needle 'KNOT=:! [ones1 C4Rec.ones]' \
	  > $(OUT)/C4Rec.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C4Rec.counts.exit; exit $$R
	$(OBSERVE) --count $(OUT)/C5Unar-stg.txt --header "Initial STG:" \
	  --needle 'SUM_CON_LEFT=(# _| #)' \
	  --needle 'SUM_CON_RIGHT=(# |_ #)' \
	  --needle 'TUPLE_PAT=(#,#) a' \
	  > $(OUT)/C5Unar.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C5Unar.counts.exit; exit $$R
	$(OBSERVE) --count $(OUT)/C6Xmod-stg.txt --header "Initial STG:" \
	  --needle 'IMP_C1=C1Prim.addPrim' \
	  --needle 'IMP_C2=C2Data.size' \
	  --needle 'IMP_T=C2Data.T' \
	  > $(OUT)/C6Xmod.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C6Xmod.counts.exit; exit $$R
	$(OBSERVE) --count $(OUT)/C7Reject-stg.txt --header "Initial STG:" \
	  --needle 'UNPACK=unpackClosure#' \
	  > $(OUT)/C7Reject.counts 2>&1; \
	R=$$?; echo $$R > $(OUT)/C7Reject.counts.exit; exit $$R

compare-c5: dumps ## C5Unar pre/post unarise must differ (sentinel needles)
	$(OBSERVE) --compare $(OUT)/C5Unar-stg.txt $(OUT)/C5Unar-post.txt \
	  --pre-header "Initial STG:" --post-header "Unarised STG:" \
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

check: verify-oracle selftest-count counts compare-c5 identity identity-complete identity-dangle identity-collide identity-empty boundary boundary-empty ## Needles + identity + boundary
	@echo "corpus: needles, identity set, completeness, collision, boundary"

clean: ## Remove dumps and compiler products
	rm -rf $(OUT) $(BUILD)
