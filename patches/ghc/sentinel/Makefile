# SPDX-License-Identifier: Apache-2.0
# Goal 0002 slice-1 sentinel: observe pre- vs post-unarise STG at -O0.

.DEFAULT_GOAL := help

# Pinned Goal 0020 oracle. PATH `ghc` is the 9.8.4 bootstrap and is the
# WRONG compiler. The sha256 is checked before every dump.
ORACLE_GHC ?= /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
PYTHON     ?= python3
OBSERVE    := $(PYTHON) observe.py
# 2026-09-06. Was `:=`, which IGNORES the environment. The periodic review
# fixed exactly this in patches/ghc/corpus/Makefile and the sentinel was not
# touched -- a repair applied to one of two identical sites, which is the
# process gap that review named.
OUT        ?= observed
BUILD      ?= build

# Pretty-printer only; not an optimisation level. Needles do not require it.
DUMP_PP    := -dsuppress-uniques
# -v0: the corpus rules gained this for the same reason (ninth review,
# finding 3 / tenth, finding 3). Diagnostics on stdout ahead of a dump are a
# hazard wherever a dump is scanned by substring.
GHC_FLAGS  := -O0 -c -fforce-recomp -v0 $(DUMP_PP)

.PHONY: help verify-oracle pre post final disabled compare compare-final selftest check clean

help: ## Show this help
	@awk 'BEGIN {FS = ":.*## "; printf "Goal 0002 unarise-hook sentinel:\n"} /^[a-zA-Z0-9_.-]+:.*## / {printf "  %-16s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

verify-oracle: ## Confirm the Goal 0020 oracle binary hash
	$(OBSERVE) --verify-oracle $(ORACLE_GHC)

$(OUT):
	mkdir -p $(OUT)

$(BUILD):
	mkdir -p $(BUILD)

$(BUILD)/Sentinel.hs: Sentinel.hs | $(BUILD)
	cp Sentinel.hs $(BUILD)/Sentinel.hs

$(OUT)/pre.txt: $(BUILD)/Sentinel.hs | $(OUT) verify-oracle
	# Capture WITHOUT a pipeline. $$? is the compiler; never PIPESTATUS.
	$(ORACLE_GHC) $(GHC_FLAGS) -ddump-stg-from-core \
	  -odir $(BUILD) -hidir $(BUILD) $(BUILD)/Sentinel.hs \
	  > $(OUT)/pre.txt 2> $@.diag; \
	R=$$?; echo $$R > $(OUT)/pre.exit; exit $$R

$(OUT)/post.txt: $(BUILD)/Sentinel.hs | $(OUT) verify-oracle
	$(ORACLE_GHC) $(GHC_FLAGS) -ddump-stg-unarised \
	  -odir $(BUILD) -hidir $(BUILD) $(BUILD)/Sentinel.hs \
	  > $(OUT)/post.txt 2> $@.diag; \
	R=$$?; echo $$R > $(OUT)/post.exit; exit $$R

$(OUT)/final.txt: $(BUILD)/Sentinel.hs | $(OUT) verify-oracle
	$(ORACLE_GHC) $(GHC_FLAGS) -ddump-stg-final \
	  -odir $(BUILD) -hidir $(BUILD) $(BUILD)/Sentinel.hs \
	  > $(OUT)/final.txt 2> $@.diag; \
	R=$$?; echo $$R > $(OUT)/final.exit; exit $$R

$(OUT)/disabled.txt: $(BUILD)/Sentinel.hs | $(OUT) verify-oracle
	$(ORACLE_GHC) -O0 -c -fforce-recomp \
	  -odir $(BUILD) -hidir $(BUILD) $(BUILD)/Sentinel.hs \
	  > $(OUT)/disabled.txt 2> $@.diag; \
	R=$$?; echo $$R > $(OUT)/disabled.exit; exit $$R

pre: $(OUT)/pre.txt ## Dump Initial STG (pre-unarise)

post: $(OUT)/post.txt ## Dump Unarised STG (immediate post-unarise)

final: $(OUT)/final.txt ## Dump Final STG (codegen input, still post-unarise)

disabled: $(OUT)/disabled.txt ## Ordinary compile; no dump flags

compare: $(OUT)/pre.txt $(OUT)/post.txt ## PRE vs immediate post-unarise must differ
	$(OBSERVE) --compare $(OUT)/pre.txt $(OUT)/post.txt \
	  --witness Sentinel.swapTup \
	  --pre-header "Initial STG:" --post-header "Unarised STG:"

compare-final: $(OUT)/pre.txt $(OUT)/final.txt ## PRE vs codegen-input STG must differ
	$(OBSERVE) --compare $(OUT)/pre.txt $(OUT)/final.txt \
	  --witness Sentinel.swapTup \
	  --pre-header "Initial STG:" --post-header "Final STG:"

selftest: $(OUT)/pre.txt $(OUT)/post.txt ## Positive pair plus inverted/empty controls
	$(OBSERVE) --selftest $(OUT)/pre.txt $(OUT)/post.txt

check-disabled: $(OUT)/disabled.txt ## Disabled path has no STG dump headers
	@# 2026-09-06 H2. --disabled alone passed on an EMPTY file and on
	@# unrelated text: an ordinary compile writes no stdout, so absence of a
	@# dump header proved nothing about whether a compiler ran. The recorded
	@# exit and the build products are now required arguments.
	$(OBSERVE) --disabled $(OUT)/disabled.txt \
	  --disabled-exit $(OUT)/disabled.exit \
	  --disabled-product $(BUILD)/Sentinel.o \
	  --disabled-product $(BUILD)/Sentinel.hi \
	  --disabled-source Sentinel.hs
	@# Compiler exit must be 0. Read the recorded file, not a pipeline.
	@test "$$(cat $(OUT)/disabled.exit)" = "0"

check: compare compare-final selftest check-disabled ## Full sentinel gate
	@echo "sentinel: pre/post differ; final still unarised; disabled silent; controls fire"

clean: ## Remove dumps and compiler products
	@# 2026-09-06 periodic review. This deleted TRACKED files: 6 of them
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
