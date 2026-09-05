# SPDX-License-Identifier: Apache-2.0
JAVA ?= java
JAVAC ?= javac
SRC := $(shell find src -name '*.java')
OUT := out

.PHONY: help compile test negative mutants verify

help: ## Spike driver
	@echo "compile    javac --release 25"
	@echo "test       HRP-001..010 + HRP-A09; compare 001..003 to frozen programs.json"
	@echo "negative   R7 gate: every declared Defect must FAIL the row it guards;"
	@echo "           asserts r7_unseen=0 and r7_unrestored=0 (exit 2 otherwise)"
	@echo "mutants    edit the shipped source 17 ways and report what survives"
	@echo "verify     test + negative + mutants"

compile: $(SRC)
	mkdir -p $(OUT)
	$(JAVAC) --release 25 -d $(OUT) $(SRC)

test: compile
	$(JAVA) -Xverify:all -cp $(OUT) ghcjvm.reachability.HrpMain

negative: compile
	$(JAVA) -Xverify:all -cp $(OUT) ghcjvm.reachability.HrpMain --reintroduce-admin-roots

# R7 asks whether an assertion has been OBSERVED to fail. `negative` answers that
# for the defects the tracer declares; `mutants` asks whether an edit to the
# shipped source would be noticed at all.
mutants: compile
	python3 r7-mutants.py

crosscheck: test ## Third-party corpus cross-check: tracer vs the independent reference model
	@# 2026-09-05. The comparison FREEZE-CRITERIA E1 requires. It was previously a
	@# one-shot run by the supervisor with no target, so no gate could ever repeat
	@# it -- and it is the single artefact that moves this joint off UNRESOLVED.
	@# Inputs are regenerated from the model's own CLI each run, so a change to
	@# either side is caught rather than compared against a stale snapshot.
	@mkdir -p $(OUT)/xcheck
	@cd reference && python3 cli.py corpus            > ../$(OUT)/xcheck/corpus.json
	@cd reference && python3 cli.py corpus-decisions  > ../$(OUT)/xcheck/decisions.json
	@$(JAVAC) --release 25 -cp $(OUT) -d $(OUT)/xcheck CorpusCross.java Json.java
	@java -cp "$(OUT):$(OUT)/xcheck" CorpusCross $(OUT)/xcheck/corpus.json $(OUT)/xcheck/decisions.json with_value chaotic_forward

crosscheck-control: crosscheck ## R7 for the cross-check itself: a defect the OLD comparison could not see must fail the widened one
	@# 2026-09-05. The activation-only comparison agreed 32/32 and was nearly
	@# powerless: `activated` is the least fixed point of a monotone operator, so
	@# it is identical under every enumeration order and a tracer can get the weak
	@# bookkeeping entirely wrong while still agreeing on it. Defect.NEVER_CLEAR is
	@# exactly such a defect. This target REQUIRES it to fail the widened check,
	@# and requires `activated` to still agree -- if activation moved, the defect
	@# would be caught by the old comparison too and would prove nothing about the
	@# widening.
	@if java -cp "$(OUT):$(OUT)/xcheck" CorpusCross $(OUT)/xcheck/corpus.json \
	    $(OUT)/xcheck/decisions.json with_value chaotic_forward NEVER_CLEAR \
	    > $(OUT)/xcheck/control.log 2>&1; then \
	  echo "CONTROL DID NOT FIRE: widened cross-check passed under Defect.NEVER_CLEAR"; \
	  exit 1; \
	fi
	@grep -q '^    activated agree=32 disagree=0' $(OUT)/xcheck/control.log || { \
	  echo "CONTROL PROVES NOTHING: activation moved under NEVER_CLEAR, so the"; \
	  echo "old activation-only comparison would have caught it too"; \
	  grep '^    activated' $(OUT)/xcheck/control.log; exit 1; }
	@echo "crosscheck-control fired: NEVER_CLEAR fails the widened check while"
	@echo "  activated agree=32 disagree=0 -- invisible to the activation-only comparison"

verify: test negative crosscheck crosscheck-control mutants
