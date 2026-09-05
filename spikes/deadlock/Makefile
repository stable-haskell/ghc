# SPDX-License-Identifier: Apache-2.0
JAVA ?= java
JAVAC ?= javac
OUT := out
DEAD_SRC := $(shell find src -name '*.java')
REACH_SRC := ../reachability/src
REACH_TYPES := \
	$(REACH_SRC)/ghcjvm/reachability/Defect.java \
	$(REACH_SRC)/ghcjvm/reachability/EdgeKind.java \
	$(REACH_SRC)/ghcjvm/reachability/Heap.java \
	$(REACH_SRC)/ghcjvm/reachability/HeapObject.java \
	$(REACH_SRC)/ghcjvm/reachability/PassResult.java \
	$(REACH_SRC)/ghcjvm/reachability/SemanticPass.java \
	$(REACH_SRC)/ghcjvm/reachability/UnclassifiedFieldException.java \
	$(REACH_SRC)/ghcjvm/reachability/WeakRecord.java

.PHONY: help compile test negative check

help: ## Spike driver
	@echo "compile    javac --release 25 (deadlock + read-only reachability types)"
	@echo "test       DEAD-001..008; UNRESOLVED rows are not PASS"
	@echo "negative   R7: reintroduce defects; named assertions must FAIL"
	@echo "check      test + negative; the gate the root spikes-build-check selects"

compile: $(DEAD_SRC) $(REACH_TYPES)
	mkdir -p $(OUT)
	$(JAVAC) --release 25 -d $(OUT) $(REACH_TYPES) $(DEAD_SRC)

test: compile
	$(JAVA) -Xverify:all -cp $(OUT) ghcjvm.deadlock.DeadMain

negative: compile
	$(JAVA) -Xverify:all -cp $(OUT) ghcjvm.deadlock.DeadMain --negative

# 2026-09-05. The root `spikes-build-check` picks the FIRST of check/verify/test
# that a spike defines. This spike defined only `test`, so its R7 `negative`
# target -- every one of its negative controls -- was run by NO gate in the
# repository. A control no gate runs is not a control. `check` runs both.
check: test negative ## Full gate: the suite AND its R7 negative controls
