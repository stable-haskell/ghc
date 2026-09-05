# SPDX-License-Identifier: Apache-2.0
JAVA ?= java
JAVAC ?= javac
SRC := $(shell find src -name '*.java')
OUT := out
# Two distinct absolute directories (JVM-005). Not the same folder twice.
PATH_A := $(CURDIR)/out/path-a
PATH_B := $(CURDIR)/out/path-b

.PHONY: help compile test negative check

help: ## Spike driver
	@echo "compile    javac --release 25"
	@echo "test       JVM-001..006; frozen 20260821/65535/65535/8000/N=30"
	@echo "negative   R7 defects; r7_unseen must be 0"
	@echo "check      test + negative; the gate the root spikes-build-check selects"

compile: $(SRC)
	mkdir -p $(OUT)
	$(JAVAC) --release 25 -d $(OUT) $(SRC)

test: compile
	$(JAVA) -Xverify:all -cp $(OUT) ghcjvm.classfile.JvmMain --path-a $(PATH_A) --path-b $(PATH_B)

negative: compile
	$(JAVA) -Xverify:all -cp $(OUT) ghcjvm.classfile.JvmMain --negative

# 2026-09-05. The root `spikes-build-check` picks the FIRST of check/verify/test
# that a spike defines. This spike defined only `test`, so its R7 `negative`
# target -- every one of its negative controls -- was run by NO gate in the
# repository. A control no gate runs is not a control. `check` runs both.
check: test negative ## Full gate: the suite AND its R7 negative controls
