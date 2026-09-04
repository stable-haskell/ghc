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

verify: test negative mutants
