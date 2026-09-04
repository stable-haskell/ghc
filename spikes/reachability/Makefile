# SPDX-License-Identifier: Apache-2.0
JAVA ?= java
JAVAC ?= javac
SRC := $(shell find src -name '*.java')
OUT := out

.PHONY: help compile test negative

help: ## Spike driver
	@echo "compile    javac --release 25"
	@echo "test       HRP-001..010; compare 001..003 to frozen programs.json"
	@echo "negative   R7: HRP-004 with admin roots counted (case must fail)"

compile: $(SRC)
	mkdir -p $(OUT)
	$(JAVAC) --release 25 -d $(OUT) $(SRC)

test: compile
	$(JAVA) -Xverify:all -cp $(OUT) ghcjvm.reachability.HrpMain

negative: compile
	$(JAVA) -Xverify:all -cp $(OUT) ghcjvm.reachability.HrpMain --reintroduce-admin-roots
