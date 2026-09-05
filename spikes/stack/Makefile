# SPDX-License-Identifier: Apache-2.0
# Goal 0001 explicit-stack falsification spike (STACK-001 .. STACK-012).

SRC   := $(shell find src -name '*.java')
BUILD := build
JAVAC ?= javac
JAVA  ?= java

.PHONY: help all build run check forbidden determinism clean

help: ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) \
	  | awk 'BEGIN{FS=":.*?## "}{printf "  \033[36m%-14s\033[0m %s\n", $$1, $$2}'

all: check ## Build, verify forbidden mechanisms, run the cases

build: $(BUILD)/.stamp ## Compile the spike

$(BUILD)/.stamp: $(SRC)
	@mkdir -p $(BUILD)
	$(JAVAC) -d $(BUILD) $(SRC)
	@touch $@

run: build ## Run STACK-001..012 and write results/stack-cases.txt
	$(JAVA) -Xss1m -cp $(BUILD) jvmghc.spike.stack.Main $(BUILD)

forbidden: build ## Fail if any forbidden mechanism is referenced by the BYTECODE
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/all.javap
	@! grep -v '// String' $(BUILD)/all.javap \
	  | grep -nE 'sun/misc|jdk/internal|Unsafe|StackWalker|getStackTrace|System\.(load|loadLibrary)|java/lang/Thread\.(stop|suspend|resume)|\bnative\b' \
	  || (echo "FORBIDDEN MECHANISM REFERENCED IN BYTECODE" && exit 1)
	@echo "bytecode references no Unsafe / JNI / private JVM API / Thread.stop|suspend|resume /"
	@echo "StackWalker / getStackTrace. Thread.interrupt(ed) appears only in the STACK-012"
	@echo "carrier setup and the explicitly labelled javaInterruptDelivers DEFECT path:"
	@grep -nE 'java/lang/Thread\.(interrupt|interrupted)' $(BUILD)/all.javap | sed 's/^/  /'

determinism: build ## Run twice and require byte-identical results
	@$(JAVA) -Xss1m -cp $(BUILD) jvmghc.spike.stack.Main $(BUILD) > /dev/null
	@cp results/stack-cases.txt results/run-a.txt
	@$(JAVA) -Xss1m -cp $(BUILD) jvmghc.spike.stack.Main $(BUILD) > /dev/null
	@cp results/stack-cases.txt results/run-b.txt
	@diff -u results/run-a.txt results/run-b.txt && echo "deterministic across two runs"

negative: build ## R7 for the exit wiring: a red joint MUST make this spike exit non-zero
	@# 2026-09-05. Until today this spike had no System.exit at all, so `make
	@# check` returned 0 on `JOINT stack: FAIL-ARCHITECTURE` and every "verified,
	@# exit 0" claim about it was empty. This target injects a deliberate
	@# FAIL-ARCHITECTURE case as data and REQUIRES the non-zero exit.
	@if $(JAVA) -Xss1m -cp $(BUILD) jvmghc.spike.stack.Main $(BUILD) \
	    --r7-force-red > $(BUILD)/forced-red.log 2>&1; then \
	  echo "CONTROL DID NOT FIRE: a FAIL-ARCHITECTURE joint still exited 0"; \
	  grep '^JOINT' $(BUILD)/forced-red.log; exit 1; \
	fi
	@grep -q '^JOINT stack: FAIL-ARCHITECTURE' $(BUILD)/forced-red.log || { \
	  echo "CONTROL FIRED FOR THE WRONG REASON: expected a FAIL-ARCHITECTURE joint"; \
	  grep '^JOINT' $(BUILD)/forced-red.log; exit 1; }
	@echo "negative control fired: FAIL-ARCHITECTURE joint exits non-zero"

check: build forbidden run negative ## Full gate

clean: ## Remove build output
	rm -rf $(BUILD) results
