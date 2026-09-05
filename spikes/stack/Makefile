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

# Forbidden-mechanism needles. Class names appear slashed in descriptors and
# dotted in string constants, so both spellings are listed. The reflective route
# is a needle in its own right: Class.forName / setAccessible / java.lang.reflect
# member access / java.lang.invoke reach every forbidden mechanism WITHOUT ever
# naming it in a descriptor. java/lang/reflect/AccessFlag is deliberately NOT
# matched: it is an enum used by the Class-File API in Verifier.java and grants
# no access to anything.
FORBIDDEN_NEEDLES := sun/misc|sun\.misc|jdk/internal|jdk\.internal|Unsafe|StackWalker|getStackTrace|System\.(load|loadLibrary)|java/lang/Thread\.(stop|suspend|resume)|\bnative\b|java/lang/Class\.forName|setAccessible|java/lang/reflect/(Field|Method|Constructor|Array|Proxy|AccessibleObject)|java/lang/invoke|MethodHandles|VarHandle

forbidden: build ## Fail if any forbidden mechanism is referenced by the BYTECODE
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/all.javap
	@# 2026-09-05. The spike's own log strings NAME the forbidden mechanisms, so
	@# they have to be exempt. That used to be a blanket `grep -v '// String'`,
	@# which dropped EVERY constant-pool string line -- precisely where a
	@# reflective target lives. A class doing Class.forName("sun.misc.Unsafe") ->
	@# getDeclaredField("theUnsafe") -> setAccessible(true) -> get(null) passed
	@# this gate with exit 0: its `// String sun.misc.Unsafe` line was filtered
	@# out and Class.forName/setAccessible were not needles. The exemption is now
	@# an ALLOWLIST of the two known log lines, matched byte for byte, and the
	@# needle list covers the reflective route. If a log string is edited its
	@# allowlist entry stops matching and this gate goes RED, which is correct:
	@# the exemption is re-approved by hand, never inferred.
	@printf '%s\n' \
	  '// String probe classes are ordinary javac output analysed with the pinned JDK 25 Class-File API; no Unsafe, JNI or host stack introspection' \
	  '// String forbidden mechanisms not used: sun.misc.Unsafe, JNI, private JVM APIs, Thread.stop/suspend/resume, Java interruption as Haskell async delivery, host stack introspection\n\n' \
	  > $(BUILD)/forbidden-allow.txt
	@# Prefix every line with its true number BEFORE filtering, so the reported
	@# line numbers still point into all.javap.
	@grep -n '' $(BUILD)/all.javap \
	  | grep -vF -f $(BUILD)/forbidden-allow.txt > $(BUILD)/forbidden-scan.txt
	@! grep -E '$(FORBIDDEN_NEEDLES)' $(BUILD)/forbidden-scan.txt \
	  || (echo "FORBIDDEN MECHANISM REFERENCED IN BYTECODE" && exit 1)
	@echo "bytecode references no Unsafe / JNI / private JVM API / Thread.stop|suspend|resume /"
	@echo "StackWalker / getStackTrace / Class.forName / setAccessible / java.lang.reflect"
	@echo "member access / java.lang.invoke. The two log lines that NAME these mechanisms"
	@echo "are allowlisted by exact content, not by being string constants."
	@echo "BOUND: javap -c does not disassemble invokedynamic bootstrap arguments, so a"
	@echo "constant reachable only through a condy/indy bootstrap is out of this scan."
	@echo "Thread.interrupt(ed) appears only in the STACK-012 carrier setup and the"
	@echo "explicitly labelled javaInterruptDelivers DEFECT path:"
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
