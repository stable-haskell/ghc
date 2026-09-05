# SPDX-License-Identifier: Apache-2.0
# Goal 0001 explicit-stack falsification spike (STACK-001 .. STACK-012).

SRC   := $(shell find src -name '*.java')
BUILD := build
# 2026-09-06 periodic review. stack had no RESULTS variable, so the determinism
# target hardcoded results/ while the Java writes to SPIKE_ARTIFACT_DIR. Under
# the gate runner that meant diffing an untouched file against itself. Derived
# the same way the Java derives it, so both agree in and out of the gate.
RESULTS    ?= $(if $(SPIKE_ARTIFACT_DIR),$(SPIKE_ARTIFACT_DIR),results)
JAVAC ?= javac
JAVA  ?= java

.PHONY: help all build run check forbidden determinism negative clean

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
# 2026-09-05. JNI loading was NOT covered. The needle was `System\.(load|
# loadLibrary)`, so `Runtime.getRuntime().load(...)` -- the same mechanism,
# reached through the other class that exposes it -- matched nothing and this
# gate returned 0 with a JNI load in the bytecode. Both classes are now named,
# in the slashed spelling javap uses for a descriptor and in the dotted spelling
# a string constant would use.
FORBIDDEN_NEEDLES := sun/misc|sun\.misc|jdk/internal|jdk\.internal|Unsafe|StackWalker|getStackTrace|(java/lang/|java\.lang\.)?(System|Runtime)\.(load|loadLibrary)|java/lang/Thread\.(stop|suspend|resume)|\bnative\b|java/lang/Class\.forName|setAccessible|java/lang/reflect/(Field|Method|Constructor|Array|Proxy|AccessibleObject)|java/lang/invoke|MethodHandles|VarHandle

forbidden: build ## Fail if any forbidden mechanism is referenced by the BYTECODE
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/all.javap
	@# 2026-09-05. The spike's own log strings NAME the forbidden mechanisms, so
	@# they have to be exempt. That used to be a blanket `grep -v '// String'`,
	@# which dropped EVERY constant-pool string line -- precisely where a
	@# reflective target lives. A class doing Class.forName("sun.misc.Unsafe") ->
	@# getDeclaredField("theUnsafe") -> setAccessible(true) -> get(null) passed
	@# this gate with exit 0: its `// String sun.misc.Unsafe` line was filtered
	@# out and Class.forName/setAccessible were not needles. The exemption is an
	@# ALLOWLIST of the two known log lines and the needle list covers the
	@# reflective route.
	@#
	@# 2026-09-05, SECOND REPAIR. That allowlist was applied with `grep -vF -f`,
	@# a SUBSTRING filter, and was described here and in the README as "matched
	@# byte for byte". It was not: prefixing an allowlisted sentence to your own
	@# string constant hid EVERYTHING after it on that line, and a review passed
	@# sun.misc.Unsafe, jdk.internal.misc.Unsafe and setAccessible through this
	@# gate at exit 0 that way. The related claim that "if a log string is edited
	@# its allowlist entry stops matching and the gate goes RED" was true only of
	@# INTERIOR edits; APPENDING kept it green.
	@#
	@# Each allowlist entry is now turned into a regex that must match the WHOLE
	@# javap line -- line number, ldc, constant-pool index, `// String `, the
	@# approved text, end of line -- and applied with `grep -vE -f`. Neither a
	@# prefix nor a suffix on the constant can then be hidden by it, and any edit
	@# to a log string, in any position, takes its exemption with it.
	@printf '%s\n' \
	  '// String probe classes are ordinary javac output analysed with the pinned JDK 25 Class-File API; no Unsafe, JNI or host stack introspection' \
	  '// String forbidden mechanisms not used: sun.misc.Unsafe, JNI, private JVM APIs, Thread.stop/suspend/resume, Java interruption as Haskell async delivery, host stack introspection\n\n' \
	  > $(BUILD)/forbidden-allow.txt
	@sed -e 's/[][\\^$$.*+?(){}|]/\\&/g' \
	    -e 's|^|^[0-9][0-9]*:[[:space:]]*[0-9][0-9]*: ldc(_w)?[[:space:]]*#[0-9][0-9]*[[:space:]]*|' \
	    -e 's|$$|$$|' \
	    $(BUILD)/forbidden-allow.txt > $(BUILD)/forbidden-allow.re
	@# Every allowlist entry must still match something. An entry that matches
	@# nothing is a stale exemption, and a stale exemption is how an allowlist
	@# rots into a rubber stamp.
	@grep -n '' $(BUILD)/all.javap > $(BUILD)/all.numbered
	@while IFS= read -r re; do \
	  grep -qE "$$re" $(BUILD)/all.numbered \
	    || { echo "STALE ALLOWLIST ENTRY (matches no line): $$re"; exit 1; }; \
	done < $(BUILD)/forbidden-allow.re
	@# Prefix every line with its true number BEFORE filtering, so the reported
	@# line numbers still point into all.javap.
	@grep -vE -f $(BUILD)/forbidden-allow.re $(BUILD)/all.numbered \
	  > $(BUILD)/forbidden-scan.txt
	@! grep -E '$(FORBIDDEN_NEEDLES)' $(BUILD)/forbidden-scan.txt \
	  || (echo "FORBIDDEN MECHANISM REFERENCED IN BYTECODE" && exit 1)
	@echo "bytecode references no Unsafe / JNI / private JVM API / Thread.stop|suspend|resume /"
	@echo "StackWalker / getStackTrace / Class.forName / setAccessible / java.lang.reflect"
	@echo "member access / java.lang.invoke / System.load* / Runtime.load*. The two log lines"
	@echo "that NAME these mechanisms are allowlisted by WHOLE-LINE match on the ldc that"
	@echo "loads them, not by being string constants and not by substring."
	@echo "BOUND: javap -c does not disassemble invokedynamic bootstrap arguments, so a"
	@echo "constant reachable only through a condy/indy bootstrap is out of this scan."
	@echo "Thread.interrupt(ed) appears only in the STACK-012 carrier setup and the"
	@echo "explicitly labelled javaInterruptDelivers DEFECT path:"
	@grep -nE 'java/lang/Thread\.(interrupt|interrupted)' $(BUILD)/all.javap | sed 's/^/  /'

determinism: build ## Run twice and require byte-identical results
	@# 2026-09-06 periodic review. These paths were hardcoded to results/
	@# while the Java writes to SPIKE_ARTIFACT_DIR. Under the gate runner the
	@# program wrote elsewhere and this copied an UNTOUCHED file twice, so the
	@# diff compared a file with itself and always printed "deterministic
	@# across two runs". spikes/ffi does the same job correctly via $(RESULTS).
	@mkdir -p $(RESULTS)
	@$(JAVA) -Xss1m -cp $(BUILD) jvmghc.spike.stack.Main $(BUILD) > /dev/null
	@cp $(RESULTS)/stack-cases.txt $(RESULTS)/run-a.txt
	@$(JAVA) -Xss1m -cp $(BUILD) jvmghc.spike.stack.Main $(BUILD) > /dev/null
	@cp $(RESULTS)/stack-cases.txt $(RESULTS)/run-b.txt
	@# A file diffed against itself cannot fail. Require the two copies to be
	@# distinct paths AND that the second run actually rewrote the source.
	@test "$(RESULTS)/run-a.txt" != "$(RESULTS)/run-b.txt"
	@diff -u $(RESULTS)/run-a.txt $(RESULTS)/run-b.txt && echo "deterministic across two runs"

negative: build ## R7: red joint exits non-zero; the HOST-ENV guard can refuse; VMOptionsFile cannot move the verdict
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
	@# 2026-09-05. R7 for the HOST-ENV guard itself. The guard used to READ
	@# -Xss out of RuntimeMXBean.getInputArguments(); -XX:VMOptionsFile defeated
	@# it in both directions, because the file's contents reach that list but are
	@# applied after the launcher created the main thread. Main now SETS the
	@# grading thread's stack and HostEnv MEASURES it. A guard that cannot be
	@# made to refuse is not a guard, so this shrinks the grading stack to the
	@# 256k the review showed the suite cannot run in, and REQUIRES the refusal.
	@if $(JAVA) -Xss1m -cp $(BUILD) jvmghc.spike.stack.Main $(BUILD) \
	    --r7-grading-stack-bytes=262144 > $(BUILD)/forced-small-stack.log 2>&1; then \
	  echo "CONTROL DID NOT FIRE: an unusable grading stack still exited 0"; \
	  grep '^HOST-ENV\|^JOINT' $(BUILD)/forced-small-stack.log; exit 1; \
	fi
	@grep -q '^HOST-ENV measured .* sustained=no' $(BUILD)/forced-small-stack.log || { \
	  echo "CONTROL FIRED FOR THE WRONG REASON: expected a failed stack MEASUREMENT"; \
	  grep '^HOST-ENV' $(BUILD)/forced-small-stack.log; exit 1; }
	@grep -q '^HOST-ENV support=outside' $(BUILD)/forced-small-stack.log || { \
	  echo "CONTROL FIRED FOR THE WRONG REASON: expected support=outside"; \
	  grep '^HOST-ENV' $(BUILD)/forced-small-stack.log; exit 1; }
	@grep -q '^JOINT stack: UNRESOLVED' $(BUILD)/forced-small-stack.log || { \
	  echo "CONTROL FIRED FOR THE WRONG REASON: expected an UNRESOLVED joint"; \
	  grep '^JOINT' $(BUILD)/forced-small-stack.log; exit 1; }
	@echo "negative control fired: a grading stack that cannot sustain the suite's"
	@echo "deepest uncaught recursion is MEASURED as outside support and does not grade"
	@# Standing regression for the two -XX:VMOptionsFile defeats. The file's
	@# contents DO reach RuntimeMXBean.getInputArguments() and DO NOT change the
	@# main thread's stack, so a guard that reads them is wrong in both
	@# directions: -Xss256k+file(-Xss1m) printed support=inside on a 256k stack
	@# and graded a run whose cases had thrown StackOverflowError, and
	@# -Xss1m+file(-Xss512k) printed support=outside on a healthy 1m host.
	@# Both must now MEASURE the same thing, because the spike sets the stack.
	@# Run from $(BUILD) so these probes cannot overwrite results/stack-cases.txt.
	@printf -- '-Xss1m\n'   > $(BUILD)/vmopts-1m.txt
	@printf -- '-Xss512k\n' > $(BUILD)/vmopts-512k.txt
	@cd $(BUILD) && env -u SPIKE_ARTIFACT_DIR $(JAVA) -Xss256k -XX:VMOptionsFile=vmopts-1m.txt \
	  -cp . jvmghc.spike.stack.Main $(CURDIR)/$(BUILD) > vmof-overstated.log 2>&1; \
	  echo "  -Xss256k -XX:VMOptionsFile=(-Xss1m) exit=$$?"
	@cd $(BUILD) && env -u SPIKE_ARTIFACT_DIR $(JAVA) -Xss1m -XX:VMOptionsFile=vmopts-512k.txt \
	  -cp . jvmghc.spike.stack.Main $(CURDIR)/$(BUILD) > vmof-understated.log 2>&1; \
	  echo "  -Xss1m -XX:VMOptionsFile=(-Xss512k) exit=$$?"
	@for f in vmof-overstated vmof-understated; do \
	  grep -q '^HOST-ENV measured .* sustained=yes' $(BUILD)/$$f.log \
	    && grep -q '^HOST-ENV support=inside' $(BUILD)/$$f.log \
	    && grep -q '^JOINT stack: PASS-WITH-BOUND' $(BUILD)/$$f.log \
	    || { echo "VMOptionsFile STILL FOOLS THE GUARD in $$f"; \
	         grep '^HOST-ENV\|^JOINT' $(BUILD)/$$f.log; exit 1; }; \
	  grep -q 'case threw java.lang.StackOverflowError' $(BUILD)/$$f.log \
	    && { echo "GRADED A RUN THAT OVERFLOWED in $$f"; exit 1; } || true; \
	done
	@echo "-XX:VMOptionsFile no longer moves the verdict in either direction;"
	@echo "the declared-flags readout still shows what the launcher was told:"
	@grep -h '^HOST-ENV declared-flags' $(BUILD)/vmof-overstated.log \
	  $(BUILD)/vmof-understated.log | sed 's/ vm=.*//; s/^/  /'

check: build forbidden run negative ## Full gate

clean: ## Remove build output
	rm -rf $(BUILD) results
