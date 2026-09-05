# SPDX-License-Identifier: Apache-2.0
# Goal 0001 FFM falsification spike (FFI-001 .. FFI-010).

SRC     := $(shell find src -name '*.java')
BUILD   := build
RESULTS := results
JAVAC   ?= javac
JAVA    ?= java
CC      ?= clang

# clang is UNPINNED in flake.nix, unlike ghc-src and the JDK. Record what was
# actually resolved so every native result stays attributable.
CC_PATH    := $(shell command -v $(CC))
CFLAGS     := -std=c11 -O0 -pedantic -Wall -Wextra -Werror=vla
LIBFLAGS   := -dynamiclib -fPIC
LIB        := $(BUILD)/libspike.dylib
ORACLE     := $(BUILD)/oracle

# One carrier thread, so the FFI-010 virtual-thread rendezvous is deterministic
# rather than dependent on how the scheduler happens to place two fibers.
JFLAGS := --enable-native-access=ALL-UNNAMED \
          -Djdk.virtualThreadScheduler.parallelism=1 \
          -Djdk.virtualThreadScheduler.maxPoolSize=1

.PHONY: help all build native java run check forbidden determinism uaf-demo repeats repeats-unordered gate-fail clean

help: ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) \
	  | awk 'BEGIN{FS=":.*?## "}{printf "  \033[36m%-14s\033[0m %s\n", $$1, $$2}'

all: check ## Build, verify forbidden mechanisms, run the cases

build: native java ## Build the native library, the C oracle and the spike

native: $(LIB) $(ORACLE) $(RESULTS)/toolchain.txt ## Build the controlled C library and oracle

$(LIB): native/spike.c
	@mkdir -p $(BUILD)
	$(CC_PATH) $(CFLAGS) $(LIBFLAGS) -o $@ $<

$(ORACLE): native/oracle.c $(LIB)
	$(CC_PATH) $(CFLAGS) -o $@ native/oracle.c $(LIB)

$(RESULTS)/toolchain.txt: native/spike.c native/oracle.c Makefile
	@mkdir -p $(RESULTS)
	@{ \
	  echo '## toolchain actually used'; \
	  echo "cc_resolved_path      = $(CC_PATH)"; \
	  echo "cc_version            = $$($(CC_PATH) --version | head -1)"; \
	  echo "cc_target             = $$($(CC_PATH) --version | sed -n 's/^Target: //p')"; \
	  echo "cc_installed_dir      = $$($(CC_PATH) --version | sed -n 's/^InstalledDir: //p')"; \
	  echo "cc_pinned_in_flake    = NO (recorded finding: clang is not a flake input)"; \
	  echo "cflags                = $(CFLAGS)"; \
	  echo "compile_library       = $(CC_PATH) $(CFLAGS) $(LIBFLAGS) -o $(LIB) native/spike.c"; \
	  echo "compile_c_oracle      = $(CC_PATH) $(CFLAGS) -o $(ORACLE) native/oracle.c $(LIB)"; \
	  echo "java_home             = $$JAVA_HOME"; \
	  echo "java_version          = $$($(JAVA) -version 2>&1 | head -1)"; \
	  echo "javac_version         = $$($(JAVAC) -version 2>&1)"; \
	  echo "java_flags            = $(JFLAGS)"; \
	  echo "uname                 = $$(uname -srm)"; \
	} > $@

$(RESULTS)/c-oracle.txt: $(ORACLE)
	@mkdir -p $(RESULTS)
	./$(ORACLE) > $@

java: $(BUILD)/.stamp ## Compile the spike

$(BUILD)/.stamp: $(SRC)
	@mkdir -p $(BUILD)
	$(JAVAC) -Xlint:-restricted -d $(BUILD) $(SRC)
	@touch $@

run: build $(RESULTS)/c-oracle.txt ## Run FFI-001..010 and write results/ffi-cases.txt
	$(JAVA) $(JFLAGS) -cp $(BUILD) jvmghc.spike.ffi.Main \
	  $(LIB) $(RESULTS)/c-oracle.txt $(RESULTS) $(RESULTS)/toolchain.txt

forbidden: java ## Fail if any forbidden mechanism is referenced by the BYTECODE
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/all.javap
	@# 2026-09-05. `System\.(load|loadLibrary)` alone missed JNI loading through
	@# Runtime.getRuntime().load(...), the same mechanism reached through the
	@# other class that exposes it. Both classes are now named. (The blanket
	@# `grep -v '// String'` below is a SEPARATE, still-open hole of the class
	@# repaired in spikes/stack: it drops every constant-pool string line, which
	@# is where a reflective target would live. Closing it here needs an
	@# allowlist for the five log strings that contain the word "native".)
	@! grep -v '// String' $(BUILD)/all.javap \
	  | grep -nE 'sun/misc|jdk/internal|Unsafe|StackWalker|getStackTrace|(java/lang/|java\.lang\.)?(System|Runtime)\.(load|loadLibrary)|java/lang/Thread\.(stop|suspend|resume)|\bnative\b' \
	  || (echo "FORBIDDEN MECHANISM REFERENCED IN BYTECODE" && exit 1)
	@echo "bytecode references no Unsafe / JNI / private JVM API / Thread.stop|suspend|resume /"
	@echo "StackWalker / getStackTrace / System.load* / Runtime.load*. FFM only."
	@# The restricted memory-reinterpretation calls must exist ONLY in the
	@# out-of-process Uaf probe, never on a graded path.
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' ! -name 'Uaf*' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/graded.javap
	@! grep -v '// String' $(BUILD)/graded.javap \
	  | grep -nE 'MemorySegment\.(reinterpret|ofAddress)' \
	  || (echo "RESTRICTED FFM METHOD ON A GRADED PATH" && exit 1)
	@echo "MemorySegment.reinterpret / ofAddress appear only in the out-of-process Uaf probe:"
	@javap -p -c -cp $(BUILD) jvmghc.spike.ffi.Uaf | grep -v '// String' \
	  | grep -cE 'MemorySegment\.(reinterpret|ofAddress)' | sed 's/^/  references in Uaf: /'
	@# Java interruption is never used as async delivery: it appears only in the
	@# FFI-007 probe that demonstrates it does NOT abort a native call.
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' ! -name 'Cases2*' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/nointr.javap
	@! grep -v '// String' $(BUILD)/nointr.javap \
	  | grep -nE 'java/lang/Thread\.(interrupt|interrupted)' \
	  || (echo "JAVA INTERRUPTION OUTSIDE THE FFI-007 PROBE" && exit 1)
	@echo "Thread.interrupt/interrupted appear only in Cases2's FFI-007 platform-result probe:"
	@javap -p -c -cp $(BUILD) jvmghc.spike.ffi.Cases2 \
	  | grep -nE 'java/lang/Thread\.(interrupt|interrupted)' | sed 's/^/  /'

determinism: build $(RESULTS)/c-oracle.txt ## Run twice, require byte-identical graded results
	@$(JAVA) $(JFLAGS) -cp $(BUILD) jvmghc.spike.ffi.Main \
	  $(LIB) $(RESULTS)/c-oracle.txt $(RESULTS) $(RESULTS)/toolchain.txt > /dev/null
	@cp $(RESULTS)/ffi-cases.txt $(RESULTS)/run-a.txt
	@$(JAVA) $(JFLAGS) -cp $(BUILD) jvmghc.spike.ffi.Main \
	  $(LIB) $(RESULTS)/c-oracle.txt $(RESULTS) $(RESULTS)/toolchain.txt > /dev/null
	@cp $(RESULTS)/ffi-cases.txt $(RESULTS)/run-b.txt
	@diff -u $(RESULTS)/run-a.txt $(RESULTS)/run-b.txt && echo "deterministic across two runs"

uaf-demo: build ## Run the UNSUPPORTED-path probes out of process and record the outcome
	@mkdir -p $(RESULTS)
	@{ \
	  echo '# UNSUPPORTED paths. Not graded. Each runs in its own JVM because'; \
	  echo '# the outcome may be a fatal VM error.'; \
	  for m in stale-stub reinterpret wrong-layout; do \
	    echo "--- mode=$$m"; \
	    $(JAVA) $(JFLAGS) -XX:ErrorFile=$(BUILD)/hs_err_child_%p.log -cp $(BUILD) \
	      jvmghc.spike.ffi.Uaf $(LIB) $$m 2>&1 | head -40; \
	    echo "exit=$$?"; \
	  done; \
	} > $(RESULTS)/unsupported-paths.txt 2>&1; cat $(RESULTS)/unsupported-paths.txt

# N retention observations of FFI-006 (rendezvous pinned). Does not claim zero.
N_REPEATS ?= 30

repeats: build ## FFI-006 retention N times; print flips and ~3/N
	$(JAVA) $(JFLAGS) -cp $(BUILD) jvmghc.spike.ffi.Main \
	  --ffi006-repeats $(LIB) $(N_REPEATS)

repeats-unordered: build ## Same N without the rendezvous (diagnosis)
	$(JAVA) $(JFLAGS) -cp $(BUILD) jvmghc.spike.ffi.Main \
	  --ffi006-repeats $(LIB) $(N_REPEATS) --no-rendezvous

# Prove the gate: Main must exit non-zero when a graded assertion fails.
gate-fail: build $(RESULTS)/c-oracle.txt ## Expect non-zero (used as a proof, not a green gate)
	$(JAVA) $(JFLAGS) -Dffi.forceFail=true -cp $(BUILD) jvmghc.spike.ffi.Main \
	  $(LIB) $(RESULTS)/c-oracle.txt $(RESULTS) $(RESULTS)/toolchain.txt

check: build forbidden run ## Full gate; Main exits non-zero on joint/assertion failure

clean: ## Remove build output
	rm -rf $(BUILD) $(RESULTS)
