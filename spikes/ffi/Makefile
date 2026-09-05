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

.PHONY: help all build native java run check forbidden determinism uaf-demo repeats repeats-release repeats-unordered gate-fail clean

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

# Forbidden-mechanism needles. Copied from spikes/stack/Makefile. Class names
# appear slashed in descriptors and dotted in string constants, so both
# spellings are listed. The reflective route is a needle in its own right:
# Class.forName / setAccessible / java.lang.reflect member access reach every
# forbidden mechanism WITHOUT ever naming it in a descriptor.
# java/lang/invoke, MethodHandles and VarHandle are NOT in this list: they are
# the documented FFM surface (Native downcall MethodHandles, Upcalls
# MethodHandles.lookup, Native.ERRNO VarHandle). Adding them false-positives
# the clean tree. That is UNRESOLVED for those three needles, not an allowlist
# of the mechanism.
# Runtime.getRuntime().load is the same JNI load as System.load and was missed
# by the previous System-only needle.
FORBIDDEN_NEEDLES := sun/misc|sun\.misc|jdk/internal|jdk\.internal|Unsafe|StackWalker|getStackTrace|(java/lang/|java\.lang\.)?(System|Runtime)\.(load|loadLibrary)|java/lang/Thread\.(stop|suspend|resume)|\bnative\b|java/lang/Class\.forName|setAccessible|java/lang/reflect/(Field|Method|Constructor|Array|Proxy|AccessibleObject)

forbidden: java ## Fail if any forbidden mechanism is referenced by the BYTECODE
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/all.javap
	@# 2026-09-05. The spike's own log strings NAME "native" (and one names
	@# MemorySegment.ofAddress/reinterpret), so they have to be exempt. That
	@# used to be a blanket `grep -v '// String'` at four sites, which dropped
	@# EVERY constant-pool string line -- precisely where a reflective target
	@# lives. Scheme copied from spikes/stack/Makefile: ALLOWLIST of the
	@# measured log lines, compiled to whole-javap-line regexes, filtered with
	@# `grep -vE -f` (NOT `grep -vF -f`), each entry end-of-line anchored, a
	@# stale-entry check, `grep -n ''` before filtering.
	@#
	@# Each entry is a log string, not a mechanism. Justifications:
	@#  1-3. Cases2 FFI-007 / S-5 bound and basis sentences. "native code" is
	@#       the documented deferral subject, not a JNI native method.
	@#  4.   Cases2 FFI-009 upcall-stub limitation. "native code may still
	@#       call" is why the stub is immortal.
	@#  5.   Main.java JDK FFM flag --enable-native-access=ALL-UNNAMED.
	@#  6.   Cases2 documentation of why ofAddress/reinterpret are Uaf-only;
	@#       without it the graded-path scan treats the log line as a call.
	@printf '%s\n' \
	  '// String an interruptible foreign call is cancellable only when the callee cooperates through a channel the caller owns. For arbitrary native code the only available result is deferral to call return, and a native call that never returns wedges its fiber. No mechanism short of force-killing native code changes that, and force-killing is exactly the falsifier.' \
	  '// String SELECTED-SEMANTICS.md S-5: interruptible cancellation is DEFERRED TO CALL RETURN; an in-flight call into arbitrary native code is not cancelled.' \
	  '// String S-5 declares deferral-to-call-return for arbitrary native code; observed (pending async until popForeign/safePoint; Java interrupt does not abort the downcall). Bound: a never-returning native call wedges its fiber; cooperative cancel exists only through a caller-owned channel. Goal 0015 inherits the related process-wide GC stall of Linker.Option.critical.' \
	  '// String a C callback signature with no user-data word cannot carry a token, so the only revocable shape is one stub per callback in Arena.global(), which is never unmapped. Revocation then costs one permanently retained upcall stub per distinct callback ever registered. A program that registers callbacks dynamically and without bound accumulates stubs without bound. FFM offers no way to unmap a stub that native code may still call, so this is a platform limitation, not an implementation choice.' \
	  '// String --enable-native-access=ALL-UNNAMED' \
	  '// String the arena-scoped path is safe in every case above, but MemorySegment.ofAddress(..).reinterpret(..) rebuilds a segment over freed memory with no liveness check at all: out of process it READ and then WROTE freed memory and exited 0, silently. Those two restricted calls must therefore never appear on a path that handles guest-visible memory; `make forbidden` enforces that by scanning the bytecode of every class except the out-of-process probe.' \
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
	@echo "member access / System.load* / Runtime.load*. Six log lines that NAME"
	@echo "native / MemorySegment.reinterpret are allowlisted by WHOLE-LINE match"
	@echo "on the ldc that loads them, not by being string constants and not by substring."
	@echo "UNRESOLVED needles (FFM surface, not scanned): java/lang/invoke, MethodHandles, VarHandle."
	@# The restricted memory-reinterpretation calls must exist ONLY in the
	@# out-of-process Uaf probe, never on a graded path. Same allowlist scheme
	@# (no blanket `grep -v '// String'`).
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' ! -name 'Uaf*' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/graded.javap
	@grep -n '' $(BUILD)/graded.javap > $(BUILD)/graded.numbered
	@grep -vE -f $(BUILD)/forbidden-allow.re $(BUILD)/graded.numbered \
	  > $(BUILD)/graded-scan.txt
	@! grep -E 'MemorySegment\.(reinterpret|ofAddress)' $(BUILD)/graded-scan.txt \
	  || (echo "RESTRICTED FFM METHOD ON A GRADED PATH" && exit 1)
	@echo "MemorySegment.reinterpret / ofAddress appear only in the out-of-process Uaf probe:"
	@javap -p -c -cp $(BUILD) jvmghc.spike.ffi.Uaf > $(BUILD)/uaf.javap
	@grep -n '' $(BUILD)/uaf.javap > $(BUILD)/uaf.numbered
	@grep -vE -f $(BUILD)/forbidden-allow.re $(BUILD)/uaf.numbered \
	  > $(BUILD)/uaf-scan.txt
	@grep -cE 'MemorySegment\.(reinterpret|ofAddress)' $(BUILD)/uaf-scan.txt \
	  | sed 's/^/  references in Uaf: /'
	@# Java interruption is never used as async delivery: it appears only in the
	@# FFI-007 probe that demonstrates it does NOT abort a native call.
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' ! -name 'Cases2*' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/nointr.javap
	@grep -n '' $(BUILD)/nointr.javap > $(BUILD)/nointr.numbered
	@grep -vE -f $(BUILD)/forbidden-allow.re $(BUILD)/nointr.numbered \
	  > $(BUILD)/nointr-scan.txt
	@! grep -E 'java/lang/Thread\.(interrupt|interrupted)' $(BUILD)/nointr-scan.txt \
	  || (echo "JAVA INTERRUPTION OUTSIDE THE FFI-007 PROBE" && exit 1)
	@echo "Thread.interrupt/interrupted appear only in Cases2's FFI-007 platform-result probe:"
	@grep -nE 'java/lang/Thread\.(interrupt|interrupted)' $(BUILD)/all.javap | sed 's/^/  /'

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
	      jvmghc.spike.ffi.Uaf $(LIB) $$m > $(BUILD)/uaf-$$m.out 2>&1; \
	    r=$$?; \
	    head -40 $(BUILD)/uaf-$$m.out; \
	    echo "exit=$$r"; \
	  done; \
	} > $(RESULTS)/unsupported-paths.txt 2>&1; cat $(RESULTS)/unsupported-paths.txt

# N retention observations of FFI-006 (rendezvous pinned). Does not claim zero.
N_REPEATS ?= 30

repeats: build ## FFI-006 retention N times; print flips and ~3/N
	$(JAVA) $(JFLAGS) -cp $(BUILD) jvmghc.spike.ffi.Main \
	  --ffi006-repeats $(LIB) $(N_REPEATS)

repeats-release: build ## FFI-006 RELEASE variant N times; count zero-sample (vacuous) runs
	$(JAVA) $(JFLAGS) -cp $(BUILD) jvmghc.spike.ffi.Main \
	  --ffi006-repeats $(LIB) $(N_REPEATS) --release

repeats-unordered: build ## Same N without the rendezvous (diagnosis)
	$(JAVA) $(JFLAGS) -cp $(BUILD) jvmghc.spike.ffi.Main \
	  --ffi006-repeats $(LIB) $(N_REPEATS) --no-rendezvous

# Prove the gate: Main must exit non-zero when a graded assertion fails.
gate-fail: build $(RESULTS)/c-oracle.txt ## Expect non-zero (used as a proof, not a green gate)
	$(JAVA) $(JFLAGS) -Dffi.forceFail=true -cp $(BUILD) jvmghc.spike.ffi.Main \
	  $(LIB) $(RESULTS)/c-oracle.txt $(RESULTS) $(RESULTS)/toolchain.txt

check: build forbidden run uaf-demo ## Full gate; Main exits non-zero on joint/assertion failure
	@# 2026-09-06 review-696 finding 9. uaf-demo was NOT a prerequisite, so the
	@# gate never regenerated results/unsupported-paths.txt and the comparer
	@# never saw it -- the only tracked spike artifact absent from TRACKED, with
	@# a normaliser that was dead code. It costs about a second.

clean: ## Remove build output
	@# 2026-09-06 periodic review. This deleted TRACKED files: 5 of them
	@# under these paths. `make clean` reads as a safe local operation and is
	@# the sort of thing run without thinking; recovering needed `git checkout`
	@# and nobody was told. Tracked paths are now refused unless FORCE=1.
	@tracked=$$(git ls-files $(BUILD) $(RESULTS) 2>/dev/null | wc -l | tr -d " "); \
	if [ "$$tracked" != "0" ] && [ "$(FORCE)" != "1" ]; then \
	  echo "REFUSING: $$tracked tracked files under $(BUILD) $(RESULTS)" >&2; \
	  echo "  these are committed evidence, not build output" >&2; \
	  echo "  re-run with FORCE=1 if you really mean it" >&2; \
	  exit 2; \
	fi
	rm -rf $(BUILD) $(RESULTS)
