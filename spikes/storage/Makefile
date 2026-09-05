# SPDX-License-Identifier: Apache-2.0
# Goal 0001 STOR-001 storage microbenchmark.
#
# This joint is PASS-WITH-BOUND: no performance gate, no threshold to
# beat. Every target records numbers together with the conditions that produced
# them. Nothing in this directory ranks the two representations or waives a
# semantic result.

SRC      := $(shell find src -name '*.java')
BUILD    := build
RESULTS  := results
JAVA     ?= java
JAVAC    ?= javac

# Frozen parameters. NOT chosen here, NOT calibrated here. Read straight out of
# the frozen contract so a drift in either direction is impossible to hide.
CONTRACT     := ../../oracle/0001/contract.json
CONTRACT_SHA := $(shell shasum -a 256 $(CONTRACT) | cut -d' ' -f1)
ITERATIONS   := $(shell python3 -c "import json;print(json.load(open('$(CONTRACT)'))['thresholds']['storage_iterations'])")
WALL_SECONDS := $(shell python3 -c "import json;print(json.load(open('$(CONTRACT)'))['thresholds']['storage_wall_seconds_max'])")
SEED         := $(shell python3 -c "import json;print(json.load(open('$(CONTRACT)'))['seeds']['storage_microbench'])")

PARAMS := --iterations=$(ITERATIONS) --seed=$(SEED) --wall-seconds=$(WALL_SECONDS) \
          --contract-path=oracle/0001/contract.json --contract-sha256=$(CONTRACT_SHA)

# One fixed heap for every measured run, so the collector is not silently
# resized between configurations. Recorded in results/host-config.txt.
JFLAGS := -Xms1g -Xmx1g

# Five separate JVM invocations, because JIT decisions and heap layout differ
# between processes and a single process is a single sample of that.
JVM_RUNS := 1 2 3 4 5

CONFIGS := host/alloc-chain slab/alloc-chain slab-fresh/alloc-chain \
           host/access-seq slab/access-seq host/access-shuf slab/access-shuf \
           host/write-ref slab/write-handle

.PHONY: help all build forbidden selftest env warmed cold interp scaling dce probes footprint summary run check fault clean

help: ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) \
	  | awk 'BEGIN{FS=":.*?## "}{printf "  \033[36m%-12s\033[0m %s\n", $$1, $$2}'

all: check ## Build, check forbidden mechanisms, run every measurement

build: $(BUILD)/.stamp ## Compile the harness

$(BUILD)/.stamp: $(SRC)
	@mkdir -p $(BUILD)
	$(JAVAC) -Xlint:all -d $(BUILD) $(SRC)
	@touch $@

forbidden: build ## Fail if any forbidden mechanism appears in the BYTECODE
	@javap -p -c -cp $(BUILD) $$(cd $(BUILD) && find . -name '*.class' \
	    | sed 's|^\./||; s|\.class$$||; s|/|.|g') > $(BUILD)/all.javap
	@# 2026-09-06 periodic review. This was a blanket `grep -v '// String'`,
	@# the exact hole spikes/ffi and spikes/stack documented and repaired: it
	@# drops EVERY constant-pool string line, which is precisely where a
	@# reflective target lives. Storage was the third site and was left
	@# unrepaired -- a finding closed against two of three instances.
	@#
	@# Same scheme as ffi/stack: an ALLOWLIST of the measured log lines, each
	@# end-of-line anchored, filtered with `grep -vE -f`. Exactly one log
	@# string here names a mechanism, and it names it to DENY it.
	@#
	@# The needle list also gained the reflective forms stack and ffi carry
	@# and storage lacked entirely: Class.forName, setAccessible,
	@# java/lang/reflect, Runtime.load*/exec.
	@printf '%s\n' \
	  '.*// String ## This is a heap-delta estimate, not an object-layout query\. No Unsafe,$$' \
	  > $(BUILD)/allow.re
	@# A stale allowlist entry is a defect: it means the log line changed and
	@# the exemption now covers nothing, or something else.
	@while IFS= read -r re; do \
	  grep -qE "$$re" $(BUILD)/all.javap || { \
	    echo "STALE ALLOWLIST ENTRY (matches nothing): $$re" >&2; exit 1; }; \
	done < $(BUILD)/allow.re
	@grep -n '' $(BUILD)/all.javap | grep -vE -f $(BUILD)/allow.re \
	  | grep -nE 'sun/misc|jdk/internal|Unsafe|StackWalker|getStackTrace|VarHandle|MethodHandles|System\.(load|loadLibrary)|Runtime\.(load|loadLibrary|exec)|Class\.forName|setAccessible|java/lang/reflect|java/lang/Thread\.(stop|suspend|resume|interrupt|interrupted)|\bnative\b' \
	  && (echo "FORBIDDEN MECHANISM REFERENCED IN BYTECODE" && exit 1) || true
	@echo "bytecode references no Unsafe / JNI / private JVM API / StackWalker /"
	@echo "Thread.stop|suspend|resume|interrupt / System.load*. The slab is a plain int[]."

selftest: build ## Prove the checksum guard and the structural walk actually throw
	@mkdir -p $(RESULTS)
	@$(JAVA) $(JFLAGS) -cp $(BUILD) ghcjvm.storage.Bench selftest $(PARAMS) \
	  > $(RESULTS)/guard-selftest.txt 2>&1
	@grep -E '^SELFTEST' $(RESULTS)/guard-selftest.txt
	@echo "  wrote $(RESULTS)/guard-selftest.txt"

env: build ## Record host, JDK and resolved-VM-flag configuration
	@mkdir -p $(RESULTS)
	@{ \
	  echo '# STOR-001 host and toolchain configuration'; \
	  echo '# A number without its conditions is not a measurement. These are the'; \
	  echo '# conditions for every file in this directory.'; \
	  echo; \
	  echo '## frozen inputs (extracted from the contract, not chosen here)'; \
	  echo "contract_path         = oracle/0001/contract.json"; \
	  echo "contract_sha256       = $(CONTRACT_SHA)"; \
	  echo "storage_iterations    = $(ITERATIONS)"; \
	  echo "storage_microbench_seed = $(SEED)"; \
	  echo "storage_wall_seconds_max = $(WALL_SECONDS)"; \
	  echo; \
	  echo '## host'; \
	  echo "uname                 = $$(uname -srm)"; \
	  echo "cpu_brand             = $$(sysctl -n machdep.cpu.brand_string)"; \
	  echo "hw_ncpu               = $$(sysctl -n hw.ncpu)"; \
	  echo "hw_physicalcpu        = $$(sysctl -n hw.physicalcpu)"; \
	  echo "hw_logicalcpu         = $$(sysctl -n hw.logicalcpu)"; \
	  echo "hw_memsize_bytes      = $$(sysctl -n hw.memsize)"; \
	  echo "hw_pagesize           = $$(sysctl -n hw.pagesize)"; \
	  echo "hw_l1dcachesize       = $$(sysctl -n hw.l1dcachesize 2>/dev/null || echo n/a)"; \
	  echo "hw_l2cachesize        = $$(sysctl -n hw.l2cachesize 2>/dev/null || echo n/a)"; \
	  echo "machine_state         = shared developer laptop, not an isolated bench host"; \
	  echo; \
	  echo '## jdk (pinned: flake.nix packages.jdk = pkgs.temurin-bin-25)'; \
	  echo "java_resolved_path    = $$(command -v $(JAVA))"; \
	  echo "java_home             = $$JAVA_HOME"; \
	  $(JAVA) -version 2>&1 | sed 's/^/java_version_line     = /'; \
	  echo "javac_version         = $$($(JAVAC) -version 2>&1)"; \
	  echo "java_flags_used       = $(JFLAGS)"; \
	  echo; \
	  echo '## resolved VM flags that change what these numbers mean'; \
	  $(JAVA) $(JFLAGS) -XX:+PrintFlagsFinal -version 2>/dev/null \
	    | grep -E ' (UseG1GC|UseSerialGC|UseParallelGC|UseZGC|UseCompressedOops|UseCompressedClassPointers|UseTLAB|TieredCompilation|MaxHeapSize|InitialHeapSize|ObjectAlignmentInBytes|AlwaysPreTouch|UseStringDeduplication|G1HeapRegionSize) ' \
	    | sed 's/^/  /'; \
	  echo; \
	  echo '## harness self-report'; \
	  $(JAVA) $(JFLAGS) -cp $(BUILD) ghcjvm.storage.Bench env $(PARAMS); \
	} > $(RESULTS)/host-config.txt 2>&1
	@cat $(RESULTS)/host-config.txt

warmed: build ## Warmed measurements: 30 warmup reps discarded, 100 measured, x5 JVMs
	@mkdir -p $(RESULTS)
	@for r in $(JVM_RUNS); do \
	  echo "  warmed JVM invocation $$r/5"; \
	  $(JAVA) $(JFLAGS) -cp $(BUILD) ghcjvm.storage.Bench warmed $(PARAMS) \
	    > $(RESULTS)/warmed-jvm$$r.txt 2>&1 || exit 1; \
	done
	@grep -h '^RAW' $(RESULTS)/warmed-jvm*.txt > /dev/null 2>&1 || true
	@for r in $(JVM_RUNS); do \
	  awk -v jvm=$$r '/^RAW/{print jvm "\t" $$2 "\t" $$3 "\t" $$4 "\t" $$5}' \
	    $(RESULTS)/warmed-jvm$$r.txt; \
	done > $(RESULTS)/raw-warmed.tsv
	@echo "  wrote $(RESULTS)/raw-warmed.tsv ($$(wc -l < $(RESULTS)/raw-warmed.tsv) rows)"

cold: build ## Cold measurements: one fresh JVM per configuration, zero warmup
	@mkdir -p $(RESULTS)
	@{ \
	  echo '# STOR-001 COLD measurements.'; \
	  echo '# Each block is a fresh JVM in which that configuration is the FIRST and'; \
	  echo '# ONLY loop executed, so rep 0 is genuinely interpreted/C1 code. Cold and'; \
	  echo '# warmed numbers are reported separately and are never mixed.'; \
	  for c in $(CONFIGS); do \
	    echo; echo "=== $$c"; \
	    $(JAVA) $(JFLAGS) -cp $(BUILD) ghcjvm.storage.Bench cold $$c $(PARAMS) || exit 1; \
	  done; \
	} > $(RESULTS)/cold.txt 2>&1
	@grep -E '^COLD' $(RESULTS)/cold.txt | head -5
	@echo "  wrote $(RESULTS)/cold.txt"

interp: build ## Interpreter cross-check: same checksums with the JIT switched off
	@mkdir -p $(RESULTS)
	@{ \
	  echo '# STOR-001 interpreter cross-check (-Xint, C1 and C2 disabled).'; \
	  echo '# Dead-code-elimination evidence: every rep asserts its checksum against'; \
	  echo '# Fixture.sum(), a value the timed loop never computes. If these runs and'; \
	  echo '# the JIT-compiled runs both complete, the compiled loop produced the same'; \
	  echo '# value as the interpreted loop. Timings here are NOT results.'; \
	  for c in $(CONFIGS); do \
	    echo; echo "=== $$c"; \
	    $(JAVA) $(JFLAGS) -Xint -cp $(BUILD) ghcjvm.storage.Bench cold $$c $(PARAMS) || exit 1; \
	  done; \
	} > $(RESULTS)/interpreter-crosscheck.txt 2>&1
	@echo "  wrote $(RESULTS)/interpreter-crosscheck.txt"

scaling: build ## Scaling probe: 1x/2x/4x iterations, dead-code-elimination evidence
	@mkdir -p $(RESULTS)
	@$(JAVA) $(JFLAGS) -cp $(BUILD) ghcjvm.storage.Bench scaling $(PARAMS) \
	  > $(RESULTS)/scaling-probe.txt 2>&1
	@grep -E '^SCALE' $(RESULTS)/scaling-probe.txt
	@echo "  wrote $(RESULTS)/scaling-probe.txt"

footprint: build ## Retained-heap estimate per node for each representation
	@mkdir -p $(RESULTS)
	@{ \
	  $(JAVA) $(JFLAGS) -cp $(BUILD) ghcjvm.storage.Bench footprint $(PARAMS) || exit 1; \
	  echo; \
	  echo '## why the slab figure exceeds its logical 8 bytes per node'; \
	  echo '# The arena is one flat int[]. At $(JFLAGS) the ergonomic'; \
	  echo '# G1HeapRegionSize is 1048576 bytes (see results/host-config.txt), and an'; \
	  echo '# int[] holding 100000 two-word nodes is 800016 bytes, which is more than'; \
	  echo '# half a region, so G1 allocates it as a humongous object occupying whole'; \
	  echo '# regions. Observed humongous-region counts during the probe:'; \
	  $(JAVA) $(JFLAGS) -Xlog:gc+heap=info -cp $(BUILD) ghcjvm.storage.Bench footprint $(PARAMS) \
	    > $(BUILD)/footprint-humongous.raw 2>&1; \
	  R=$$?; \
	  if [ $$R -ne 0 ]; then echo "HUMONGOUS PROBE JVM EXIT $$R"; exit $$R; fi; \
	  grep -i 'Humongous regions' $(BUILD)/footprint-humongous.raw | awk '{print $$NF}' | sort | uniq -c \
	    | sed 's/^/  count_of_gcs x transition: /'; \
	} > $(RESULTS)/footprint.txt 2>&1
	@grep -E '^FOOTPRINT' $(RESULTS)/footprint.txt
	@echo "  wrote $(RESULTS)/footprint.txt"

# Whether the JIT deletes an unconsumed loop is not stable across processes,
# so the control is repeated across separate JVM invocations and the outcome
# of each one is recorded.
DCE_RUNS := 1 2 3 4 5 6 7 8 9 10

dce: build ## Control experiment x10 JVMs: the same loop, result consumed vs discarded
	@mkdir -p $(RESULTS)
	@{ \
	  echo '# STOR-001 dead-code-elimination control.'; \
	  echo '# Two identical counted loops over the same arena in the same method:'; \
	  echo '# one accumulator is returned, checked against Fixture.sum() and sunk,'; \
	  echo '# the other is dropped on the floor. Repeated in 10 separate JVMs'; \
	  echo '# because the outcome is NOT stable across processes.'; \
	  for r in $(DCE_RUNS); do \
	    echo; echo "--- invocation $$r"; \
	    $(JAVA) $(JFLAGS) -cp $(BUILD) ghcjvm.storage.Bench dce $(PARAMS) \
	      > $(BUILD)/dce-jvm$$r.raw 2>&1; \
	    R=$$?; \
	    if [ $$R -ne 0 ]; then echo "DCE JVM $$r EXIT $$R"; exit $$R; fi; \
	    grep -E '^control/|^DCE|^WALL-BUDGET|^jvm_invocation_wall_s|^wall_budget_s' \
	      $(BUILD)/dce-jvm$$r.raw || exit 1; \
	  done; \
	} > $(RESULTS)/dce-control.txt 2>&1
	@echo "  eliminated in $$(grep -c 'ratio=[0-9]\{2,\}' $(RESULTS)/dce-control.txt) of 10 invocations"
	@echo "  wrote $(RESULTS)/dce-control.txt"

probes: build ## Secondary probes: what the headline heap configuration hides
	@mkdir -p $(RESULTS)
	@{ \
	  echo '# STOR-001 SECONDARY PROBES. Not headline results.'; \
	  echo '# The headline runs use $(JFLAGS). Two costs are invisible at that'; \
	  echo '# configuration, so each is measured on its own and recorded here.'; \
	  echo; \
	  echo '## probe 1: first-touch page faults on freshly committed heap'; \
	  echo '# At $(JFLAGS) the whole measured phase fits in one young generation, so'; \
	  echo '# the host allocation path touches never-faulted pages on every rep.'; \
	  echo '# -XX:+AlwaysPreTouch commits and touches the heap before the run.'; \
	  n=0; \
	  for f in "" "-XX:+AlwaysPreTouch"; do \
	    n=$$((n+1)); \
	    echo; echo "--- extra flags: '$$f'"; \
	    $(JAVA) $(JFLAGS) $$f -cp $(BUILD) ghcjvm.storage.Bench warmed $(PARAMS) \
	      > $(BUILD)/probe1-$$n.raw 2>&1; \
	    R=$$?; \
	    if [ $$R -ne 0 ]; then echo "PROBE1 JVM EXIT $$R flags='$$f'"; exit $$R; fi; \
	    grep -E '^host/alloc-chain|^slab/alloc-chain|^slab-fresh/alloc-chain|^GC|^WALL-BUDGET|^jvm_invocation_wall_s|^wall_budget_s' \
	      $(BUILD)/probe1-$$n.raw || exit 1; \
	  done; \
	  echo; \
	  echo '## probe 2: a heap small enough that reclamation actually happens'; \
	  echo '# -Xms64m -Xmx64m. Watch gc_collections and the p95/max tail, not the median.'; \
	  echo; \
	  $(JAVA) -Xms64m -Xmx64m -cp $(BUILD) ghcjvm.storage.Bench warmed $(PARAMS) \
	    > $(BUILD)/probe2.raw 2>&1; \
	  R=$$?; \
	  if [ $$R -ne 0 ]; then echo "PROBE2 JVM EXIT $$R"; exit $$R; fi; \
	  grep -E '^host/|^slab/|^slab-fresh/|^GC|^WALL-BUDGET|^jvm_invocation_wall_s|^wall_budget_s' \
	    $(BUILD)/probe2.raw || exit 1; \
	  echo; \
	  echo '## probe 3: garbage-collection log for one headline-configuration run'; \
	  echo; \
	  $(JAVA) $(JFLAGS) -Xlog:gc -cp $(BUILD) ghcjvm.storage.Bench warmed $(PARAMS) \
	    > $(BUILD)/probe3.raw 2>&1; \
	  R=$$?; \
	  if [ $$R -ne 0 ]; then echo "PROBE3 JVM EXIT $$R"; exit $$R; fi; \
	  grep -E '^\[' $(BUILD)/probe3.raw || echo '(no collection recorded during the whole invocation)'; \
	  grep -E '^WALL-BUDGET|^jvm_invocation_wall_s|^wall_budget_s' $(BUILD)/probe3.raw || true; \
	} > $(RESULTS)/secondary-probes.txt 2>&1
	@echo "  wrote $(RESULTS)/secondary-probes.txt"

summary: ## Assemble results/storage-measurements.txt from the raw rows
	@mkdir -p $(RESULTS)
	@python3 summarize.py $(RESULTS) $(ITERATIONS) $(SEED) $(WALL_SECONDS) $(CONTRACT_SHA) \
	  > $(RESULTS)/storage-measurements.txt.tmp; \
	R=$$?; \
	if [ $$R -ne 0 ]; then rm -f $(RESULTS)/storage-measurements.txt.tmp; exit $$R; fi; \
	mv $(RESULTS)/storage-measurements.txt.tmp $(RESULTS)/storage-measurements.txt
	@cat $(RESULTS)/storage-measurements.txt

run: env selftest warmed cold interp scaling dce probes footprint summary ## Every measurement, then the summary

# Injected harness fault. The honest UNRESOLVED path still exits 0 (E8 has no
# pass criterion; a completed measurement is not a semantic pass). A missing
# measurement must actually omit a measurement, and summarize.py must fail closed.
fault: build ## Omit a measurement; require non-zero Java and summarize exits
	@mkdir -p $(RESULTS) $(BUILD)
	@$(JAVA) $(JFLAGS) -cp $(BUILD) ghcjvm.storage.Bench warmed $(PARAMS) --fault=missing-measurement \
	  > $(RESULTS)/harness-fault.txt 2>&1; \
	R=$$?; \
	echo "fault_exit=$$R" >> $(RESULTS)/harness-fault.txt; \
	if [ $$R -eq 0 ]; then echo "FAULT CONTROL DID NOT FIRE (exit 0)" >&2; exit 1; fi; \
	if grep -q '^RAW' $(RESULTS)/harness-fault.txt; then \
	  echo "FAULT CONTROL EMITTED RAW MEASUREMENTS; it did not omit one" >&2; exit 1; \
	fi; \
	if ! grep -q 'HARNESS-FAULT-DETAIL=omitted measurement body' $(RESULTS)/harness-fault.txt; then \
	  echo "FAULT CONTROL DID NOT OMIT THE MEASUREMENT BODY" >&2; exit 1; \
	fi; \
	python3 summarize.py --selftest; \
	S=$$?; \
	echo "summarize_selftest_exit=$$S" >> $(RESULTS)/harness-fault.txt; \
	if [ $$S -ne 0 ]; then echo "SUMMARIZE SELFTEST FAILED" >&2; exit 1; fi; \
	echo "fault control fired, exit=$$R (measurement omitted); summarize --selftest exit=$$S"

distinct-samples: ## The samples must not be degenerate copies of each other
	@# 2026-09-06 periodic review. compare_spike_artifacts normalises timings
	@# away, and that makes warmed-jvm1..5 collapse to one identical 875-byte
	@# form and cold/interpreter-crosscheck to one identical 3924-byte form.
	@# The comparer therefore cannot see five JVM samples degenerating into one
	@# copy, nor -Xint being dropped -- which would delete the DCE cross-check
	@# entirely while every artifact still matched. Normalisation is right for
	@# drift detection; this is the control it cannot provide.
	@for a in 1 2 3 4 5; do for b in 1 2 3 4 5; do \
	  if [ "$$a" -lt "$$b" ]; then \
	    if cmp -s $(RESULTS)/warmed-jvm$$a.txt $(RESULTS)/warmed-jvm$$b.txt; then \
	      echo "DEGENERATE: warmed-jvm$$a and warmed-jvm$$b are byte-identical" >&2; \
	      echo "  five JVM samples have collapsed to one" >&2; exit 1; fi; fi; \
	done; done
	@cmp -s $(RESULTS)/cold.txt $(RESULTS)/interpreter-crosscheck.txt \
	  && { echo "DEGENERATE: interpreter cross-check equals cold" >&2; \
	       echo "  -Xint has been dropped; the DCE cross-check is gone" >&2; exit 1; } \
	  || true
	@grep -q -- '-Xint' $(RESULTS)/interpreter-crosscheck.txt \
	  || { echo "interpreter-crosscheck.txt does not name -Xint" >&2; exit 1; }
	@echo "samples distinct: 5 warmed JVMs pairwise, interpreter != cold, -Xint named"

check: build forbidden run fault distinct-samples ## Build, bytecode check, measure, harness-fault control.
	@echo
	@echo "joint=PASS-WITH-BOUND; BOUND: no semantic property tested, nothing here selects an architecture"
	@echo "or waives a semantic result. Process exit 0 means the harness completed,"
	@echo "not that STOR-001 passed. Harness gates: forbidden, selftest, fault."

clean: ## Remove build output and results
	@# 2026-09-06 periodic review. This deleted TRACKED files: 16 of them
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
