# Goal 0005 review round B2, pin 22846923 — the reviewer's report (as returned)

Reviewer: a fresh read-only general-purpose agent with the validated task file
`task.json` in this directory and the adversarial-reviewer role, working from
the governor's round prompt at `22846923`. Range: `c25ab89c..22846923`, 42
commits, against round B's coverage: AC3, AC4, AC6, AC8, §12, AC9. Commits
since round A3's pin `e935e362`: exactly one, `22846923`, covered against every
acceptance criterion; both its instruments pass at the pin.

Verdict reported: CRITICAL 0, HIGH 0, MEDIUM 5, LOW 3, bounded by its coverage.

## Findings

### B2-1 MEDIUM — the `-Xmx1g` bound freeze §8 names is not applied by the sandbox
- Criterion: AC8, freeze §8 ("Bounds: `-Xmx1g`, a wall timeout, `RLIMIT_CPU`, an output cap enforced by the reader, and no child process"), and §12.
- Location: `scripts/ghc_jvm.py` `RUN_JVM_OPTIONS` (`-XX:-UsePerfData` and `-XX:ErrorFile=…` only), `launch_argv`, `run`, `reproduce` (passes `[]` for `jvm_opts`); `scripts/jvm_sandbox.py` `launch` adds no heap option.
- Input: the documented `python3 scripts/ghc_jvm.py run OUT/program.jar Module.entry N`, and every `bundle`/`replay`, so all of `make goal0005-bundles`.
- Observable: the JVM runs with the default maximum heap. Measured: 8192 MB on the shipped path against 1024 MB when `-Xmx1g` is passed. No instrument can observe it, because every one passes `--jvm -Xmx1g` itself (test_sandbox, test_stack, test_corpus_differential, test_state_and_extent, test_local_loops). The sandbox's "not covered" lists do not mention it.
- §12 consequence, separately reproduced: the bundle records and replays an argv without `-Xmx1g`, so a failure that depends on the bound would not reproduce from its bundle, although §12 requires the argv of every step.
- Smallest check: add `-Xmx1g` to `RUN_JVM_OPTIONS` (or to `jvm_sandbox.launch`) and assert in `test_sandbox.py` that a launch with `jvm_opts=[]` reports `maxMemory() <= 1 GiB`.
- Reproduced: yes.

### B2-2 MEDIUM — the profile allows `file-read-metadata` and `sysctl-read` globally
- Criterion: AC8, freeze §8, USAGE ("the JVM may read only the system, the JDK, the RTS JAR, the program JAR and its own fresh work directory").
- Location: `scripts/jvm_sandbox.py` rules `sysctl`, `mach`, `metadata`, `root` — none path-restricted. `tests/goal0005/SandboxProbe.java` tries read, write, bind, connect, exec and environment, but neither metadata nor the process table; the "not covered" lists name neither.
- Observable under the real profile, through the same `ghc_jvm.launch` a corpus program uses: `stat-outside=ok`, `exists-outside=ok`, `size-outside=ok`, `list-root=ok entries=23`, `process-list=ok processes=943`, `process-cmdlines=ok withCommandLine=609`, one example being another session's `git remote get-url origin`. Credentials are stripped from the environment; the process table is not.
- Genuinely denied, so the bound mostly holds: content reads outside, listing outside, read and write through a symlink, a directory symlink, and a `..` write into the run directory.
- `(allow mach*)` is unrestricted as a fact; the reviewer demonstrated no reach through it and inferred none.
- Smallest check: restrict `file-read-metadata` to the paths already allowed, scope or drop `sysctl-read` and `mach*` by drop-one measurement, and add metadata and `ProcessHandle.allProcesses()` attempts to the probe; if the allows are needed as they stand, name them in §8's "not covered" list.
- Reproduced: yes.

### B2-3 MEDIUM — the launcher's JSON reader recurses without a depth bound
- Severity: the reviewer considered HIGH (freeze §1 lists a `StackOverflowError` in the launcher and an undocumented exit status where a typed refusal is required) but graded MEDIUM because §1 qualifies that list with "on a well-formed input (§7.1)" and the input is a tampered JAR; it notes the grading is the governor's to revisit, and that N09 is exactly "tampered manifests".
- Criterion: AC3 (INV-STACK-005, ADR 0012 §4) and AC8/§7.3 N09.
- Location: `jvm/rts/src/ghcjvm/rts/Json.java` `value()`/`array()`/`object()` recurse with no depth counter, reached from `Linker` on every `*.link.json` via `Main`; `Main`'s `catch (StackOverflowError …)` wraps `Dispatcher.run` only, i.e. after linking.
- Input: a JAR whose `hs/main/X.link.json` is `[`×1,000,000 + `]`×1,000,000, which is canonical JSON.
- Observable: exit 1 with `java.lang.StackOverflowError at ghcjvm.rts.Json$Parser.array`. USAGE documents 0, 2, 3, 4, 5, 6, 7 and 128+N, not 1. The same happens through `ghc_jvm.py run`. Freeze §11 declares the compiler's depth bound; the launcher has none.
- Control: the same JAR with `[[[]]]` gives exit 5 and `load failed: … expected an object`.
- Smallest check: a depth counter in `Json.Parser.value()` throwing `Json.Refused` past a limit, plus a test asserting exit 5 with a named diagnostic.
- Reproduced: yes, directly and through the driver.

### B2-4 MEDIUM — the §10 `PYTHONHASHSEED` dimension does not reach any build step
- Criterion: AC6, freeze §10. Artifact consequence nil: no artifact-producing tool is Python, so the seed could not change a digest. The defect is that the instrument and its record claim a dimension they do not exercise where it would matter.
- Location: `scripts/goal0005_determinism.py` sets it on the driver process only; `scripts/ghc_jvm.py` runs every build step with `agent_env.sanitize_env()`, whose KEEP list omits it. The record claims it in the determinism README's dimension table; the script's "Not covered" does not mention it.
- Observable: `PYTHONHASHSEED: parent='7' child=None`, while `LC_ALL`, `TZ` and `TMPDIR` survive.
- Smallest check: add it to `agent_env.KEEP`, or state in the script's "not covered" that the seed reaches only the driver.
- Reproduced: yes.

### B2-5 MEDIUM — the AC6 row's staleness note names 3 commits; 12 source commits post-date the records
- Criterion: AC6, freeze §10. A refinement of periodic finding L5 and of AC6's pending rerun, so the verdict is honest but its stated scope is not; the reviewer notes the governor may grade it LOW.
- Observable: 12 source commits post-date the whole-corpus records, the one that matters being `6509ac68`, which changed the spec and the frontend so that every document carries an `interface` header. Every JSTG digest in the records is therefore of a document shape that no longer exists, and every JAR-entry digest comes from an older compiler. The corpus has grown from 98 to 102 programs, so "196 builds" no longer covers it.
- Smallest check: replace the three-commit list with the count and the fact that `6509ac68` changed the document format, so the rerun is a re-measurement, not a confirmation.
- Reproduced: yes.

### B2-6 LOW — AC-STATUS states 16 sandbox tests; there are 17
- `grep -c 'def test_' tests/goal0005/test_sandbox.py` gives 17. Every other count the reviewer checked in that file is right.

### B2-7 LOW — the depth runs never measure the depth they reach
- `tests/goal0005/test_stack.py` asserts `ARGS >= DEPTH` and nothing about the depth actually reached; `--stats` is used only for the loop programs, and the "not covered" list does not state the substitution. Measured `frames=1000001` for P08DeepProduct and P08SelfNonTail at ARGS 1,000,000 under `-Xss256k`, so depth is reached today; a lowering change that turned the recursion into a loop would leave the test green while it stopped testing depth. Smallest check: assert `frames >= DEPTH` from `--stats`.

### B2-8 LOW — no bound on what a run writes into its work directory
- Freeze §8's bound list names heap, wall clock, CPU, output cap and no child process; neither it nor the sandbox's "not covered" lists mention disk. A generated program can fill the filesystem inside the wall timeout, and `TMPDIR` points there. Found by reading.

## Verified sound, no finding
- AC6, the round's explicit question: the frontend's interface hashes are deterministic under the §10 dimensions including the unique flags. P12CrossCall at -O0, six builds across cwd, module order, TMPDIR, PYTHONHASHSEED, LC_ALL, TZ, umask and `-dinitial-unique`/`-dunique-increment`: all six `interface` headers equal, and every JSTG digest, JAR-entry digest and the JAR digest identical to build 0.
- §12: `bundle` and `replay` both exit 0 on P07TwoArgs at -O1; the bundle holds exactly the 11 required members and only that program's module; `test_bundle.py`'s controls are real.
- AC3: `Fiber.liveExtentViolation` and its high-water optimisation are sound by construction; `test_live_extent_scan.py` passes with its control; the dispatcher checks the extent on every CONTINUE; the launcher converts a host `StackOverflowError` in the dispatcher into a named fault.
- AC4: the allocation scanner is not vacuous — 9 of 9 and 7 of 7 `Code:` blocks recovered, with the control reporting P05MultiField's real allocations and P11Chained none.
- AC8 escape attempts: content read outside, listing outside, symlink read and write, a directory symlink, and a `..` write into the run directory are all denied; rule order is safe.
- AC9: freeze §5's pair holds — A3 ∪ B2 names all nine criteria, A3 covered `aa95f0fc..e935e362`, and B2 names and covers the one commit since A3's pin. `test_counted_corpus.py` and `test_order.py` pass at the pin, and the repository's counted totals match what AC-STATUS records.

## What the reviewer did not cover
`make check` and `make ready`. AC1, AC2, AC5, AC7 and §7.4 except where AC9 required reading their records. The full differential corpus, the classifier, the audit and the negative corpus. The compiler beyond `22846923`'s import-order change and the linker paths exercised. Eight Goal 0005 suites were read in full but not executed end to end. `make goal0005-heavy` was not rerun and no second clone was built. Only P12CrossCall at -O0 and 6 of 20 variations for determinism; only two of four P08 programs for depth, at -O0. `(allow mach*)` was not exercised. macOS only, one host, one JDK, one frontend build. Whether a semantic change exists that GHC's ABI hash does not record. MANIFEST and SHA256SUMS regeneration.

The reviewer made no edit, commit or stash; wrote nothing inside the repository; removed its worktree (`git worktree remove`, rc 0, then `git worktree prune`); and left no process running. Its probe sources are outside the repository and reference the removed worktree.
