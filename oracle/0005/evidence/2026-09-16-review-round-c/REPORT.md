<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round C, pin `f144bb09` (now `6cceccc9`)

Freeze §5's further round, owed because the round B2 dispositions were a source
commit made after round B2's pin. Coverage: **every** acceptance criterion,
AC1–AC9, since rounds A3 and B2 between them named all nine but neither covered
AC1, AC2, AC5, AC7 or §7.4 in depth. The reviewer was instructed to check each
round B2 disposition against the artifact rather than against its record.

A fresh read-only agent with the adversarial-reviewer role and the validated
task file beside this report (`task.json`). It made no edit, commit, stash or
push, spawned no agents, removed its worktree (`git worktree remove` rc 0, then
`prune`), and left the main tree unmodified.

**Pin note.** The round reviewed `f144bb09`. Its finding C-1 was that commit's
own `Goal-0005-Category:` trailer, and closing it required rewording the commit
message, on the operator's decision of 2026-09-16. The commit is therefore now
`6cceccc9`, with content byte-identical (`git diff` between the old and new tips
is empty) and the two operator commits above it replayed unchanged
(`7d06817a` → `add0ad2c`, `717e4402` → `b731feba`).
`refs/backup/pre-reword-f144bb09` keeps every original hash reachable.
`task.json` records `base_commit: f144bb09` as it was given to the reviewer and
is deliberately left as issued.

**Verdict as reported: CRITICAL 0, HIGH 1, MEDIUM 2, LOW 2, question 1**, bounded
by the coverage stated below. The HIGH restarts freeze §5 clause 1.

## Findings

### C-1 — HIGH — freeze §7.4 and §5; gates AC1, AC2, AC3, AC7, AC8, AC9

Freeze §7.4 requires a commit changing `jvm/`, `frontend/`, `jstg2/`,
`scripts/ghc_jvm.py`, `goal0005_classify.py` or `goal0005_audit.py` to carry one
or more `Goal-0005-Category:` trailers naming §7.2/§7.3 ids, or `none` with a
reason. `f144bb09` changes `jvm/rts/src/ghcjvm/rts/{Json,Linker}.java` and
`scripts/ghc_jvm.py`, and its trailer was `AC8` — an acceptance criterion,
neither a `[PN]\d{2}` id nor `none`. `make check` → `goal0005-tests` therefore
failed at the pin:

```
FAIL: test_this_repository_meets_the_order_rule
AssertionError: Lists differ: ["f144bb09: trailer names no id and is not 'none'"] != []
Ran 7 tests in 28.161s
FAILED (failures=1)
```

The other six subtests, including both controls, passed; no other commit in
`c25ab89c..f144bb09` failed.

Two aggravating facts the reviewer established. The trailer lives in the commit
message, so **no later commit can repair it** — `order_report` was re-run
against the then-HEAD, two commits past the pin, and reported the identical
single failure. And the commit message's own claim, *"`make check` exited 0 on
the staged tree … 27 suites, no failure of any kind"*, is true only of the
**staged** tree, where HEAD was still `22846923`: `order_report` scans
`base..HEAD`, so the instrument structurally could not observe the commit being
made. A green pre-commit gate does not certify the trailer of the commit it
gates.

Graded HIGH rather than MEDIUM because AC1, AC2, AC3, AC7 and AC8 each read
*pending gate at the final pin* and §5's stopping rule presupposes a green gate;
none can be satisfied while `make check` is durably red.

### C-2 — MEDIUM — AC8, freeze §8 and §2 (a declared bound overstates)

`scripts/jvm_sandbox.py` and `tests/goal0005/test_sandbox_reach.py` both said
content reads, listings, symlink reads and writes and a `..` write are all
denied. `file-read*` on `/` grants a **listing**, and the CoreServices subpath
grants content reads of an entire system subtree; both are outside the
program's inputs, so the sentence was false as written.

Reproduced under the shipped rule text: `ls /` printed all root entries and
`cat /System/Library/CoreServices/SystemVersion.plist` printed its contents
(build id, product version). Dropping only the `root` rule makes `ls /` produce
nothing, isolating the cause. `ls /Users` is denied, so the profile is enforced.

### C-3 — MEDIUM — AC8, freeze §8 and §2 (B2-2's repair claims more than it delivers)

The records said the host process table *is denied*. What is denied is the
JDK's `ProcessHandle.allProcesses()`. Under the same rule text `pgrep -f -l .`
still enumerated 790–820 processes with full command lines, including other
sessions' commands. Confinement of that same process is proven separately:
`pgrep -F /etc/hosts` returns `Operation not permitted` sandboxed against
`Invalid pid in file` unsandboxed.

Reproduced across four profile variants — shipped 811 pids; with
`(deny sysctl-read (sysctl-name-prefix "kern"))` 812; with `(deny sysctl-read)`
entirely 810; plus `(deny process-info*)` 817; unsandboxed 810–818. None of the
denies changes the count, so the open route is **not** the one the
`process-table` rule names. The real probe through `ghc_jvm.launch` printed
`processes=denied RuntimeException`, and unsandboxed `processes=ok count=811`.

Bounded below CRITICAL: the governing sandbox operation was not identified, and
no generated program can reach it — `Loader` confines generated classes to
`Object, String, Long, Integer, Double, Float, Math` plus `Code/Con/Fiber/Info`
and `Con$*`, and the native harness is oracle-GHC-compiled corpus Haskell. No
escape by a generated program or harness was demonstrated. The defect is in the
record and in an instrument whose control cannot distinguish "the profile denies
the process table" from "the JDK's API is denied".

### C-4 — LOW — AC6 (record stale at its own pin)

The AC6 row said **11** source commits post-date the determinism records.
Counting freeze §5's source paths over `c1092769..f144bb09` gives **12** — the
row omitted its own commit, which changes `jvm/`, `tests/goal0005/`,
`scripts/ghc_jvm.py` and `scripts/jvm_sandbox.py`. The substance (the rerun is
owed; `6509ac68` invalidated every JSTG digest) is unaffected.

### C-5 — LOW — AC8, §8 cleanup (found by reading, not reproduced by the reviewer)

`scripts/jvm_sandbox.py` reaps the child via `proc.wait()` on the normal-exit
path; `_end_group` then calls `os.killpg(proc.pid, SIGKILL)` on an already-reaped
pid, so a recycled pid would make the launcher signal an unrelated process
group. Pre-existing from `93a7a75c`, not introduced by the commit under review.

### C-6 — question — AC3

`test_stack.a_tail_loop` drops the `frames >= 1,000,000` assertion for a whole
program, at both levels and both modes, so a program that both recursed deeply
*and* contained a self-tail local known function would be excluded silently.
The reviewer could not re-measure without building the frontend.

## Dispositions the reviewer checked and found sound

- **B2-1 `-Xmx1g`** — verified working with a control that can fail: through
  `ghc_jvm.launch` with no `--jvm` option `maxMemoryMB=1024`, with
  `--jvm -Xmx4g` `4096`. `RUN_JVM_OPTIONS` is consumed only by `launch_argv`, so
  it reaches every JVM run and no build step.
- **B2-3 depth bound** — sound, and 128 is safe by structure, not only by
  measurement: a link manifest's nesting is bounded by its shape
  (`bindings→binding→refs→ref→id`, `statics→static_def→args→arg`), not by
  program size, so no corpus program can emit one past 128. The bound is applied
  only at `Linker.java`; `Reader.java` and `Codegen.java` keep the unbounded
  `Json.parse`, so the shared-parser mistake is genuinely fixed. The refusal path
  matches the launcher's documentation: `Json.Refused` → `Abi.EXIT_LOAD` = 5,
  with the manifest named. At exactly 128 the parse succeeds and fails on
  content, so the limit is where it says.
- **B2-4 `PYTHONHASHSEED`** — "no artifact producer is Python" holds: `jstg2` is
  validate-only, `ghc_jvm.py` sorts its document list, `update_hashes.py` sorts
  both its walks.
- **B2-6 and the counts** — all match: `test_sandbox.py` 17 tests,
  `test_sandbox_reach.py` 6, 69 positive and 33 negative programs with every
  §7.2 and §7.3 minimum met, 138 expected `.out`, 62 `.status`, 7 P11. Counted
  totals 68/31 and the uncounted three match this file.
- **B2-7** — the exclusion is a measured predicate with its own synthetic
  control in `test_local_loops.py`; see C-6 for the residual.

## What the round did not cover

No build was run — no frontend, no JARs, no corpus program (the host was under
heavy memory pressure). Read but not executed: the differential runner, the
negative runner, the classifier and audit over real documents, the stack, loop
and live-extent suites, AC4's `javap` scan, §12 bundle and replay, and the
determinism builds. **AC1's core claim — 69 programs compile, validate, verify
and match native at both levels — is unverified by this round.** AC5 was read
only; AC6's owed re-measurement remains owed; AC7 was read only, including the
N01/N02 `EXPECT` diagnostics; §7.1 well-formedness was read, not run; `mach*`
reach was not exercised. The compiler proper (`Codegen.java`, `Admission.java`,
`Primops.java`) was not reviewed line by line — only the paths the eight
dispositions touch, plus `Linker`, `Loader`, `Fiber`, `Dispatcher`, `Main`,
`Json`, `Abi`. The sandbox experiments used `/bin/ls`, `/bin/cat` and
`/usr/bin/pgrep`, not a generated program; macOS only, one host, one JDK. Gate
log `check-128-b2-detached2.log` is not in the tree and was not verified. The
two commits after the pin were not reviewed.

**Process deviation, disclosed by the reviewer:** it wrote throwaway sandbox
profiles to `/tmp/sbtest`, outside the task file's `allow_paths`, and removed
them. It did not write the task file's `report_path`, since the round prompt
made its final message the report; this file is that message, recorded by the
governor.
