<!-- Read-only adversarial review, area 08: build / supervision infrastructure -->
# 08 — Build and supervision infrastructure: adversarial review

Repository: `/Users/angerman/Projects/zw3rk/jvm-ghc` @ `4b33af2d` (master), Darwin 25.5.0.
Method: reading only. No repository writes, no git mutations, no builds, no network.
Every claim below is labelled FACT (quoted code or observed command output),
INFERENCE (derived from FACTs), or HYPOTHESIS (not established).

## (a) Summary and verdict

1. The supervision code is unusually *self-aware*: nearly every function carries a
   comment naming a past defect of exactly the class I was asked to hunt for.
2. But the strongest machinery is wired to the wrong caller. `run_agent.py` — the
   only production agent runner — uses the weak `client_pgid_only` path; the 4,500+
   line complete-tree/owned-lease machinery is reachable only from the retired
   Goal 0020 probe (FACT, IN-14).
3. The highest-severity finding is not subtle: `make clean` is `rm -rf .cache`, and
   25 registered Nix GC roots live under `.cache/` (FACT, IN-1). One documented
   target destroys the only protection on multi-hour oracle-GHC realizations.
4. Two live gates run unbounded subprocesses: `run_spike_gates.py` (inside
   `make ready`) has no timeout and passes the *unsanitized* environment (IN-2),
   and `procgroup.run` can block forever in `communicate()` after a kill (IN-3).
5. The Nix side is genuinely good: every fetch is hashed, no `builtins.fetch*`
   without a hash, no `__noChroot`, no `curl | sh`, no `shell=True` anywhere.
6. The one real impurity, `builtins.storePath` + `--impure` for the frontend, means
   the oracle GHC is a *local artefact*, not a derivable one — which is what makes
   IN-1 dangerous rather than merely untidy.
7. `resources.py` cannot fail, so budget rule 10 is unenforced; `.cache` is at
   179 GB against a documented 100 GiB hard cap for all worktrees (FACT, IN-9).
8. Bookkeeping: 100% of the last 200 commits touch `MANIFEST.json`; 10.6% of all
   changed diff lines are manifest/SHA256SUMS churn; 5% of commits are pure
   bookkeeping. The manifest detects nothing `git status` does not (IN-10).
9. Parallel module work is structurally impossible today: 8 gate targets each run
   `$(MAKE) frontend jvm`, and `jvm` starts with `rm -rf .build/jvm` (IN-11).
10. **Verdict: NOT READY for parallel multi-agent module work; two HIGH data-loss /
    resource findings (IN-1, IN-2) should be fixed before the next heavy run.**
    Nothing here falsifies an architectural invariant; all findings are process,
    supervision, or build-layout defects.

## (b) Findings

| ID | Sev | File:line | One-line claim | Confidence |
|---|---|---|---|---|
| IN-1 | HIGH | `Makefile:277-278` | `make clean` deletes 25 registered Nix GC roots, exposing irreplaceable oracle store paths to `nix-store --gc` | CONFIRMED-BY-READING |
| IN-2 | HIGH | `scripts/run_spike_gates.py:76,85` | `make ready` runs six spike builds with no timeout, no process-group isolation, and the full unsanitized environment | CONFIRMED-BY-READING |
| IN-3 | HIGH | `scripts/procgroup.py:23-30` | Post-kill `proc.communicate()` is unbounded: a setsid grandchild holding the pipe hangs the compile driver forever | CONFIRMED-BY-READING |
| IN-4 | HIGH | `scripts/supervise_nix_realization.py:302-306` | Nix-realization supervisor kills only the client pgid and queries `getpgid` first — daemon-side builders survive, and a reaped leader suppresses the kill entirely | CONFIRMED-BY-READING |
| IN-5 | MEDIUM | `scripts/agent_supervisor.py:83-95` | `_kill_one` falls back from `killpg` to `kill(pid)`, and escalates SIGTERM→SIGKILL after 200 ms | CONFIRMED-BY-READING |
| IN-6 | MEDIUM | `scripts/agent_supervisor.py:74-80` | The production runner's process cap counts only the child's process *group*; any `setsid` descendant escapes the cap and the cleanup proof | CONFIRMED-BY-READING |
| IN-7 | MEDIUM | `scripts/agent_leases.py:35-50` | `leases.json` is rewritten in place (truncate-then-write, no atomic rename), and a stale `active` lease 15 days past expiry is sitting in the file right now | CONFIRMED-BY-READING |
| IN-8 | MEDIUM | `scripts/run_agent.py:297-303` | On a denylist violation the runner runs `git checkout -- .` and `git clean -fd`, destroying the evidence of the violation it just detected | CONFIRMED-BY-READING |
| IN-9 | MEDIUM | `scripts/resources.py` (whole file) | `make resources` is a `df` plus eight static lines; it can never fail, so `RESOURCE-BUDGETS.md` is unenforced — `.cache` is 179 GB today | CONFIRMED-BY-READING |
| IN-10 | MEDIUM | `scripts/update_hashes.py:82-96` | MANIFEST/SHA256SUMS is a regenerable derivative of the working tree; it adds ~10.6% diff churn and detects nothing git does not | CONFIRMED-BY-READING |
| IN-11 | MEDIUM | `Makefile:155-156` + 12 sub-make sites | `jvm` does `rm -rf .build/jvm` and is invoked by 8 gate targets; `make -j` over gates is destructively racy | CONFIRMED-BY-READING |
| IN-12 | MEDIUM | `flake.nix:95-110`, `Makefile:153` | The dev shell does not provide `coreutils`, but `make frontend` depends on `timeout` | CONFIRMED-BY-READING |
| IN-13 | MEDIUM | `scripts/ghc_jvm.py:80-88` | `build_env()` returns `None` (= inherit everything) when `agent_env` cannot be imported: credential stripping fails open | CONFIRMED-BY-READING |
| IN-14 | MEDIUM | `scripts/run_agent.py:283-293` | The complete-tree / owned-lease supervision (≈4,500 lines) is unreachable from the production agent runner | CONFIRMED-BY-READING |
| IN-15 | MEDIUM | `scripts/jvm_sandbox.py:220-235`, `:172-176` | The generated-program sandbox skips group cleanup once the leader is reaped, and sets only `RLIMIT_CPU` — no address-space, file-size, or process cap | CONFIRMED-BY-READING |
| IN-16 | MEDIUM | `Makefile:104` / `scripts/verify_native_ghc_provenance.py:160-164` | `native-ghc-provenance` is not in `CHECKS`, and the subtree verifier returns clean when the manifest records no subtrees | CONFIRMED-BY-READING |
| IN-17 | LOW | `scripts/doctor.py:9-17` | `make doctor` prints `MISSING` and exits 0; it does not check `javac`/`java`/`jar`, which `make jvm` requires | CONFIRMED-BY-READING |
| IN-18 | LOW | `Makefile:4`, `Makefile:15` | `backend-tests` is the only real target absent from `.PHONY`, and it is in `CHECKS` | CONFIRMED-BY-READING |
| IN-19 | LOW | `scripts/verify_sources.py:73-79` | A no-op loop in `check_forbidden` that computes nothing | CONFIRMED-BY-READING |
| IN-20 | LOW | `scripts/run_agent.py:304-306,384-385` | `report_path` from the task JSON is honoured when absolute or `../`-relative; the runner writes outside the worktree | CONFIRMED-BY-READING |
| IN-21 | LOW | `scripts/agent_env.py:213-218` | `extra_deny` patterns from the task JSON are fed to `re.search` uncompiled and unvalidated | PLAUSIBLE |

---

### IN-1 (HIGH) — `make clean` destroys Nix GC roots

`Makefile:277-278` (FACT):

```make
clean: ## Remove only disposable local scaffold caches
	rm -rf .cache
```

Observed (FACT):

```
$ ls -l /nix/var/nix/gcroots/auto | grep -c "jvm-ghc/.cache"
25
$ ls -l /nix/var/nix/gcroots/auto | grep -c "jvm-ghc/.gcroots"
1
$ du -sh .cache
179G	.cache
```

`.cache/` holds 25 indirect GC roots, including `native-ghc`,
`native-ghc-c3-host-all-third-realization` (the store path bound in
`artifacts/native-ghc/manifest.json`), `cabal-install-317`,
`ghc-hackage-offline-tarballs`, and ~15 further oracle realizations.

**Failure scenario.** An agent reads the target's own doc string ("Remove only
disposable local scaffold caches"), runs `make clean` to free disk after a
resource warning, then any `nix-store --gc` (or a nix auto-GC) collects every
oracle realization except the single one rooted under `.gcroots/`. Rebuilding one
costs hours under a 14400 s supervised envelope, and per `flake.nix:93-101` the
`native-ghc` output "no longer evaluates to that path", so the *bound* oracle is
not rebuildable at all — only re-*captured*, with a new hash, invalidating
`artifacts/native-ghc/manifest.json` and every downstream gate.

**Fix.** Make `clean` refuse to remove anything that is a symlink into
`/nix/store`, or move the roots to `.gcroots/` (which `clean` does not touch) and
have `clean` delete only the plain directories under `.cache/`. Print the roots it
would orphan and require `CLEAN_GCROOTS=1`.

**Tests.** (−) `make -n clean` on a fixture tree containing a store symlink must
fail closed; (+) it removes a plain scratch directory; (boundary) a dangling
symlink into `/nix/store` is still refused.

---

### IN-2 (HIGH) — the spike gate inside `make ready` is unbounded and unsanitized

`scripts/run_spike_gates.py:74-85` (FACT):

```python
    env = os.environ.copy()
    env["SPIKE_ARTIFACT_DIR"] = str(dest.resolve())
    cmd = [os.environ.get("MAKE", "make"), "-C", str(spike), g]
    if name in ("ffi", "storage"):
        cmd.append(f"RESULTS={dest}")
    print(f"== {spike.relative_to(repo)}/ ({g}) artifacts->{dest}", flush=True)
    proc = subprocess.run(cmd, cwd=str(repo), env=env)
```

`Makefile:138` (FACT): `ready: spikes-build-check check review-status resources`.
The six gated spikes are `classfile deadlock ffi reachability stack storage`
(`GATE_TARGET`, `scripts/run_spike_gates.py:37-44`) — i.e. a deadlock spike, an FFI
spike and a JVM storage spike, each of which builds and *runs* native and JVM
programs.

Two defects in one call:

1. **No timeout, no `start_new_session`.** The global rule "Always put a
   wall-clock timeout on heavyweight local builds" and AGENTS.md rule 9 are both
   unmet here. A hung deadlock spike hangs `make ready` indefinitely with no
   no-output detection and no process-group cleanup. Contrast `Makefile:153`,
   which does wrap the frontend in `timeout 1200`.
2. **Full environment.** `os.environ.copy()` hands every variable — including
   anything `sanitize_env()` exists to strip — to a build that compiles and runs
   adversarial spike code. `SECURITY-AND-SUPPLY-CHAIN.md §2` requires stripping
   API keys, cloud credentials, SSH agents and model auth homes from
   *build/test* environments; this is a build/test environment.

**Failure scenario.** `make ready` is the completion gate for every goal. A
deadlock-spike regression that actually deadlocks converts the completion gate
from "red" into "never returns", and the operator's only signal is silence — the
exact "timeout/no output" class `FAILURE-CLASSIFICATION.md` says must be detected.

**Fix.** Route the spike `make` through `procgroup.run` (after IN-3) or
`agent_supervisor.run_supervised` with a per-spike wall cap and no-output cap, and
build the child env from `agent_env.sanitize_env()` plus the two explicit
`SPIKE_ARTIFACT_DIR`/`RESULTS` variables.

**Tests.** (−) a spike Makefile whose gate target sleeps past the cap must make
`run_spike_gates` exit non-zero and leave no descendant; (+) a fast spike still
passes; (boundary) a spike that forks a same-group sleeper and exits 0 must still
be reported as unclean.

---

### IN-3 (HIGH) — `procgroup.run` can hang forever after the kill

`scripts/procgroup.py:19-31` (FACT):

```python
    with subprocess.Popen(argv, cwd=cwd, env=env, text=text, stdout=pipe, stderr=pipe,
                          start_new_session=True) as proc:
        try:
            out, err = proc.communicate(timeout=timeout)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            proc.communicate()
            raise
```

This is the timeout wrapper for the entire compile/oracle path:
`scripts/ghc_jvm.py:99`, `goal0005_expected.py:104`, `goal0006_expected.py:75`,
`goal0007_expected.py:75`, `goal0022_expected.py:49,54`,
`goal0005_determinism.py:148,203`, `goal0005_negative.py:69,116`,
`goal0005_bundles.py:50,57` (FACT, grep).

**Failure scenario.** `killpg(proc.pid, SIGKILL)` reaches only the child's own
process group. `ghc --make` spawns `clang` and the assembler in that group (the
docstring says so), but anything that calls `setsid()` — or is launched with
`start_new_session=True` by an intermediate, which is exactly what
`jvm_sandbox.launch` does at `scripts/jvm_sandbox.py:175-176` — leaves the group
while still holding the inherited stdout/stderr pipe write ends. The bare
`proc.communicate()` on line 29 then blocks with **no timeout**, so the timeout
path itself hangs. The caller never sees `TimeoutExpired`, `ghc_jvm.py` never
prints "timed out", and the gate stalls instead of failing.

Secondary: `communicate()` buffers both streams in memory with no cap. A runaway
generated program writing for the default 1800 s can exhaust RAM, which
`SECURITY-AND-SUPPLY-CHAIN.md §5` ("stdout/stderr/log bounds") forbids.
`jvm_sandbox._read` caps at 16 MiB per stream; `procgroup` does not.

**Fix.** Close the parent's pipe ends before the second `communicate()`, or give
it an explicit bounded timeout and treat expiry as a distinct
`cleanup-incomplete` outcome; add a byte cap to the reader.

**Tests.** (−) a child that forks a `setsid` grandchild inheriting stdout, then
sleeps past the timeout, must raise `TimeoutExpired` within `timeout + ε`;
(+) a normal timeout still raises and leaves no group member; (boundary) a child
producing more than the cap is truncated, not buffered.

---

### IN-4 (HIGH) — the Nix realization supervisor kills the wrong thing, twice

`scripts/supervise_nix_realization.py:299-307` (FACT):

```python
                log_event(f"killing pgid on {stop}")
                try:
                    os.killpg(os.getpgid(proc.pid), signal.SIGTERM)
                    sleep(10)
                    os.killpg(os.getpgid(proc.pid), signal.SIGKILL)
                except ProcessLookupError:
                    pass
                break
```

Two defects:

1. **`getpgid` before the kill.** The child was started with
   `start_new_session=True` (line 288), so `pgid == proc.pid` unconditionally and
   permanently — `os.killpg(proc.pid, …)` is always correct. Calling
   `os.getpgid(proc.pid)` *first* introduces a path where the leader has exited
   (or been reaped) between `proc.poll()` and this line, `getpgid` raises
   `ProcessLookupError`, the `except` swallows it and **nothing in the group is
   signalled at all**. This is the same defect class the repository already graded
   HIGH as R01 in `agent_supervisor.process_group_alive`
   (`scripts/agent_supervisor.py:148-168`), unrepaired here.
2. **Daemon-side builders are out of reach.** On a multi-user Nix install the
   actual GHC/Hadrian compiles run as children of `nix-daemon`, in root-owned
   process groups. Killing the client's group terminates the *client*, not the
   build. The repository knows this — `scripts/nix_tree_attribution.py` exists to
   attribute `nix-daemon` subtrees and `owned_process_group_lease.py` carries
   `prove_daemon_owned_process_tree_gone` — but the supervisor that is actually
   used for realizations (per Goal 0020's standing authorization in AGENTS.md
   rule 14) uses none of it.

**Failure scenario.** A wall-cap or no-output-cap fires at 14400 s / 3600 s; the
supervisor writes `outcome.json` with `stop_reason` set and exits; a serial,
`--cores 4` GHC build keeps running under the daemon for hours, outside all
accounting, while the operator believes the machine is idle and starts the next
attempt — two heavy builds against a documented cap of one.

**Fix.** Signal `proc.pid` directly. After the client dies, census daemon-owned
builders attributed to this `drv` (the attribution module already does this) and
either wait for them or record `cleanup_unproven` in `outcome.json`; do not report
a clean stop that was not observed.

**Tests.** (−) leader exits between poll and kill while a same-group child
survives → non-zero and `cleanup_unproven`; (+) normal cap fires and the group is
proven empty; (boundary) a daemon-owned builder still alive is recorded, not
silently ignored.

---

### IN-5 (MEDIUM) — `_kill_one` aims at a pid, and escalates in 200 ms

`scripts/agent_supervisor.py:83-95` (FACT):

```python
def _kill_one(pid: int, sig: int) -> None:
    for killer in (os.killpg, os.kill):
        try:
            killer(pid, sig)
            return
        except (ProcessLookupError, PermissionError, OSError):
            continue


def _kill_group(pid: int) -> None:
    _kill_one(pid, signal.SIGTERM)
    time.sleep(0.2)
    _kill_one(pid, signal.SIGKILL)
```

Two problems. (i) When `killpg` fails with `EPERM` (a group member owned by
another uid — routine when a build touched a daemon-owned process) the fallback
`os.kill(pid, sig)` aims a signal at a *pid*. The long comment at
`agent_supervisor.py:337-347` correctly names this as the mistake it was trying to
avoid, restructures the call order so the census happens before the reap — and
then leaves the fallback in place. After `proc.poll()` returns at line 274 the
leader is already reaped, so on the `EPERM` branch the pid may be recycled.
(ii) A 200 ms SIGTERM→SIGKILL window means no supervised child ever gets to run a
cleanup handler; a build interrupted at 200 ms can leave a partially written
output.

**Fix.** Drop the `os.kill` fallback — the whole API contract is "process group".
Make the grace period a parameter with a default of seconds, not milliseconds.

**Tests.** (−) `killpg` raising `PermissionError` must not send any `kill`;
(+) a child that traps SIGTERM and exits within the grace period exits cleanly and
is not SIGKILLed.

---

### IN-6 (MEDIUM) — the production process cap cannot see a `setsid` escape

`scripts/agent_supervisor.py:74-80` (FACT):

```python
def _descendant_count(pid: int) -> int:
    try:
        out = subprocess.check_output(["ps", "-o", "pid=", "-g", str(pid)], text=True)
    except (subprocess.CalledProcessError, FileNotFoundError):
        return 1
    pids = [line.strip() for line in out.splitlines() if line.strip()]
    return max(1, len(pids))
```

The function is named `_descendant_count` but `ps -g` selects by **process group**.
`run_agent.py:283-293` calls `run_supervised(...)` with no `cleanup_policy` and no
`process_cap_metric`, so `_validate_supervision_cleanup_policy` resolves to
`client_pgid_only` (`agent_supervisor.py:210-212`) and this is the metric in force
for every real agent run (FACT). A descendant that calls `setsid()` — every
nested `Popen(start_new_session=True)`, `nix build`'s daemon work, a daemonized
JVM — leaves the group and is invisible to both the cap and the
`group_cleanup_proven` census at `agent_supervisor.py:348-358`.

On Darwin there is no `/proc` and no cgroup, so a correct answer needs a
ppid-walk with start-time disambiguation. `scripts/nix_tree_attribution.py`
already implements exactly that (`BOUNDED_PS_IDENTITY = "pid=,ppid=,pgid=,uid=,lstart=,comm=,args="`,
line 17) — but only for the D9c probe (see IN-14).

**Fix.** Either rename the function to `_process_group_count` and state the bound
in `SupervisorResult`, or make `run_agent.py` request `complete_tree` with a
ppid-walk observer built from the existing attribution module.

**Tests.** (−) a child that `setsid`s 30 grandchildren under a `max_processes=12`
budget must trip `process-cap`; (+) an in-group fan-out still trips it.

---

### IN-7 (MEDIUM) — lease file: non-atomic rewrite, and stale `active` leases

`scripts/agent_leases.py:39-50` (FACT):

```python
    with path.open("r+", encoding="utf-8") as handle:
        if fcntl is not None:
            fcntl.flock(handle.fileno(), fcntl.LOCK_EX)
        data = json.loads(handle.read() or '{"schema_version":1,"leases":[]}')
        if data.get("schema_version") != 1 or "leases" not in data:
            raise ValueError("invalid leases document")
        result = mutator(data)
        handle.seek(0)
        handle.truncate()
        handle.write(json.dumps(data, indent=2) + "\n")
        handle.flush()
        return result
```

The `flock` is correct and the read-modify-write is properly serialized. Three
residual defects:

1. **Truncate-then-write, in place.** A crash, `SIGKILL` from the supervisor, or a
   full disk between `truncate()` and `flush()` leaves a truncated or empty
   `leases.json`; every later `load_leases` then raises `ValueError`, and
   `release()` cannot complete. The standard shape — write a sibling temp file and
   `os.replace` — is not used. There is also no `os.fsync`.
2. **`save_leases` (lines 61-63) bypasses the lock entirely**, writing with a plain
   `write_text`. Any caller of that function races every `_locked_read_write`.
3. **Stale-lease recovery is expiry-only, and expiry is lazy.** Expired leases are
   marked only inside `acquire`'s mutator (lines 224-226). Observed now (FACT):

```
leases: 9   Counter({'completed': 8, 'active': 1})
active: [('0002-overlay', '2026-09-06T04:01:31+00:00')]
```

That lease expired 15 days ago and still reports `active` to `make agent-status`.
No pid or host is recorded in the lease record, so a crash between `acquire` and
the supervised launch is indistinguishable from a healthy long-running agent
except by wall-clock.

**Fix.** Atomic replace + fsync; delete or lock `save_leases`; record
`{pid, hostname, boot_id}` and treat a lease whose pid is gone as reclaimable;
sweep expiries in `load_leases`/`status`, not only in `acquire`.

**Tests.** (−) simulate a crash after `truncate` (patch `write` to raise) and
assert the file is still parseable; (+) an expired lease is reported expired by
`status` without an intervening `acquire`; (boundary) two concurrent `acquire`
calls on overlapping paths — one wins, the file stays valid.

---

### IN-8 (MEDIUM) — scope-violation handling destroys its own evidence

`scripts/run_agent.py:296-303` (FACT):

```python
        within, deny_ok, scope_files = classify_scope(files, task["allow_paths"], deny)
        if not deny_ok:
            subprocess.run(["git", "checkout", "--", "."], cwd=str(worktree), check=False)
            subprocess.run(
                ["git", "clean", "-fd", "--", *[p.rstrip("/") for p in deny]],
                cwd=str(worktree),
                check=False,
            )
```

`git checkout -- .` reverts **every** tracked modification in the worktree, not
only the denied ones, and `git clean -fd` deletes untracked files under the deny
prefixes. `MULTI-AGENT-ORCHESTRATION.md §8` classifies a scope violation as
non-retryable and requires the governor to "diagnose the cause"; `§6` requires the
governor to "inspect file list and denylist violations" and read every change.
After this runs there is nothing left to inspect but a list of path names in
`report.json`.

It is also a partial revert: denied *tracked* files are restored, denied
*untracked* files are deleted, allowed work is silently discarded, and the
`--force` is unqualified, so a clean also removes ignored-but-precious scratch.

**Fix.** Do not mutate the worktree. Freeze it (the protocol's word), record
`git diff` and `git status --porcelain` into `.agent-runs/<run>/` as evidence, and
let the governor decide. If reverting is genuinely wanted, do it after the
evidence capture and only for the denied paths.

**Tests.** (−) an agent that writes a denied path must leave the diff recoverable
from the run directory; (+) an in-scope run is untouched; (boundary) a denied
*untracked* file is preserved in evidence before any removal.

---

### IN-9 (MEDIUM) — budgets are documented, not enforced

`scripts/resources.py` is 33 lines: a `sysconf` memory read, one
`shutil.disk_usage(ROOT)`, and eight `print` statements ending in "See
docs/operations/RESOURCE-BUDGETS.md". It has no exit path other than 0 (FACT).
It is the last prerequisite of `ready` (`Makefile:138`), so `make ready` cannot go
red on a resource breach.

Observed against the documented caps (FACT):

```
$ du -sh .agent-runs .worktrees .cache .build agent-scratch
1.8G	.agent-runs
29G	.worktrees
179G	.cache
395M	.build
236M	agent-scratch
```

`RESOURCE-BUDGETS.md` sets "All active worktrees: soft 60 GiB / hard 100 GiB" and
"Goal evidence/logs: soft 5 GiB / hard 15 GiB". `.worktrees` at 29 GB is inside
its cap; `.agent-runs` at 1.8 GB is inside; `.cache` at 179 GB belongs to no
category and is measured by nothing. AGENTS.md rule 10 says "stop and investigate a
hard-cap breach" — no tool can detect one.

**Fix.** Make `resources.py` measure the named categories (`du` per tree, process
census, peak RSS of the project tree) against a machine-readable budget file, print
SOFT/HARD, and exit non-zero on a hard breach. Add a `.cache`/Nix-store row.

**Tests.** (+) a tree under the cap exits 0; (−) a fixture over the hard cap exits
non-zero naming the category; (boundary) an unreadable tree is reported as
unknown, not as zero.

---

### IN-10 (MEDIUM) — the integrity manifest is bookkeeping, not integrity

`scripts/update_hashes.py:82-96` regenerates `MANIFEST.json` and `SHA256SUMS` from
whatever is on disk under `git ls-files`. `scripts/validate_handoff.py:370-392`
re-hashes every one of those files and compares.

Measured (FACT):

```
tracked files: 10030;  manifest entries: 10005;  MANIFEST.json 2.28 MB; SHA256SUMS 1.61 MB
last 200 commits: 200/200 touch MANIFEST.json
pure-bookkeeping commits (only MANIFEST.json and/or SHA256SUMS): 10/200 (5.0%)
manifest+sums changed lines: 19,892 of 188,021 total (10.6%)
```

Three observations:

1. The manifest is *derived from the tree it validates* and regenerable by anyone
   who can edit the tree (`make hashes`). It cannot detect a deliberate change; it
   detects an accidental one, which `git status` already detects. Neither
   `MANIFEST.json` nor `SHA256SUMS` appears in `PROTECTED_PREFIXES`
   (`agent_leases.py:148-188`), so a delegated agent can be leased write access
   to them.
2. `SHA256SUMS` is **never verified against anything**. `validate_handoff.py`
   reads only `MANIFEST.json`; the only tests naming the root `SHA256SUMS` are
   `tests/foundation/test_manifest_excludes_lease_state.py:50` (checks
   `leases.json` is absent) and `tests/provenance/test_hi_semantic_diff.py:290`
   (FACT, grep). The two files agree today (I compared: 10005/10005 paths, 0
   digest mismatches) only because they are written by the same script.
3. Because 88% of tracked files are `oracle/` evidence (8,817 of 10,030), each
   evidence commit rewrites a 2.3 MB file — which is why the manifest is a
   *serializing* file: two agents cannot both commit without conflicting on it.

**Fix.** Either drop `SHA256SUMS`, or have `validate_handoff` verify it too. Split
the manifest per top-level directory (`oracle/MANIFEST.json`,
`scripts/MANIFEST.json`, …) so independent slices touch independent files. Better:
replace content hashing of tracked files with `git diff --quiet` + a hash of the
*commit tree*, and keep a content manifest only for the genuinely external
artefacts (`artifacts/native-ghc/manifest.json`, `sources/manifest.json`), where a
hash really does bind something git does not own.

**Tests.** (−) a `SHA256SUMS` line mutated without `MANIFEST.json` must fail
`make validate`; (+) a normal tree passes; (boundary) a file present in one and
absent from the other is named.

---

### IN-11 (MEDIUM) — the JVM build is non-incremental, repeated 8×, and parallel-hostile

`Makefile:155-165` (FACT, first 4 lines):

```make
jvm: ## Build the Goal 0022 runtime and compiler JARs under .build/jvm/ (javac --release 25 -Werror, deterministic)
	@rm -rf .build/jvm && mkdir -p .build/jvm/rts .build/jvm/compiler .build/jvm/rts-test
	@javac --release 25 -Xlint:all -Werror -d .build/jvm/rts $$(find jvm/rts/src -name '*.java' | LC_ALL=C sort)
	@javac --release 25 -Xlint:all -Werror -cp .build/jvm/rts -d .build/jvm/compiler $$(find jvm/compiler/src -name '*.java' | LC_ALL=C sort)
```

Facts: 62 Java files (46 rts, 7 compiler, 9 rts-test). `grep -c 'MAKE) --no-print-directory frontend jvm' Makefile` = **12**; eight of those
targets are in `CHECKS` (`goal0005-tests`, `goal0006`…`goal0011-tests`, `e2e`).

Consequences:

* **No incrementality by construction.** `rm -rf` precedes every build, so a
  one-line RTS edit recompiles all 46 classes; `make check` does that 8 times.
* **`make -j` is destructive, not merely inefficient.** Two gate targets running
  concurrently both `rm -rf .build/jvm` while the other's `javac` is writing into
  it. The result is not a slow build but a corrupt classpath and a nondeterministic
  failure. There is no `.NOTPARALLEL:` and nothing documents the hazard.
* **Not hermetic.** The JVM build lives entirely outside Nix (`grep javac nix/*.nix
  flake.nix` → no matches). `javac` is taken from `PATH` with no version
  assertion, and the JARs are covered by no manifest or hash. Determinism rests on
  `--date=2000-01-01T00:00:00Z`, `--no-manifest` and sorted entries — correct given
  a fixed `javac`, undefined across JDKs.
* `jvm/rts/test` is compiled by this target but has no JUnit and no runner of its
  own; the classes are executed ad hoc by seven Python tests (FACT, grep).

**Fix.** See section (e).

**Tests.** (−) `make -j4 goal0006-tests goal0007-tests` must not corrupt
`.build/jvm` (today: it can); (+) a no-op `make jvm` after a successful one does
no work; (boundary) a `javac` whose version differs from the pin fails closed.

---

### IN-12 (MEDIUM) — the dev shell does not provide `timeout`

`flake.nix:95-110` lists the dev shell packages (FACT): `git gnumake python312
python312Packages.jsonschema temurin-bin-25 haskell.compiler.ghc984 cabal-install
autoconf automake libtool pkg-config gmp ncurses zlib`. No `coreutils`.

`Makefile:153` (FACT): `timeout 1200 nix build --impure --offline …`.

On this host `timeout` resolves to
`/nix/store/0y55d4qc8fmdhmn3c890m0zbaksprycj-coreutils-9.11/bin/timeout` — from
the *ambient* profile, not the shell (FACT, `which timeout`). macOS ships no
`/usr/bin/timeout`. So `make frontend` depends on a tool the pinned environment
does not declare, which is AGENTS.md rule 1 ("No undeclared global … dependency").
It fails loudly rather than silently, which is why it has gone unnoticed.

Related, same class: `scripts/doctor.py` checks `git make python3 nix grok` and
not `javac`, `java`, `jar`, `otool` (used by `jvm_sandbox.native_inputs:146`) or
`sandbox-exec`.

**Fix.** Add `coreutils` to the dev shell; extend `doctor.py` to the full tool set
and make it exit non-zero (IN-17).

**Tests.** A shell-derivation test asserting `timeout`, `javac`, `jar`, `otool` all
resolve inside `${devShell}`.

---

### IN-13 (MEDIUM) — credential stripping fails open in the compile driver

`scripts/ghc_jvm.py:80-88` (FACT):

```python
def build_env() -> dict[str, str] | None:
    """The build steps' environment, with credential-shaped variables removed (scripts/agent_env.py).

    A copy of this script without agent_env.py beside it (the stub roots in
    tests/e2e) inherits the environment.
    """
    try:
        from agent_env import sanitize_env
    except ImportError:
        return None
```

`None` passed as `env` to `procgroup.run` → `Popen(env=None)` → **full inherited
environment**. The failure mode is chosen for the convenience of a test stub, and
it is the unsafe direction: the property "credentials are unavailable to build
steps" silently becomes false whenever the import path is not what was expected
(a copied script, a different `sys.path`, a packaged deployment).

Note the contrast with the rest of the file, which is careful: `agent_env.py`
itself is a well-built **allowlist** (`KEEP` + enumerated `KEEP_NIX_EXACT` +
`KEEP_LC_EXACT` + one narrow marker regex), with deny patterns evaluated first and
`NIX_CONFIG` explicitly excluded because it carries `access-tokens` in its *value*.
That is a better design than most credential filters. IN-13 is the one hole in it.

**Fix.** Raise on `ImportError` and give the test stub an explicit opt-out
(`GHC_JVM_UNSANITIZED_ENV=1`), or vendor a minimal filter as the fallback.

**Tests.** (−) with `agent_env` unimportable, `build_env()` must raise or return a
filtered dict — never `None`; (+) normal import filters a planted `FOO_API_KEY`.

---

### IN-14 (MEDIUM) — the strong supervision path is unreachable from production

`scripts/run_agent.py:283-293` (FACT):

```python
        result = run_supervised(
            argv=command,
            cwd=worktree,
            env=env,
            stdout_path=run_dir / "stdout.log",
            stderr_path=run_dir / "stderr.log",
            wall_seconds=budget["wall_seconds"],
            no_output_seconds=budget["no_output_seconds"],
            max_processes=budget["max_processes"],
            max_log_bytes=budget["max_log_bytes"],
        )
```

No `cleanup_policy`, no `process_cap_metric`, no `process_cap_observer`. Per
`agent_supervisor.py:210-212` and `:449-463` this dispatches to
`_run_supervised_client_pgid_only`.

The only caller of the stable path is `scripts/d9c_supervision_contract.py:540-560`
(`cleanup_policy = STABLE_OWNED_CLIENT_CLEANUP_POLICY`), reached from
`scripts/d9c_live_attribution_probe.py`, which runs only from
`make d9c-attribution-probe-run` and requires a hand-placed `AUTHORIZED` marker
plus `EVIDENCE_DIR` (`Makefile:57-62`) — while `make no-live-authorized-check`
fails if any such marker remains in the tree. So in ordinary operation it never
runs.

Scale of the unreached code (FACT, `wc -l`):

```
scripts/d9c_subprocess_budget.py       3214
scripts/d9c_live_attribution_probe.py  2210
scripts/owned_process_group_lease.py   1268
scripts/nix_tree_attribution.py        1251
scripts/d9c_probe_execution_preflight.py 709
scripts/d9c_supervision_contract.py     560
scripts/d9c_one_shot_execution_clearance.py 501
scripts/d9c_serial_gate_harness.py      295
scripts/d9c_daemon_disappearance.py     271
scripts/d9c_check_preservation.py       229
scripts/d9c_supervision_timeline.py      86
scripts/d9c_daemon_tree_disappearance.py 81
scripts/d9c_supervision_hard_split.py    57
                                 total ≈ 10,732
```

The quality of that code is high — kqueue `NOTE_EXIT` anchors, `lstart`-based pid
identity, a reaper with explicit claim tokens, SIGTERM-grace observation. It is
exactly what IN-4 and IN-6 need. It is simply not plugged in.

**Fix.** Either wire `run_agent.py` and `supervise_nix_realization.py` to the
complete-tree observer, or retire the D9c tree to `spikes/` and keep only the
attribution module. Continuing to maintain (and gate, and hash) 10.7k lines that
nothing calls is the costliest option.

**Tests.** A foundation test asserting the production runner's effective
`process_cap_metric`, so the choice is explicit rather than defaulted.

---

### IN-15 (MEDIUM) — generated-program sandbox: cleanup gap and missing rlimits

`scripts/jvm_sandbox.py:229-237` (FACT):

```python
    if proc.poll() is None:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
    proc.wait()
    proc.stdout.close()
    proc.stderr.close()
```

The guard is deliberate and well argued (recycled-pid safety, round C finding 5).
Its consequence is that once `_read` has reaped the leader via `proc.wait()`
(line 214), **no signal is sent at all**, so any surviving group member is left
running. Under the sandbox profile `(deny process-fork)` at line 126 makes that
unreachable — but `launch(sandbox=False)` and `omit={"fork"}` exist as documented
controls (docstring lines 26-28) and take that protection away. In those modes a
forked child survives the run and the temp dir is `rmtree`'d from under it.

`scripts/jvm_sandbox.py:172-176` (FACT):

```python
        def limits() -> None:
            resource.setrlimit(resource.RLIMIT_CPU, (cpu_seconds, cpu_seconds))

        proc = subprocess.Popen(args, cwd=work, env=env, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                stderr=subprocess.PIPE, start_new_session=True, preexec_fn=limits)
```

`SECURITY-AND-SUPPLY-CHAIN.md §5` requires "RSS/address-space and file-size
limits", a "process/descendant cap" and "stdout/stderr/log bounds". Present: CPU
(`RLIMIT_CPU`), output (16 MiB per stream), heap (`-Xmx1g`, `ghc_jvm.py:71`),
fork denial. Absent: `RLIMIT_AS`, `RLIMIT_FSIZE`, `RLIMIT_NPROC`. The module's own
docstring is honest about the last one ("No disk bound … a run may write there
until the filesystem is full"), which is the right way to declare a bound — but it
is still a gap against the policy, and the filesystem it can fill is the one
holding the 179 GB `.cache` and every worktree.

Also: `preexec_fn` is documented-unsafe in the presence of threads, and network
denial is real but **macOS-only** — `SANDBOX_EXEC = "/usr/bin/sandbox-exec"` means
a Linux run raises `FileNotFoundError` rather than running unsandboxed, which is
the correct fail direction and worth keeping.

**Fix.** Add `RLIMIT_AS`, `RLIMIT_FSIZE`, `RLIMIT_NPROC` in `limits()`; in
`_end_group`, when the leader is already reaped, still census the group (by pgid,
which is stable) and kill it if non-empty; prefer `process_group=` (3.11+) over
`preexec_fn`.

**Tests.** (−) `sandbox=False` control that forks a survivor must be reported
unclean; (−) a program writing 10 GB to `work/` must hit `RLIMIT_FSIZE`;
(+) a normal program is unaffected.

---

### IN-16 (MEDIUM) — the oracle binary bind is not in `make check`

`Makefile:104` (`CHECKS`) contains `native-ghc-recipe` and **not**
`native-ghc-provenance` (FACT). So `make check`/`make ready` run ~70 recipe test
modules about how the oracle *would* be built, and never verify that the oracle
binary on disk is the one `artifacts/native-ghc/manifest.json` binds — even though
`make frontend` builds against that store path on every gate run.

`scripts/verify_native_ghc_provenance.py:157-164` (FACT):

```python
def _verify_subtrees(manifest: dict) -> list[str]:
    """Hash each recorded subtree of the bound output against the manifest."""
    errors: list[str] = []
    repro = manifest.get("reproducibility") or {}
    subtrees = repro.get("subtree_sha256_sri") or {}
    out = manifest.get("nix_output_path")
    if not subtrees or not out:
        return errors
```

An absent `subtree_sha256_sri` returns *clean*. The comment above it says the
completion record claims the tripwire compares "binary_sha256 *and the subtree
hashes*"; deleting one manifest key silently reduces it to the binary alone. The
function should distinguish "no subtrees recorded" (a manifest defect) from "all
subtrees match".

Also `verify()` line 112 does `next(s for s in sources["sources"] if s["id"] == "ghc-src")`
with no default — a missing entry raises `StopIteration` instead of adding an error.

**Fix.** Add `native-ghc-provenance` to `CHECKS` (it is cheap: one file hash plus
`nix hash path` per subtree). Make an empty `subtree_sha256_sri` an error. Replace
the bare `next(...)` with a guarded lookup.

**Tests.** (−) a manifest with `reproducibility: {}` must fail; (−) a tampered
`bin/ghc` must fail `make check`, not only a hand-run script.

---

### IN-17 (LOW) — `make doctor` cannot fail

`scripts/doctor.py:9-17` (FACT):

```python
commands = ["git", "make", "python3", "nix", "grok"]
missing = []
for cmd in commands:
    path = shutil.which(cmd)
    print(f"{cmd:10} {path or 'MISSING'}")
    if path is None:
        missing.append(cmd)
```

`missing` is printed and then discarded; the script always exits 0. The required
workflow in AGENTS.md step 2 begins "Run `make doctor`" — a step that reports
nothing actionable to a machine. See also IN-12 for the missing tools.

**Fix.** `raise SystemExit(1)` when `missing`; extend the list to `javac java jar
otool sandbox-exec timeout`; print resolved versions for the pinned ones.

---

### IN-18 (LOW) — `backend-tests` is not `.PHONY`

`Makefile:4` declares 58 phony names; a parse of the file shows exactly one real
target absent from it (FACT):

```
targets NOT in .PHONY: ['backend-tests']
phony names with no rule: []
targets without ## doc: []
```

`backend-tests` is a member of `CHECKS` (`Makefile:103`). A file or directory
named `backend-tests` in the repo root would make it "up to date" and silently
skip the Goal 0004 suites. Everything else is correctly declared, and `make help`
covers 100% of real targets — that part is in good shape.

---

### IN-19 (LOW) — a loop that computes nothing

`scripts/verify_sources.py:73-79` (FACT):

```python
def check_forbidden(manifest: dict, errors: list[str]) -> None:
    forbidden = tuple(manifest["forbidden_origins"])
    blob = json.dumps(manifest)
    for origin in forbidden:
        if origin in blob:
            # The forbidden list itself contains the string; ignore that.
            continue
```

The first loop has no effect in either branch; `blob` exists only to feed it. The
real check is the second loop. Harmless, but it is the "condition compared to
itself" shape this repository has repeatedly graded as a defect signal elsewhere
(cf. `agent_leases.py:107-109`).

---

### IN-20 (LOW) — `report_path` is not confined to the worktree

`scripts/run_agent.py:304-306` and `:384-385` (FACT):

```python
        report_path = Path(task["report_path"])
        if not report_path.is_absolute():
            report_path = worktree / report_path
...
        if report_path.parent.exists() and report_path != run_dir / "report.json":
            report_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
```

An absolute `report_path`, or one containing `../`, is honoured and written. The
task manifest is governor-authored, so this is not an agent-controlled primitive
today; it becomes one the moment a task file is generated from a less trusted
source. There is no `resolve().relative_to(worktree)` containment check, unlike
`validate_handoff.py:290-294`, which does exactly that for Markdown links.

**Fix.** Resolve and require containment in `worktree`; reject otherwise.

---

### IN-21 (LOW) — unvalidated deny regexes from the task file

`scripts/agent_env.py:213-218` (FACT):

```python
def matches_deny(name: str, patterns: tuple[str, ...] | list[str]) -> bool:
    upper = name.upper()
    for pat in patterns:
        if re.search(pat.upper(), upper):
            return True
    return False
```

`patterns` includes `task["environment_deny_patterns"]` (`run_agent.py:279`),
uncompiled and unvalidated. A malformed pattern raises `re.error` inside env
construction (a crash before the lease is released along the normal path — the
`except Exception` at `run_agent.py:392` does release it, so the impact is a
confusing traceback, not a leaked lease). A catastrophic pattern is a small ReDoS
against a short input. Confidence PLAUSIBLE: I did not construct the failing case.

**Fix.** `re.compile` each pattern once at load, surfacing a bad pattern as a
task-validation error.

---

## (c) Bookkeeping overhead, quantified

**Commit classification, last 200 commits on `master`** (FACT, computed from
`git log -200 --name-only`):

| Class | Count | Share |
|---|---:|---:|
| code/test changes (any file outside records) | 150 | 75.0% |
| records/docs only (`goals/`, `state/`, `oracle/`, `docs/`, `handoff/`, `goal-prompts/`) | 40 | 20.0% |
| pure bookkeeping (only `MANIFEST.json` / `SHA256SUMS`) | 10 | 5.0% |
| **touching `MANIFEST.json`** | **200** | **100%** |

Average files changed per commit: 18.0.

The ten pure-bookkeeping commits are literally titled: *"Refresh handoff hashes for
Goal 0011 activation evidence."*, *"Re-pin the handoff manifest after the Goal 0009
freeze evidence."*, *"Re-pin handoff hashes after goal0006-tests Makefile
wiring."*, and so on.

**Diff-line share** (FACT, `git log -200 --numstat`):

```
manifest+sums lines changed: 19,892
other lines changed:        168,129
manifest share:                10.6%
```

**Lines of infrastructure vs product** (FACT, `wc -l` over `git ls-files`):

| Category | Lines |
|---|---:|
| `scripts/*.py` (supervision, integrity, gates, goal tooling) | 18,056 |
| `nix/*.py` (GHC-bootstrap determinism helpers) | 7,386 |
| **infrastructure subtotal** | **25,442** |
| `tests/provenance/` (216 files — Goal 0020 oracle bootstrap) | 56,229 |
| `tests/foundation/` (37 files) | 5,501 |
| `tests/goal0005/` (38 files) | 6,211 |
| `tests/goal0006…0011/` (7 files total) | 540 |
| `tests/e2e/`, `tests/docs/` | 1,478 |
| **tests subtotal** | **69,959** |
| `jvm/**.java` (RTS + compiler + test harnesses, 62 files) | 12,666 |
| `patches/ghc/*.py` (adapter/sentinel/jstg) | 12,036 |
| `backend/*.py` (Goal 0004 emitter) | 9,901 |
| `jstg2/*.py` (validator) | 3,340 |
| `frontend/` (Haskell) | 914 |
| **product subtotal** | **38,857** |

Ratios (INFERENCE): infrastructure + tests is 95,401 lines against 38,857 of
product, **2.46 : 1**. `tests/provenance/` alone (56,229 lines, 80.4% of all test
code) is larger than all product code combined, and it exists to certify the
bootstrap of the *oracle compiler*, which the flake now binds by
`builtins.storePath` rather than rebuilding. `nix/optp_out_stable.py` is 5,712
lines whose own docstring repeats "Not wired" for revisions 14 through 22 (FACT,
head of file), while the file *is* referenced live as `GHC_JVM_OPTP_HELPER`
(`nix/native-ghc.nix:145`) — so it is part-live, part-museum, and 100% of it is
hashed and gated on every `make check`.

Tracked-file distribution (FACT): `oracle/` is 8,817 of 10,030 tracked files
(87.9%), 6.8 MB. Every one of them is re-hashed by `make validate`, twice per
`make check` historically (the walk cost was 600 s before the `os.walk` prune
documented at `validate_handoff.py:70-87`; hashing itself is ~2.8 s).

## (d) Dead and unreferenced code

Method: for each `scripts/*.py` and `nix/*.py`, grep the whole repository
(excluding `.git`, `.worktrees`, `.agent-runs`, `__pycache__`, `.cache`, `.build`,
`MANIFEST.json`, `SHA256SUMS`) for the module stem, then classify the referrers.

**Truly unreferenced (no code, no test, no Makefile, no doc):**

| File | Lines | Note |
|---|---:|---|
| `scripts/goal0007_expected.py` | 141 | Mentioned only in `oracle/0007/evidence/**` logs. `diff` against `goal0006_expected.py` is four constants (`0006`→`0007`, category prefix `L`→`S`). Nothing imports or invokes it; `tests/goal0007/` does not reference it. |

**Referenced only by their own audit test (no production caller):**

| File | Lines | Only referrer |
|---|---:|---|
| `scripts/verify_supervisor_launch.py` | 251 | `tests/provenance/test_supervisor_launch_verification.py` (gated as `make supervisor-launch-check`) |
| `scripts/d9c_supervision_hard_split.py` | 57 | `tests/provenance/test_d9c_clearance_prep_105_75_180.py` |

**Referenced only by frozen evidence artefacts (no live caller at all):**

| File | Lines |
|---|---:|
| `scripts/d9c_check_preservation.py` | 229 |
| `scripts/d9c_serial_gate_harness.py` | 295 |
| `nix/paths_srchash_capture.py` | 337 |

**Reachable only from the retired D9c probe** (see IN-14) — not dead, but not
exercised in normal operation: `d9c_subprocess_budget.py` (3,214),
`d9c_live_attribution_probe.py` (2,210), `owned_process_group_lease.py` (1,268),
`nix_tree_attribution.py` (1,251), `d9c_probe_execution_preflight.py` (709),
`d9c_supervision_contract.py` (560), `d9c_one_shot_execution_clearance.py` (501),
`d9c_daemon_disappearance.py` (271), `d9c_supervision_timeline.py` (86),
`d9c_daemon_tree_disappearance.py` (81). **Subtotal ≈ 10,151 lines.**

**Dead-ish code inside live files:** `verify_sources.check_forbidden`'s first loop
(IN-19); `agent_supervisor.run_supervised`'s six-way `_STATUS_RANK` ordering, which
the file itself declares unexercised (`run_agent.py:145-155`).

**Totals (FACT):** strictly unreferenced **141 lines**; unreferenced-or-audit-only
**1,310 lines**; including the D9c island, **≈11,461 lines** of Python that no
routine command executes.

Also duplicated rather than dead: `goal0005_expected.py` (180),
`goal0006_expected.py` (141), `goal0007_expected.py` (141) and
`goal0022_expected.py` (97) are one parameterised script copied four times; goals
0008–0011 have test suites but no such script, so the pattern is already
inconsistent.

## (e) Proposal: a build layout that supports parallel module work

### The three things that serialize everything today

1. **One shared build directory.** `make jvm` = `rm -rf .build/jvm` + full javac
   (IN-11). Every gate target rebuilds it; two gates in parallel corrupt it.
2. **One global gate.** `make check` is a 27-target monolith taking (by the
   repository's own evidence logs) tens of minutes, and `make ready` adds six
   unbounded spike builds. An agent working on `jvm/rts` must run all of it.
3. **One bookkeeping file.** `MANIFEST.json` is rewritten by every commit
   (IN-10), so two agents always conflict on it even when their code does not.

### Proposal 1 — per-module build and test targets

Introduce module granularity with stable names and *disjoint output roots*:

```
make rts-build        -> .build/jvm/rts/      (jvm/rts/src)
make rts-test         -> runs jvm/rts/test harnesses + tests/rts/
make compiler-build   -> .build/jvm/compiler/ (jvm/compiler/src)
make compiler-test    -> tests/compiler/
make jstg-build       -> (validator is pure python; no build)
make jstg-test        -> jstg2 unit tests + fixture check
make frontend-build   -> .build/frontend      (nix)
make frontend-test    -> frontend smoke
make corpus-test GOAL=0006  -> one goal's differential corpus
```

Rules that make them composable:

* Each target writes only under its own `.build/<module>/` subtree, and never
  `rm -rf`s a sibling.
* Replace `rm -rf` + glob-javac with real dependency tracking. The cheapest honest
  version in plain make:
  `.build/jvm/rts/.stamp: $(shell find jvm/rts/src -name '*.java')` with the
  recipe compiling the whole module into a *temporary* directory and `mv`-ing it
  into place atomically. That keeps determinism (whole-module compile, sorted
  inputs) while making the target idempotent and safe under `-j`.
* Add `BUILD_ROOT ?= .build` so a worktree can point at its own root:
  `make BUILD_ROOT=$PWD/.build rts-test` in `.worktrees/<slice>` shares nothing
  with master. This alone removes most of the parallel hazard.
* Declare `.NOTPARALLEL:` for the aggregate targets until the above is true, so
  `make -j check` degrades to slow rather than wrong.

### Proposal 2 — a real JVM build under Nix

Today the JVM build is `javac` from `PATH` (IN-11), outside Nix, outside any hash.
Two viable shapes:

* **(a) Keep javac, move it into a derivation.** Add
  `nix/jvm-modules.nix` producing `ghc-jvm-rts` and `ghc-jvm-compiler` as separate
  derivations (`stdenvNoCC` + `temurin-bin-25`), each with the same
  `--release 25 -Xlint:all -Werror` flags and the same deterministic `jar`
  invocation. Benefits: the JDK is pinned by construction; outputs are content-
  addressed and cached, so the 8× rebuild in `make check` becomes 8 cache hits;
  `.build/jvm/*.jar` becomes a symlink to a store path that can be recorded in the
  provenance manifest. Cost: a `nix build` per edit (~seconds after the first),
  and an awkward inner loop for a developer editing one Java file.
* **(b) Gradle/Maven.** I would not. It adds a large dependency tree to pin, an
  opaque daemon that violates the process-supervision rules (the Gradle daemon is
  precisely the `setsid` grandchild IN-6 cannot see), and network-fetching
  defaults that conflict with the offline policy. Two modules and 62 files do not
  need it.

Recommendation: **(a)**, with a `make rts-build-fast` escape hatch that runs
`javac` directly into `$BUILD_ROOT` for the inner loop, and a CI/gate path that
uses the derivation. State plainly in USAGE.md which one a given gate used.

### Proposal 3 — per-module gates an agent can run in minutes

```
make gate-rts        = rts-build rts-test              + lint
make gate-compiler   = compiler-build compiler-test
make gate-jstg       = jstg-test
make gate-frontend   = frontend-build frontend-test
make gate-infra      = foundation-tests + supervisor/lease tests
make gate-records    = validate + goal-status-consistency + link check
make check           = every gate-* (unchanged meaning, now composed)
```

Each `gate-*` must (i) have no prerequisite outside its module, (ii) carry its own
wall-clock cap, (iii) be runnable from a worktree with `BUILD_ROOT` set. A task
manifest then names the gate the slice must pass, and the governor reruns only that
gate plus `make check` once at integration, instead of every agent paying for the
56,229-line provenance suite.

A concrete, cheap first step: move `tests/provenance/` behind
`make provenance-tests` and take it out of the default `check` (keeping it in
`ready` and in a nightly). By line count that is 80% of the test corpus, and it
certifies a bootstrap that is now bound by store path rather than rebuilt.

### Proposal 4 — stop serializing on one bookkeeping file

Options, cheapest first:

1. **Shard the manifest.** `MANIFEST.d/<top-level-dir>.json`, each covering one
   tracked subtree, plus a tiny root index listing the shards and their digests.
   `update_hashes.py` regenerates only shards whose subtree changed (it already
   has the `git ls-files` list to diff against). Two agents editing `jvm/` and
   `oracle/0012/` then touch different files. `validate_handoff.py` verifies all
   shards and the index. This keeps the current property set and removes the
   conflict.
2. **Narrow what is hashed.** Content hashing adds information only for files git
   does not already pin — i.e. external artefacts. Keep hashes for
   `artifacts/native-ghc/manifest.json`, `sources/manifest.json`,
   `profiles/initial-profile.json`, the `oracle/*/expected/` corpora and the
   frozen `oracle/*/corpus/` trees; for everything else assert
   `git status --porcelain` is empty and record the tree hash. The manifest shrinks
   from 10,005 entries to a few hundred, and `git` does the rest.
3. **Generate, never hand-edit, and commit in the same commit.** Already the
   practice; make it mechanical with a pre-commit hook so the 10 standalone
   "Refresh handoff hashes" commits disappear into the commits that caused them.
4. **Drop `SHA256SUMS`** (1.6 MB, verified by nothing — IN-10) or verify it.

### Proposal 5 — separate repositories: submodules or flake inputs?

Evaluated because the question was asked; my recommendation is *not yet*.

Candidate split: `ghc-jvm-rts` (jvm/), `ghc-jvm-frontend` (frontend/ + patches/ghc/),
`ghc-jvm-jstg` (jstg2/ + schemas/ + docs/spec/), `ghc-jvm-oracle`
(oracle/ + tests/provenance/ + nix/), and a thin superproject.

**Pros**

* Kills the manifest conflict structurally: each repo has its own manifest, and
  87.9% of tracked files (`oracle/`) stop churning the one the code lives in.
* Per-repo gates become the natural unit; an RTS agent clones ~13k lines instead of
  10,030 files.
* As **flake inputs**, each component gets a real version pin with a narHash, which
  fits the existing supply-chain policy better than a submodule SHA. JSTG ABI /
  RTS ABI compatibility claims (INV-COMP-003) would be expressed as input
  revisions, which is exactly what a compatibility claim is.
* Evidence trees (`oracle/`) could be pruned or shallow-cloned independently; they
  are 88% of the files and effectively write-once.

**Cons**

* **Atomic cross-cutting changes become impossible.** A JSTG schema change today
  touches `docs/spec/`, `jstg2/`, `patches/ghc/`, `jvm/compiler/` and
  `oracle/*/corpus/` in one reviewable commit. Split, that is a five-repo dance
  with an ordering constraint and a window where master is inconsistent — and
  AGENTS.md's "one architectural concern per commit" plus the single-governor
  integration model are built on atomicity.
* **The governor model assumes one history.** `review_status.py` counts commits
  since the last `review-*` tag; the 45/50-commit review rule, `goals/`,
  `state/goal-state.json` and the lease file are all single-repo constructs.
  Splitting means either five review cadences or a superproject cadence that does
  not see the real commit rate.
* **Flake inputs force a publish step.** A flake input must be fetchable by
  revision. With "Do not push" as a standing rule (AGENTS.md rule 13), inputs would
  have to be local `path:` or `git+file://` references — which reintroduces exactly
  the local-only, non-reproducible binding that already makes IN-1 dangerous.
* Submodules specifically: detached HEADs, a recurring "forgot to update the
  pointer" failure mode, and worse `git worktree` ergonomics — which this project
  depends on heavily (97 entries under `.worktrees/`).

**Verdict.** The pain being felt is *build-graph* pain and *bookkeeping-file* pain,
not *repository* pain. Proposals 1–4 address both without giving up atomic commits
or the single review cadence. Revisit a split only after (i) the module gates
exist and are genuinely independent, and (ii) pushing to a remote is allowed, at
which point `oracle/` (write-once, 88% of files, 6.8 MB) is the single best
candidate to extract first — as a flake input, not a submodule.

### Suggested order of work

1. `BUILD_ROOT` + atomic module outputs + `.NOTPARALLEL` on aggregates (removes the
   destructive race; small diff).
2. Timeout + sanitized env for `run_spike_gates.py` (IN-2); bounded second
   `communicate()` in `procgroup.py` (IN-3).
3. `make clean` refuses to orphan GC roots (IN-1).
4. Per-module `gate-*` targets; move `tests/provenance/` out of default `check`.
5. Shard the manifest; decide `SHA256SUMS`'s fate.
6. Decide the D9c island: wire it into `run_agent.py`/`supervise_nix_realization.py`
   or retire it (IN-14, IN-4, IN-6 all resolve together if it is wired).

## (f) Open questions

1. **Is `nix-store --gc` ever run on this host?** IN-1's severity depends on it. If
   GC is disabled entirely, IN-1 drops to MEDIUM; if a `nix-collect-garbage` is in
   any script or cron, it is CRITICAL. I did not inspect outside the repository.
2. **Can the bound oracle be re-derived at all?** `flake.nix:93-101` says
   `native-ghc` "no longer evaluates to that path". Is there a recorded `.drv` +
   input closure that reproduces `yvg3dxx4…`, or is the oracle a one-time capture?
   `artifacts/native-ghc/manifest.json` records `nix_derivation`, but I did not
   verify that derivation still evaluates from the current flake.
3. **What is `tests/provenance/`'s forward value?** 56,229 lines certifying a
   bootstrap that is now bound by store path. Is it retained as evidence (in which
   case it need not run on every `check`), or is a future re-bootstrap planned?
4. **Is `nix/optp_out_stable.py` live or archival?** Its docstring says "Not wired"
   for revisions 14–22; `nix/native-ghc.nix:145` exports it as
   `GHC_JVM_OPTP_HELPER`. Which revisions actually execute in the bound oracle's
   build?
5. **Why does the lease `0002-overlay` remain active 15 days past expiry?** Is the
   0002 overlay worktree still needed (project memory says the overlay GHC exists
   only there), and should a long-lived lease have an expiry at all?
6. **Was the D9c supervision path ever intended for `run_agent.py`?** If yes,
   IN-14 is an unfinished wiring task rather than over-engineering, and the fix is
   three keyword arguments.
7. **Does any host besides this one build the frontend?** If the project is
   single-host by design, several findings (IN-12, IN-1, the `--impure` binding)
   are accepted risks rather than defects — but that should be a written decision.
