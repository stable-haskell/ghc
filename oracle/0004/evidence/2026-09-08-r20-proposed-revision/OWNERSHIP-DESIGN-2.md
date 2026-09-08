<!-- SPDX-License-Identifier: Apache-2.0 -->
# Ownership and deadline, second design — PROPOSAL, UNREVIEWED

Replaces Part 1 of `OWNERSHIP-AND-DEADLINE-DESIGN.md`, whose group-anchor
mechanism was rejected. Part 2 rules 1-7 are retained and addressed in §4.

**Status: proposal only. Not reviewed, not implemented, not approved.** No
source has been changed on the strength of it. It is recorded here so an
independent reviewer can read it from a pin rather than from a transcript.

Produced by a read-only designer working from the two final reviews
(`ownership-design-review-2809f2dd.md`, `cleanup-review-1d4420eb.md`) at pin
`6dfb6cb7`. The verification notes marked **[verified]** are mine, made
against source and this machine, not the designer's claims.

---

## 0. A defect in the CURRENT source — **[verified against source]**

`run_bounded.py:reap_group` (284-311) destroys the only sound identity it
holds. `proc.wait(timeout=0.2)` inside the **TERM** loop (295) reaps the
leader. The leader is the session/group leader, so `pgid == pid`. Once
reaped, that pid is free for reuse, and a new process may `setsid()` — making
a genuinely different group with the same number — before the `SIGKILL` to
the *pgid* at line 303.

The reachable path: a TERM-resistant grandchild keeps the census non-empty
while the leader exits and is reaped, the loop runs out its grace, and the
KILL at 303 fires at a number whose meaning the function itself released.

**[verified]** Lines 284-311 read exactly as described. `reap_group` is also
called from the `Reaper` thread as `reap_group(pgid, None)` (338) while the
main path calls it with `proc` (471, 474, 485), so the concurrent-reap
hazard is real too.

This is the inverse of the mechanism below: the identity the design needs is
currently being discarded on the normal path.

---

## 1. Ownership

### The property (unchanged)

> Before any signal reaches process group *G*, it must be established that
> *G* is the group this attempt created — not a different group carrying the
> same numeric pgid.

### (a) Ownership follows from unreaped parenthood

Controller *C* forks *S* with `setsid()`, so `pgid(S) = pid(S) = L`. While
*C* has not reaped *S*:

1. pid `L` is not reusable — the kernel must be able to return *S*'s status;
2. a group with id `L` can only be created by the process whose pid is `L`
   (`setpgid` allows `pgid != pid` only for an existing group in the caller's
   session; `setsid` always uses the caller's pid). No new group `L` can
   appear while pid `L` is held;
3. every member of group `L` is a descendant of *S* — membership requires
   being in *S*'s session, sessions are inherited across `fork` and left only
   by `setsid`, and the session was created by *S*;
4. therefore `killpg(L, sig)` either reaches only launch descendants or fails
   `ESRCH`.

**Closes review finding 3 for the controller, structurally.** Finding 3 is
"the check at t1 does not hold at t2". Here there is no check: the zombie is
a kernel-held capability continuously held across every `killpg` *C* issues.
No `ps`, no token, no argv.

**It closes nothing for any external party.** *C*'s death dissolves the
capability — `launchd` adopts and reaps the orphan within milliseconds, so a
later reaper inherits exactly the untrustworthy number we started from.
Darwin has no `PR_SET_CHILD_SUBREAPER` and no way to acquire parenthood of a
process you did not fork, so the capability cannot be transferred.

Operational rules it imposes, each a way to lose the capability by accident:

* never signal a pgid after reaping its leader (§0 is this defect);
* `Popen.wait/poll`, `os.waitpid`, `os.wait` all reap — and so does
  `subprocess._cleanup()`, which CPython runs on **every new `Popen`
  construction** over abandoned `Popen` objects, so dropping the leader's
  reference silently reaps it later;
* never set `SIGCHLD` to `SIG_IGN`; never `wait(-1)`.

**[verified — and this changes the design]** The designer proposed
`os.waitid(P_PID, pid, WEXITED | WNOWAIT)` to learn the leader's status
without releasing the pid, flagging its availability as unverified. On this
machine, CPython **3.12.14 on darwin: `os.waitid` is absent**, while
`os.WNOWAIT`, `os.P_PID` and `os.WEXITED` are all present. So the preferred
primitive does not exist here and the declared fallback is mandatory:
`kill(pid, 0)` for liveness, with all reaping deferred until after the final
signal. Any implementation must not assume `waitid`.

### (b) In-group supervisor holding a controller-only pipe

The launched child is not the workload. It is a small supervisor *S* that
becomes session leader, holds the read end of a pipe whose only write end is
in *C*, and forks the workload *W* into its own group. When *C* dies for any
reason the last write end closes, *S* sees EOF, and *S* terminates its own
group from inside.

**Closes finding 3 completely for the post-controller-death path**, because
no external signaller remains to be wrong. *S* signals with `kill(0, sig)`,
which the kernel resolves to the caller's own process group: no integer
crosses a process boundary, so no value can go stale between a check and a
use. *S* is itself in the group, so the group is non-empty by construction
and cannot have been recycled underneath it.

It needs (a): *S* cannot verify emptiness after its own final
`kill(0, SIGKILL)`, because that kill includes *S*. **The two compose — (b)
kills when the controller is dead, (a) verifies when the controller is
alive.**

**A shortcut inside (b), rejected in advance.** After *W* exits, *S* may
enumerate its own group (sound — it is *S*'s own group, not a stranger's). It
must **not** then `kill(pid, SIGKILL)` those pids individually: pids recycle
between enumeration and kill, which is finding 3 restated at pid
granularity. *S* escalates only with `kill(0, SIGKILL)`, accepting that it
dies with the group.

### Mechanism

```
wrapper (sh)                       -- fixed literal timeouts only
 └── timeout T1 python3 run_bounded.py         = controller C
       ├── holds ctl_w (sole write end), ack_r
       └── python3 supervisor.py = S   [setsid ⇒ sid = pgid = pid = L]
             ├── holds ctl_r, ack_w, live_fd
             └── nix develop -c python3 -m unittest ... = W
```

Invariants, each individually falsifiable:

* **I1.** `ctl_w` exists in exactly one process and is non-inheritable
  (`os.pipe()` returns non-inheritable fds in CPython ≥3.4; only an explicit
  `pass_fds` leaks it). *C* closes its `ctl_r` copy immediately after the fork.
* **I2.** *S* sets `SIGTERM`/`SIGINT`/`SIGHUP` to `SIG_IGN` **before** forking
  *W*, so a group-wide TERM does not destroy the escalator. **This closes
  review finding 2.**
* **I3.** *S* resets those three to `SIG_DFL` in the child between fork and
  exec. **Ignored dispositions survive `exec`**, and `restore_signals=True`
  resets only `SIGPIPE`/`SIGXFZ`/`SIGXFSZ`. Omitting this reproduces exactly
  the inherited-disposition bug the reverted `pthread_sigmask` attempt hit.
* **I4.** *S* arms an absolute self-cap **before** it acknowledges and before
  *W* exists.
* **I5.** *C* never calls `killpg` on the normal path; its only channel is
  `close(ctl_w)`. Cancellation and controller-death are therefore the **same
  code path in *S***, so the emergency path is exercised on every run. The one
  exception is the ACK-timeout path (§2), where *C* signals under (a).
* **I6.** *C* never reaps *S* until after the last signal it will ever send to
  `L` and after its final census.

**Liveness witness, number-free.** *C* opens `phase-<n>.live`, takes
`flock(LOCK_SH)`, passes the fd to *S*, closes its own copy. The lock lives on
the open file *description*, shared across `fork`, preserved across `exec`,
released only when the last descriptor closes. A later party probes with
`flock(LOCK_EX|LOCK_NB)`:

* refused ⇒ **a launch descendant is definitely alive** — sound, atomic, no
  pgid involved;
* acquired ⇒ no *fd-holding* descendant remains. **Not proof of emptiness**:
  a descendant that closes inherited fds drops out of the witnessed set while
  staying in the group. That degrades **observation**, not **termination** —
  it still dies to `kill(0, ...)`.

`flock` is unreliable over NFS; the attempt directory must be asserted local.

### Consequence for `reap_leftovers.py`

Its signalling path is **deleted**, not repaired. `owns_group` returning
`False` stops being a placeholder and becomes correct: no external party ever
authenticates a pgid because no external party ever signals. The tool becomes
a witness — reads intent records, probes locks, waits bounded, reports.
`registered-groups.json` becomes diagnostic-only, which dissolves the whole
stale-ledger hazard class, because nothing acts on the ledger.

---

## 2. Launch handshake

Finding 4 said a child can exist before it executes its intended image. The
answer is not a better scan: **the pre-image child already holds `ctl_r`, so
it self-destructs whether or not anyone ever sees it.**

| # | Actor | Action | Published |
|---|---|---|---|
| 1 | C | admit phase against `remaining - CLEANUP_RESERVE` | — |
| 2 | C | create `phase-<n>.live`, `flock(LOCK_SH)` | lock exists |
| 3 | C | write + fsync `phase-<n>.intent.json` | **intent, before any process exists** |
| 4 | C | `os.pipe()` ×2 (ctl, ack) | — |
| 5 | C | `Popen(supervisor.py, start_new_session=True, pass_fds=…)` | — |
| 6 | C | close its `ctl_r`, `ack_w`, `live_fd` | — |
| 7 | S | assert `getsid(0) == getpid()`, else abort | — |
| 8 | S | ignore TERM/INT/HUP (I2) | — |
| 9 | S | **arm absolute cap** (I4) | — |
| 10 | S | write ACK: `{ack, pid, pgid, sid, cap_s}` | **ACK** |
| 11 | S | fork *W*, signals reset (I3) | — |
| 12 | C | append pgid to the ledger | **diagnostic only** |

What matters: intent is on disk before any process exists, and the cap is
armed before the ACK and before *W* exists. Between 3 and 10 a process may
exist that the ledger does not name — and its only inherited state is
`ctl_r`, whose closure is unconditional on controller death.

**If the ACK never arrives.** *C* waits on `ack_r` with a literal
`ACK_TIMEOUT` (10 s; a constant, not a computed budget, per rule 4). ACK read
⇒ proceed. EOF without ACK ⇒ *S* died before arming. Timeout ⇒ *S* is wedged
before arming. Both go to the cleanup path.

**Cleanup path — the only place *C* signals a group:** `close(ctl_w)`;
`killpg(L, TERM)`; grace; `killpg(L, KILL)`; census; **only then**
`waitpid(S)`. Every signal is issued while *S*'s zombie is unreaped, so (a)
holds throughout. The phase is recorded **VOID**, never *failed* — a launch
that did not complete its handshake carries no test result.

If the census still shows members after the KILL grace, *C* records
`LEFTOVER` and **deliberately does not reap *S***: holding the zombie keeps
`L` unrecyclable, so the leftover stays safely re-signallable while *C* lives.

**Discovering a pending-but-unacknowledged launch afterwards.** Not by
scanning, and the discoverer never terminates anything. The witness
enumerates intents with no terminal record, probes the lock, and on "refused"
waits — re-probing, bounded by `min(intent.max_seconds, witness_cap)` — which
is exactly waiting for *S*'s own cap. Lock frees ⇒ `self-terminated`. Else
⇒ `LEFTOVER`, name the pgid **for a human**, exit UNRESOLVED. It signals
nothing on any branch. The bound uses a **duration** copied from the intent,
not a cross-process monotonic comparison.

---

## 3. Controller-death model

**Survives SIGKILL:** the kernel's closure of every fd *C* held (this is the
mechanism, and it is unconditional); *S*; the `flock` on the shared open file
description; files already written. **Does not survive:** handlers,
`HardDeadline`, the `finally`, `Reaper`, the in-memory `Registry`, the
`cleanup.status` write, and the (a) capability, since `launchd` reaps the
orphan promptly.

| # | Death point | Outcome | Class |
|---|---|---|---|
| D0 | before intent write | nothing on disk or running | resolved |
| D1 | after intent, before fork | stale intent, no holder; witness acquires lock | safe-but-unresolved |
| D2 | after fork, before setsid/exec | child holds `ctl_r`, still in *C*'s group so the wrapper's group-KILL reaches it; if it survives it execs *S*, which EOFs at once | resolved |
| D2′ | as D2 but exec fails | CPython's fork-exec helper writes errno and `_exit`s | resolved |
| D3 | after exec, before cap armed | *S* reaches step 9/10, sees EOF, dies; window is a few ms | resolved |
| D4 | after ACK, before ledger append | ledger lacks the pgid — **irrelevant, nobody needs it**; *S* EOFs and terminates its group | resolved |
| D5 | mid-phase | *S* EOFs: `kill(0,TERM)`, grace, `kill(0,KILL)`; survives its own TERM via I2 | resolved |
| D6 | during cleanup | identical to D5 (I5) | resolved |
| D7 | after status write, before exit | group already down; lock corroborates; wrapper sees rc 137/124 and must report CANCELLED/UNRESOLVED, never PASS | safe-but-unresolved |
| D8 | *S* already dead, *W* alive, then *C* dies | nothing watches; nothing can identify `L` | **LEAK** |
| D9 | *S* `SIGSTOP`ped | neither EOF nor cap fires | **LEAK** |

D7 is the cleanup-review MEDIUM: with *S* in place, "clean ledger + killed
controller" no longer implies a leak. It stays a **labelling** requirement,
not a termination one.

---

## 4. Deadline integration

Compatible with Part 2 rules 4-6, and rule 5 is strengthened from an
assertion into a mechanism.

* **Rule 4** (shell computes no budgets): unaffected. The wrapper issues
  literals; all dynamic budgeting stays in *C*. *S* receives a **duration** on
  argv, not a deadline, so it needs no clock from the shell. Under rule 4 the
  shell's `remaining()`/`capped()`/`launch_term()` disappear entirely, and
  with them adversarial case 12's shell instance.
* **Rule 5** (cleanup reserved at admission): *S* makes case 11 provable
  rather than hoped-for. Phase 1's group is terminated by phase 1's own
  supervisor at its cap **regardless of what *C* has left, and regardless of
  whether *C* is alive**. Reserve-at-admission stays necessary for *C*'s
  bookkeeping and status write; it is no longer load-bearing for termination.
* **Rule 6**: improved — the lock probe lets UNRESOLVED distinguish
  *definitely-leftover* from *no-holder-found*.

**Cost of *S*:** one process, ~10 MB RSS, ~0% CPU (blocked in `poll()`), and
its wall time is inside the phase, not additional. Admission becomes
`phase_need = ACK_TIMEOUT + work_need + TERM_GRACE + KILL_GRACE`, all literals
but `work_need`. The `ps -g` census moves from *C* into *S*, same cost.

**What bounds *S*'s lifetime:** (1) EOF on `ctl_r`, the normal end; (2)
`--max-seconds`, armed before the ACK, enforced by both the `poll()` timeout
and a redundant `setitimer` — redundant because a wedged poll and a wedged
timer are different failures; (3) `S_HARD_CAP`, a literal in `supervisor.py`;
*S* refuses to start if `--max-seconds` is missing, non-numeric, ≤0, or above
it, so a malformed argument cannot produce an immortal supervisor.

*C* passes `max_seconds = min(phase_need, remaining_at_launch)`, and
`remaining` is measured from a baseline inside the wrapper's literal `T1`, so
`lifetime(S) ≤ T1` and the all-path sum stays `T1+K1+T2+K2`.

**Declared limit:** on Darwin `time.monotonic()` does not advance across
system sleep. A machine that sleeps mid-run extends *S*'s wall lifetime past
`T1`. These budgets are awake-time, not wall-time.

**A cost worth stating:** *S* has no controlling terminal (session leader via
`setsid`), so Ctrl-C does not reach the group. Already true at `6dfb6cb7`
with `start_new_session=True`; cancellation now flows exclusively through the
wrapper trap → *C* → `close(ctl_w)`.

---

## 5. What it does not solve

Stated first, because a design claiming completeness should be rejected.

1. **Supervisor death with live descendants (D8)** — external KILL, jetsam,
   OOM, or a bug in `supervisor.py`. Unrecoverable; detectable only via the
   lock, and only if a descendant kept the fd. A spare in-group watcher
   holding a `dup` of `ctl_r` reduces probability at the cost of a second
   process per phase; it does **not** close it.
2. **`SIGSTOP` of *S* (D9)** — neither EOF nor cap runs.
3. **`setsid()` escape** — a descendant creating its own session leaves group
   `L` and is beyond `kill(0, ...)` forever. Darwin has no cgroup equivalent,
   no `PR_SET_PDEATHSIG`, no attachable per-user job domain. **Uncoverable
   under the stated constraints**, and the honest ceiling of any pgid-based
   scheme. Only a containment domain would close it.
4. **fd-closing descendants** — invisible to the lock probe, still terminated.
   The witness must never read "lock acquired" as proof of CLEAN.
5. **Uninterruptible waits** — KILL to a D-state process takes effect only
   when it leaves the wait; emptiness after KILL is not instantaneous.
6. **A stray holder of `ctl_w`** — EOF never fires; bounded only by *S*'s cap.
   This is why the cap is not optional.
7. **`os.waitid` absent on Darwin CPython** — **[verified: absent on 3.12.14
   here]**. The fallback (`kill(pid,0)` plus deferred reaping) is mandatory.
8. **Hostile same-user peer: out of scope.** Such a peer can KILL *S*, hold
   the lock, or signal the group directly. No unforgeability is claimed
   anywhere; there is no secret in this design to forge.
9. **`flock` over a network filesystem** — must be asserted local.
10. **Darwin pid-allocator behaviour** — the (a) argument rests only on
    POSIX-level facts. It deliberately does **not** rest on XNU additionally
    skipping numbers colliding with live pgids/sids, which was not verified.

### Adversarial cases

**S** = survives from the existing 15, **U** = becomes unnecessary, **N** = new.
Each names the observable that decides it — never an exit status alone.

| # | Case | Observable | Status |
|---|---|---|---|
| N1 | *C* reaps *S*, then attempts `killpg(L)` | *no signal is sent* after the reap; the path is structurally absent | N — the §0 defect |
| N2 | Reused pgid, unrelated group, same executable, in ledger | witness sends *no signal*; UNRESOLVED | S (old 1), reshaped |
| U3 | Same executable + attempt dir in argv | — | U (old 2): no argv predicate exists |
| N4 | *W* exits, TERM-resistant grandchild survives | grandchild *receives SIGKILL and dies*; *S* alive to send it (I2) | S (old 3), now central |
| N5 | *S* KILLed by a third party, *W* lives, *C* alive | *C*'s `killpg(L)` *does* reach the grandchild — (a) intact | N |
| N6 | Same, *C* also dead | *nothing signals*; lock refused; LEFTOVER; **a child is leaked** and the report says so | S (old 4), reshaped |
| U7 | Ledger token present, no live member carries it | — | U (old 5) |
| N8 | Two concurrent attempts | B's members *not signalled* when A cleans up; `kill(0,…)` confined by construction | S (old 6) |
| U9 | Token substring of another token | — | U (old 7) |
| N10 | Malformed ledger, six shapes | witness resolves UNRESOLVED, *does not raise*, *sends no signal* | S (old 8), strengthened |
| N11 | *C* KILLed between fork and exec of *S* | child *exits without running the workload* | N (finding 4) |
| N12 | *C* KILLed after ACK, before ledger append | pgid absent from ledger; *W* and descendants *signalled and die*; lock frees | N (finding 4) |
| N13 | ACK never arrives, *S* wedged | *S*'s group signalled by *C* under (a); phase VOID, not failed | N |
| N14 | *S* omits I3, *W* inherits ignored SIGTERM | *W* survives group TERM; escalation to KILL must still kill it | N — regression guard |
| N15 | A descendant closes all inherited fds | lock acquirable while it lives ⇒ witness must **not** report CLEAN on the lock alone; it is nonetheless *killed* | N |
| N16 | A descendant calls `setsid()` | *not signalled*, *leaked*; must be declared, not hidden | N |
| N17 | Stray process inherits `ctl_w` | EOF never fires; *S*'s cap fires; group terminated within `max_seconds` | N |
| N18 | `--max-seconds` absent/0/negative/above `S_HARD_CAP` | *S refuses to start*; no *W* is forked | N |
| N19 | `remaining = 5`, phase wants 270+30 | *no process started* | S (old 9) |
| N20 | `remaining = 20`, driver phase +60 grace | *no process started* | S (old 10) |
| N21 | Budget expires between phases | phase 2 not started **and** phase 1's group terminated by its own supervisor with *C*'s reserve exhausted | S (old 11), now provable |
| N22 | Clock read fails | treated as expired; *no phase admitted* | S (old 12), relocated into *C*/*S* |
| N23 | Clock steps backwards | monotonic; deadline does not move | S (old 13) |
| N24 | Cancellation during the witness | in-flight witness awaited; *process* status kept; CANCELLED | S (old 14) |
| N25 | Cancellation after clean status write | verdict void; ledger rewritten; lock probe independently confirms no holder | S (old 15), corroborated |
| N26 | System sleeps mid-run | *S*'s cap does not advance; group outlives `T1` in wall time | N — declared limit |

### Assessment

Sound for controller death — the case that broke six attempts — and
unsound-by-declaration for supervisor death, session escape and stopped
processes. Completeness is **not** claimed. If D8/D9 are judged unacceptable,
the constraint that must change is containment: a per-run resource domain the
kernel can tear down, which Darwin does not offer an unprivileged same-user
process. Absent that, group-based termination has a ceiling and this design
sits at it.

### Gaps the designer did not finish inside its budget

* The `supervisor.py` poll loop is specified as behaviour, not as code —
  the interleaving of `poll(ctl_r)`, `waitpid(W)` and the cap is not written.
* `run_verification.sh`'s cancellation trap needs rewriting for I5:
  `on_cancel` currently signals the **controller PID** after a `ps`-based
  identity check, which is the same losing shape at pid granularity. The
  designer identified it and did **not** design the replacement.
* Whether `nix develop` re-execs in a way that drops the `flock` fd was not
  checked. If it does, N15 becomes the common case rather than the exception
  and the witness weakens considerably.

## What is asked

Independent review of this document. No implementation until it has one.
