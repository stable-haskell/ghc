<!-- SPDX-License-Identifier: Apache-2.0 -->
# Ownership and deadline, revision 3 — PROPOSAL, UNREVIEWED

Supersedes Part 1 of `OWNERSHIP-DESIGN-2.md`, which was reviewed and NOT
ACCEPTED on three HIGH findings. Hypothesis **(a)** — ownership by unreaped
parenthood — survived that review unbroken and is retained without
re-derivation. Everything else in Part 1 is re-specified.

**Status: proposal. Unreviewed, unimplemented, unapproved.** Notes marked
**[verified]** are mine, checked against source or measured on this machine.

---

## 0. The structural finding — **[verified against source]**

`run_verification.sh:297-298`:

```
"$TIMEOUT" --kill-after=60 "$dterm" python3 "$HERE/run_bounded.py" "$@" &
driver_pid=$!
```

So **`driver_pid` is `timeout(1)`, and the controller is the wrapper's
grandchild.** Hypothesis (a) never applied to the wrapper→controller
relationship, because the wrapper never had parenthood of the controller.

That is why `:137-151` had to invent a resemblance predicate over `ps`
output, and it is why no repair of that predicate could have worked. Three
rounds were spent tightening a check that was compensating for a missing
capability. The fix is deletion, not repair.

---

## 1. Three observables, each with one job

The rejected design had one channel and no way to read back.

| Channel | Direction | Carries | Never carries |
|---|---|---|---|
| `ctl` pipe (`ctl_w` in C only) | C → S | cancellation, **by closure only** | data |
| `ack` pipe (`ack_w` in S only) | S → C | ACK line, RESULT line, then EOF | liveness |
| `ps -o pid=,state= -g L` | kernel → C | membership **and** state | anything after retirement |

### 1.1 The exit observable (closes F1)

**Chosen: `ps -o pid=,state=`, reading `Z` for the leader.** The census
already runs it, so the leader's state is a free by-product.

Parse of `ps -o pid=,state= -p L`, first character of the state field only
(macOS appends flags: `S+`, `Ss`, `R+`):

* `Z` → **EXITED_UNREAPED** — the only state that authorises retirement (§3).
* `T` → **STOPPED** — this is D9, now *observable* rather than silent.
* `R S I U D` → **ALIVE**.
* rc 1 with empty stdout and stderr → pid `L` does not exist. **Under I6 this
  is impossible**; observing it means (a) has already been lost — something
  reaped for us. → **OWNERSHIP_LOST**, terminal: no further signal to `L`
  ever, on any branch.
* anything else → **UNKNOWN**. Never EMPTY, never authorising.

Why the alternatives fail:

* **`kill(L, 0)`** — measured: succeeds on a zombie. It is the F1 defect
  itself. Deleted from C, and from `run_verification.sh:157` (`await_exit`),
  where it spins the full limit against a process that has already exited.
  **[verified]** `await_exit` is `kill -0` in a `sleep 1` loop (`:154-162`).
  It is invoked on `$cpid` (`:246`, `:253`), not on `driver_pid`.
* **`os.waitid(P_PID, L, WEXITED|WNOWAIT)`** — measured absent on CPython
  3.12.14 darwin. That `WNOWAIT`/`P_PID`/`WEXITED` exist is a trap: they name
  a call that is not there.
* **A second S→C pipe EOFing at S's exit** — sound about non-reaping, and
  descendants do not break it given `close_fds=True` and `exit_w ∉ pass_fds`.
  Rejected as *authority* because it is two-sided: EOF means the last fd copy
  closed, not that S exited, so a wedged S that closes it yields a false
  "exited" and would authorise the one-shot reap; and a stray inheritor
  yields a false "alive" forever. Recommendation: drop it, and let the `ack`
  pipe's EOF serve the same latency role, since `ack_w` is already S-only.
* **`os.waitpid(L, WNOHANG)` as a poll** — the first success destroys (a) at
  an arbitrary moment. Retained *only* as the once-ever retirement act (§3).

### 1.2 The census predicate (closes F2)

**[verified]** The current code requests `-o pid=` only (`run_bounded.py:257`)
and validates with `any(not tok.isdigit() …)` (`:262-263`), so adding
`state=` makes every call return UNKNOWN through that branch. The change is
structural, not a format-string edit.

Run `ps -o pid=,state= -g L`; parse each line to `(pid:int, st:str)`; any
failure → UNKNOWN. With `leader` = the entry whose pid == L:

| Condition | Verdict | Meaning |
|---|---|---|
| rc 1, stdout+stderr empty | **OWNERSHIP_LOST** | contradicts (a) |
| leader absent from a non-empty listing | **OWNERSHIP_LOST** | same |
| leader `Z`, no other entries | **SETTLED** | success — only our zombie remains |
| leader `Z`, others present | **LEFTOVER_LIVE** | live descendants after KILL; `L` still pinned, so re-signalling is still sound |
| leader `T` | **STOPPED** | D9; KILL still deliverable; escalate once, re-census |
| leader alive, no others | **S_ONLY** | W gone, or not yet forked |
| leader alive, others present | **RUNNING** | normal |
| parse / timeout / other | **UNKNOWN** | never EMPTY |

* **Excludes the leader, and only the leader, and only by `pid == L`** — never
  by name, argv or start time.
* **Live strangers cannot occur.** By (a).3 every member of `L` is a
  descendant of S. There is therefore **no stranger-discrimination step and no
  resemblance predicate anywhere in the census.** Membership of `L` *is* the
  identity. That is the whole payoff of (a).
* **Wedged S vs dead S:** the leader's state field, nothing else.
* **EMPTY is deleted as a verdict** — unreachable under I6, and keeping the
  name invites a future reader to branch on it.

### 1.3 The result channel (closes F9)

`ack` carries three records, newline-delimited JSON, then EOF:

1. ACK — before W exists.
2. RESULT — `{w_pid, exited, code, signal, elapsed}`, written **after S reaps
   W** and **before S's own teardown**, and flushed, because the teardown
   (`kill(0, SIGKILL)`) kills S and would take an unflushed buffer with it.
3. EOF at S's exit.

S reaping W is safe: W is an ordinary member, not the pgid holder; `L` stays
pinned by S itself. **The verdict comes from record 2 and nothing else** — not
from S's wait status (unavailable by design), not from the census, not from an
exit code the shell can see. EOF without record 2 ⇒ **VOID**, never FAIL.

---

## 2. Invariants

* **I1.** `ctl_w` exists in exactly one process; C closes its `ctl_r` copy
  immediately after the fork.
* **I1a.** C performs no `os.fork`, no `multiprocessing`, no `posix_spawn`
  file-actions after the pipe is created — each duplicates `ctl_w` without
  touching `pass_fds`. *(closes F13)*
* **I2.** *(reordered — closes F5)* S arms its absolute cap **before** it
  changes any signal disposition.
* **I3.** S then ignores `SIGTERM`/`SIGINT`/`SIGHUP`, before forking W.
* **I4.** S is **single-threaded for its whole life** — no census thread. It
  forks W with `os.fork()` and, in the child, restores those three to
  `SIG_DFL` and `execvp`s. *(closes F8: `preexec_fn` is deprecated and
  thread-unsafe; `restore_signals` covers only SIGPIPE/SIGXFZ/SIGXFSZ;
  ignored dispositions survive `exec`.)* **The earlier "move the census into
  S" is withdrawn** — the census belongs to C, which is the party that needs it.
* **I5.** C never calls `killpg(L, ·)` on the normal path; its only channel is
  `close(ctl_w)`. The single exception is the ACK-failure path, where (a)
  holds throughout.
* **I6.** C does not reap S until §3 is satisfied.
* **I7.** C sends no signal to `L` and runs no census on `L` after retirement.
* **I8.** On OWNERSHIP_LOST, C sends no further signal to `L` on any branch;
  the phase is UNRESOLVED.
* **I9.** S writes RESULT before its final `kill(0, SIGKILL)`, and flushes.
* **I10.** The wrapper signals only processes it forked itself and has not
  waited for, at most once each, before any command substitution runs.
* **I11.** *(only if the exit pipe is kept — recommended dropped)* `exit_w` is
  held by S alone.
* **I12.** **No component anywhere compares argv, command names, start times
  or parent pids to decide whether to signal.** Identity is: parenthood you
  hold, or membership of a group whose leader you hold.

---

## 3. The retirement rule

> **R.** C may call `os.waitpid(L, WNOHANG)` **at most once per launch**, and
> only after both: (i) `census(L) == SETTLED`, and (ii) C has written the
> phase's terminal record. After that call `L` is retired (I7).
>
> If SETTLED is never reached within the cleanup reserve, C **does not reap**.
> It records LEFTOVER and keeps the zombie for the rest of its own life, which
> keeps `L` unrecyclable and the leftover safely re-signallable. `launchd`
> reaps at C's exit; from that moment the group is unaddressable by anyone,
> which is D8 and is declared unsolvable.

This is the single place F1, F2 and I6 meet, and the only reap of S.

---

## 4. Launch and handshake

Intent now precedes the lock *(closes F12)*.

1. C admits the phase against `remaining - CLEANUP_RESERVE`.
2. C writes + fsyncs `phase-<n>.intent.json` — **before anything exists**.
3. C creates `phase-<n>.live`, `flock(LOCK_SH)`.
4. C creates the `ctl` and `ack` pipes.
5. C `Popen(supervisor.py, start_new_session=True, pass_fds={ctl_r, ack_w, live_fd})`.
6. C closes its copies of those three.
7. S asserts `getsid(0) == getpid()`, else `_exit`.
8. S **arms the cap** — `setitimer` first (one syscall, cannot partially
   apply), then the absolute poll deadline.
9. S ignores TERM/INT/HUP.
10. S writes ACK.
11. S `os.fork()`s W; the child restores SIG_DFL ×3 and `execvp`s.
12. C appends the pgid to the ledger — **diagnostic only**.
13. S `waitpid(W)`, writes RESULT, flushes.
14. S `kill(0, TERM)`, grace, `kill(0, KILL)`.
15. C censuses to SETTLED, writes the terminal record, retires (§3).

**ACK failure.** Literal `ACK_TIMEOUT` (10 s). EOF without ACK ⇒ S died
before arming; timeout ⇒ S wedged before arming. Both: `close(ctl_w)`;
`killpg(L, TERM)`; grace; `killpg(L, KILL)`; census until SETTLED or reserve
exhausted; then §3. Phase recorded **VOID**, never *failed*.

**S's poll loop**, single-threaded, three wakeup sources:
`poll([ctl_r], timeout=min(remaining_cap, tick))`; on each wake
`waitpid(W, WNOHANG)`; on `ctl_r` EOF/POLLHUP → teardown; on cap expiry —
poll deadline **or** the redundant `SIGALRM`, whichever fires, because a
wedged poll and a wedged timer are different failures → teardown. Teardown is
always: write RESULT-or-VOID, flush, `kill(0,TERM)`, grace, `kill(0,KILL)`.

---

## 5. Wrapper cancellation (F3)

* **W1 — delete, do not repair.** `controller_pid()` (`:120-131`),
  `controller_ident()` (`:137-142`), `owns_controller()` (`:144-151`),
  `await_exit` on the controller (`:154-162`), the KILL at `:256` and the
  revalidation at `:249-253` are **removed**. `controller_pid` in the ledger
  becomes diagnostic-only.
* **W2 — which fd does the wrapper hold? None.** `sh` cannot hold an
  anonymous pipe write end across a background job without a FIFO, and a FIFO
  open-for-write blocks on the reader. So the wrapper's cancellation channel
  is `kill -TERM "$driver_pid"` plus a **relay assumption**: `timeout(1)`
  forwards to C, C closes `ctl_w`, S sees EOF. **The relay is unverified on
  this host** and is not claimed. The *guarantee* is separate: even with zero
  relay, C is bounded by `timeout --kill-after=60 "$dterm"` and S by its own
  cap, so a failed relay costs **latency, not containment**.
* **W3 — one signal, and it goes first.** `driver_pid` is the wrapper's own
  child, so signalling it is sound *iff* it is unreaped. It is not reliably
  unreaped: `on_cancel` runs command substitutions, and macOS `/bin/sh`
  reaps children into its jobs table via `waitpid(-1, WNOHANG)`, after which
  `wait "$driver_pid"` returns a *remembered* status while the kernel pid is
  already free for reuse. Rule: `kill -TERM "$driver_pid"` is the first
  statement after the trap mask, **before any `$( )`**; and once `wait` has
  returned for a pid, that pid is never signalled again. This deletes `:239`
  and `:257`.
  **[verified]** `cpid=$(controller_pid)` runs at `:229`, *before* the TERM at
  `:232` — so even the first signal is already behind a command substitution
  today. `:239` and `:257` are further behind several more.
* **W4 — how it waits.** `wait "$driver_pid"; driver_rc=$?`. Unbounded in the
  script, bounded in the kernel by the driver's own `timeout`. No
  `await_exit`, no escalation KILL. If the wait never returns (only if
  `timeout` is stopped or in D-state) the wrapper is stuck and reports
  nothing — the residual, whose only backstop is the harness above.
* **W5 — reporting.** `CANCELLED` iff `wait` returned and the witness
  returned 0; otherwise `CANCELLED-UNRESOLVED`, exit 2. Never PASS. The
  `controller_retired` axis disappears, because the wrapper no longer retires
  the controller.

---

## 6. Death table (corrected)

| # | Death point | Outcome | Class |
|---|---|---|---|
| D0 | before intent write | nothing on disk or running | resolved |
| D1 | after intent, before lock | stale intent, no lock | safe-but-unresolved |
| D1a | after lock, before fork | stale intent + free lock | safe-but-unresolved *(F12 window, now named)* |
| D2 | after fork, before setsid/exec | **the "wrapper group-KILL" clause is struck (F4)**; resolution is solely that it execs S, which EOFs at once | resolved |
| D2′ | exec fails | fork-exec helper writes errno, `_exit`s | resolved |
| D3 | after exec, before cap armed | S reaches 8/9 then EOFs; window now precedes signal-ignoring | resolved |
| D4 | after ACK, before ledger append | ledger lacks pgid — irrelevant, nothing acts on it | resolved |
| D5 | mid-phase | S EOFs → RESULT/VOID, TERM, grace, KILL | resolved |
| D6 | during cleanup | identical to D5 | resolved |
| D7 | after status write, before exit | must report CANCELLED/UNRESOLVED, never PASS | labelling only |
| D8 | S dead, W alive, then C dies | nothing watches; `L` unidentifiable; lock cannot see JVMs | **LEAK — unsolvable** |
| D9 | S `SIGSTOP`ped | cap and EOF both dead — but now **observable** as leader state `T` while C lives | **LEAK — observable, not fixable** |
| D10 | S exits before writing RESULT | EOF without record 2 → **VOID** | resolved (labelling) |
| D11 | leader absent / rc 1 | **OWNERSHIP_LOST** — (a) has been broken; no signal to `L` ever again | terminal, unresolved |
| D12 | census stuck at LEFTOVER_LIVE past the reserve | zombie held for C's remaining life; leak recorded | **LEAK — recorded** |

---

## 7. What the lock is for, plainly (F6, F7)

It cannot see the JVMs. `close_fds=True` is CPython's `Popen` default, so
every `java` the suite spawns necessarily drops `live_fd`; the witnessed set
is at most {S, nix's shell, the unittest interpreter}. Restated contract:

* refused ⇒ *possibly* a launch descendant is alive — C itself holds
  `LOCK_SH` between steps 3 and 6, and a witness that forgets to close its fd
  is its own false positive;
* acquired ⇒ **no information whatever about the group**.

The witness must never print CLEAN on the lock alone; its only clean verdict
comes from a controller-written terminal record. **The only observable that
sees JVMs is the group census, and only while C lives** — after C dies,
nothing does, which is D8.

---

## 8. Delta against the review of design 2

| # | Status |
|---|---|
| F1 no exit observable | **closed** — §1.1 |
| F2 census never EMPTY | **closed** — §1.2, requires the parse rewrite at `run_bounded.py:257,262-272` |
| F3 resemblance predicate authorises a kill | **closed in the design, OPEN IN THE TREE** — §5 W1 deletes it, but a design cannot delete code, and W2's relay is unverified |
| F4 D2 cites a nonexistent group-KILL | **closed** — clause struck |
| F5 I2-before-I4 window | **closed** — residual is one `setitimer` syscall |
| F6 flock blind to JVMs | **partly closed, honestly** — §7 restates the contract rather than claiming a fix |
| F7 "refused ⇒ alive" | **partly closed** — demoted to "possibly alive" |
| F8 I3 has no mechanism | **closed** — §2 I4, census-in-S withdrawn |
| F9 no result channel | **closed** — §1.3 |
| F10 "into its own group" | **closed** — corrected in design 2 before this revision. *The designer recorded F10 as a numbering gap; that is wrong — F10 existed and was the sentence that, read one way, collapsed mechanism (b).* |
| F11 (a) survives | **closed** — said out loud in §1.2 |
| F12 D0 off by one | **closed** — intent precedes the lock; D1a named |
| F13 I1 needs a no-fork clause | **closed** — I1a |

---

## 9. Not finished — read before trusting any of the above

1. **The relay (W2) is unverified.** Whether this host's `timeout(1)`
   forwards TERM to its child is the hinge of prompt cancellation. If it does
   not, cancellation degrades to the full `dterm` + 60 s.
2. **The shell-reaping hazard (W3) is reasoned, not measured.** Whether macOS
   `/bin/sh` releases the pid on its internal `waitpid(-1, WNOHANG)` was not
   confirmed. If it does, `:232`/`:239`/`:257` are live pid-reuse bugs today,
   deserving their own finding against the current tree independent of this
   design.
3. **The exit-pipe question is answered by rejection, not exhaustion.**
4. **S's poll loop is an interleaving, not code** — `POLLHUP` vs `read()==b''`
   on darwin, and `EINTR` around `SIGALRM`, are unwritten.
5. **Whether `nix develop` re-execs and drops `live_fd`** — still unchecked.
   If it does, the witness is weaker than §7 says.
6. **`reap_leftovers.py` beyond its function index** — "delete the signalling
   path and a coherent tool remains" is still unverified.
7. **The arithmetic was not re-checked** against `TOTAL_WALL_S=3030`,
   `launch_term 2760 60`, `TERM_GRACE_S`/`KILL_GRACE_S`. The census now loops
   until SETTLED, which is **new time inside the cleanup reserve** and may not
   fit.
8. **No adversarial-case table this round.** N1-N26 needs reworking against
   the new observables — at minimum SETTLED-never-reached, OWNERSHIP_LOST,
   RESULT-lost, wrapper-signals-after-wait. **Treat the case table as absent,
   not as passing.**

Completeness is not claimed. D8, D9 and `setsid()` escape remain unsolvable
under the stated constraints; D12 is a recorded leak; F3 is closed only if the
wrapper edits are actually made.
