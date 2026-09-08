<!-- SPDX-License-Identifier: Apache-2.0 -->
# Ownership and deadline, revision 3 — REVIEWED, **NOT ACCEPTED**

Supersedes Part 1 of `OWNERSHIP-DESIGN-2.md`, which was reviewed and NOT
ACCEPTED on three HIGH findings. Hypothesis **(a)** — ownership by unreaped
parenthood — survived that review unbroken and is retained without
re-derivation. Everything else in Part 1 is re-specified.

**Status: reviewed and NOT ACCEPTED.** Three HIGH; see the review at the end. Notes marked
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
  **[CORRECTED — my `[verified]` here was wrong.]** `await_exit` is `kill -0`
  in a `sleep 1` loop (`:154-162`), and it is invoked at **`:181`, `:246`,
  `:258`**. `:253` is `if [ "$ident1" != "$ident0" ]`, not a call site — I
  reproduced that citation from the designer under a `[verified]` tag without
  checking it. Worse, the missed `:181` is `await_exit "$reaper_pid"`, and
  `reaper_pid=$!` at `:213` is **also a `timeout(1)`** — so §0's structural
  finding applies at a second site, where `kill -KILL "$reaper_pid"` (`:189`)
  kills the timeout and orphans the reaper. Rev 3 never mentions it.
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

> **STATUS, added after this document was written: W1 has LANDED.** Fix-2
> (`bb4a361f`, accepted after three reviews at `35a973a0`) deleted
> `controller_pid`, `controller_ident`, `owns_controller`, `await_exit`, the
> retire block and all four `kill -KILL` sites. Every line number cited below
> refers to the pre-Fix-2 file and will not resolve against current source.
> W2-W5 are superseded by what actually landed; see
> `LANDING-PLAN-AND-RECOMMENDATION.md`.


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


---

# Independent review — three HIGH, seven MEDIUM, five LOW. NOT ACCEPTED.

Findings marked **[verified]** were checked by me against source or measured.

## The delta table overstates closure on its two most load-bearing rows

**H1 (HIGH) — deleting `EMPTY` has a blast radius §8 does not name.
[verified.]** §8 says F2 is closed and cites "the parse rewrite at
`run_bounded.py:257,262-272`". Every consumer of `EMPTY` lies **outside**
that range: `:287, :289, :300, :302, :313, :315` (`reap_group`'s branches and
returns), `:472, :475` (`Step.state`), `:794` (the leftovers loop) — plus
`reap_leftovers.py:185, 217-221`. `REGISTRY.drop` is reachable *only* through
those branches, so deleting EMPTY means no group is ever dropped, `leftovers`
is non-empty on every run, `main` returns 2, and `run_verification.sh:315`
reports UNRESOLVED. **Applying exactly the change §8 authorises produces a
driver that can never emit PASS and a reaper that can never emit CLEAN.**

**H2 (HIGH) — I6 is unimplementable against the cited range. [verified.]**
I6 forbids reaping S before §3, and §3 permits one `waitpid`. The tree reaps
the leader at `:295`, `:308` (comment: `# reap the leader (F2)`), `:465`, and
via `reap_group(pgid, proc)` at `:485` — none in the cited range. Rev 3's
preamble retains hypothesis (a) "without re-derivation", but design 2's §0
was a **defect report against source**, not part of (a). Retaining (a)
without re-deriving it silently dropped the four code deletions (a) requires
in order to hold at all.

**H3 (HIGH) — the relay's last hop is contradicted by source, and the
cancellation path livelocks. [verified.]** W2's chain is "timeout forwards to
C, C closes `ctl_w`, S sees EOF". But `run_bounded.py:367-368` is

    def _raise(self, signum, _frame) -> None:
        raise DeadlineExceeded(f"hard deadline: signal {signum}")

installed for SIGALRM/SIGTERM/SIGINT at `:371-373`. On TERM, C **raises**; it
closes no pipe. `ctl_w` closes only at C's exit. So: TERM → C censuses to
SETTLED → S is still blocked in `poll([ctl_r])` because C is alive holding
`ctl_w` → SETTLED unreachable → cleanup deadline fires → C exits → *only
then* does S tear down, with C already gone and the zombie released to
`launchd`. **That is D8 on the ordinary cancellation path.** §9 declared only
the *first* hop unverified; the last hop is not unverified but contradicted.

## Also found

* **M5 — I12 contradicts the tree at sites §8 does not name, and
  `reap_leftovers.py` *requires* the predicate I12 forbids.**
  `run_bounded.py:225-236` builds `anchor=" ".join(argv)` expressly to gate a
  signal, called at `:462`/`:483`; `reap_leftovers.py:88-95` refuses any group
  whose anchor is missing. **So an implementer who obeys I12 and drops the
  anchor makes the reaper refuse every group** → UNRESOLVED → exit 2. Also:
  with `owns_group` pinned `False`, `reap_leftovers.py:201` is dead code
  today, so §9 item 6's "a coherent tool remains" is trivially true and proves
  nothing.
* **M6 — F9 is closed for the channel and open for the consumer.** §1.3 says
  the verdict comes from RESULT and nothing else, but `Step.state` gates
  `classify()` at `:555-558` and the control contract at `:742-745`,
  `:765-769` — and `Step.state` is produced solely by the `proc.wait()`/
  `reap_group` that H2 deletes. The "unclean" guard evaporates and a log-text
  parser becomes the sole gate on a run whose supervision status is now
  unobservable.
* **M7 — the arithmetic does not merely "may not fit"; it does not fit, on
  the NORMAL path. [verified by computation from the literals.]**
  `CLEANUP_BUDGET_S=180`, `TERM_GRACE_S=KILL_GRACE_S=30`,
  `CENSUS_BUDGET_S=15`. `reap_group` costs, per group, an entry census plus a
  30s TERM loop *each iteration of which runs a census* plus a 30s KILL loop
  plus a final census ≈ **90s**. Sequence C registers up to four groups, plus
  `reaper.stop()`'s 30s join → **390s against a 180s reserve, a 210s overrun
  before rev 3 adds anything.** Rev 3 then adds a census-until-SETTLED loop
  inside the same reserve. Consequence: SETTLED is never reached, §3's "does
  not reap" branch fires, and **D12 becomes the normal-path outcome rather
  than the exceptional one.** On the external-timeout path, TERM lands at 2700
  with 60s to KILL — less than one TERM grace plus one census — so SETTLED is
  structurally unreachable and every timeout routes deterministically to D8.
* **M8 — W3's ordering rule does not eliminate the hazard it names.** The
  dominant producer is the completion race, not `$( )`: if the driver exits
  first, `wait` at `:299` reaps it in the main flow and a TERM landing before
  `:300` signals a freed pid. `driver_rc` is assigned one statement *after*
  the reap, so the second clause's only witness is unset in exactly that gap.
  Unfixable in `sh`. The identical shape sits unguarded at `:214`/`:189`.
* **M9 — a NEW failure mode rev 3 introduces.** `rc 1 + empty stdout + empty
  stderr` maps to OWNERSHIP_LOST, and I8 makes it **absorbing**. Design 2
  mapped the same observable to EMPTY and re-censused. `run_bounded.py:82-83`
  records that macOS `ps -g` exits 1 for *both* "no such group" and "empty
  group". Rev 3's defence is that emptiness is impossible under I6 — which
  holds only if I6 holds, and H2 shows it does not. One stray reap converts a
  recoverable state into a permanent disarm of cleanup for that phase.
* **M10 — the census pays for the `state` column and then uses it only for
  the leader.** After S's `kill(0, SIGKILL)`, S's children are reparented to
  `launchd` but **keep pgid L** until reaped, so `ps -g L` lists them as `Z`.
  The table calls that LEFTOVER_LIVE and "re-signals" — a no-op against
  zombies — burning census iterations it cannot afford (M7). The fix is one
  character of data it already fetched.
* **L11-L15** — the `Z` poll has no stated period, so M7's input is missing;
  `.split('\n')` on trailing-newline stdout yields a final `''` which under
  "any failure → UNKNOWN" makes every census UNKNOWN forever, and the design
  never says which splitter; the verdict table has no row for `rc 1` with
  non-empty stdout, so it is not total; `CONTROLLER_RETIRE_S` becomes dead
  with a comment that is then false; F5's "one `setitimer` syscall" residual
  understates an uncapped window spanning CPython startup.

## What survived the attack

The reviewer **could not break the retirement rule on its own merits** — a
descendant forking as it is killed leaves a child in L, but its parent was a
live member and would have been listed, so SETTLED would not have been
reached; D-state members are listed; KILL latency keeps a target listed
rather than hidden.

**But it produced something sharper.** SETTLED is a statement about
*membership of group L*, not about *descendants*. A descendant that called
`setsid()` is invisible to the census, so **SETTLED can be true while
descendants are alive.** §1.2's "Live strangers cannot occur … Membership of
L **is** the identity" is only the forward direction; the converse — every
live descendant is a member of L — is what §3's "keeps the leftover safely
re-signallable" and D12 lean on, and it is **false by the design's own
D-table**. That conflation is the flaw underneath the flaws.

Z-reachability also survived at the kernel level: `kill(0, SIGKILL)` delivers
to self, S becomes a zombie of C and stays listed in L. The extra condition
is C-side — that nothing calls `proc.wait()` — which is exactly H2.

## Not examined

`driver-selftest/` in full — notably, the measured probe used a process that
is simultaneously pid, pgid leader and sid leader, so **it cannot by itself
distinguish `ps -g` meaning "by process group" from "by session"**;
`run_bounded.py:568-635`; `reap_leftovers.py:1-45` and `:230+`; Part 2 rules
1-7; design 2's case table N1-N26; and all three dynamic questions
(`timeout` forwarding, `/bin/sh` reaping, `nix develop` fd inheritance).

## Disposition

**Not accepted.** §8's delta table overstates closure on its two most
load-bearing rows, and the design as written cannot produce a PASS on the
normal path.
