<!-- SPDX-License-Identifier: Apache-2.0 -->
# What to actually land — a recommendation, for operator decision

After three rejected designs, this asks a different question: not "what is the
right mechanism" but "what is the smallest change that closes the defects we
have **verified**, and is the full redesign worth its cost?"

**Nothing here is applied.** Notes marked **[verified]** are mine, checked
against source at this pin.

---

## 0. The trade, stated exactly

This is the constraint everything else follows from:

> With a plain `Popen` child as process-group leader, **you cannot learn its
> exit status without releasing its pgid.** `wait`, `poll` and
> `waitpid(WNOHANG)` all reap; `os.waitid(…WNOWAIT)` is measured absent on
> this CPython.

So any fix must give up exactly one of three things:

1. **the leader's exit status** — unacceptable, it *is* the verdict;
2. **the right to signal the group after the step completes** — this is the
   minimal fix, and it means leftovers get *reported* rather than killed;
3. **neither** — by interposing a process that holds the pgid and reports the
   status over a pipe. That is revision 3, and it is **why** revision 3 needs
   a new process. The supervisor is not gold-plating; it is the price of
   keeping both.

## 1. Two defects are verified in the current tree

Independent of any redesign:

* **(i) reap-then-signal.** `proc.wait()` releases the leader's pid
  (`run_bounded.py:295`, `:308`, `:465`) and a later `killpg`/`SIGKILL`
  (`:290`, `:303`) targets a pgid whose meaning was released. Also live on the
  normal completion path, and between the `Reaper` thread and the main thread
  on the same pgid.
* **(ii) a kill authorised by resemblance.** `run_verification.sh:144-151` is
  a substring `case` over `ps` output authorising `kill -KILL "$cpid"` at
  `:256`, with up to 210s between check and kill. Both `driver_pid` and
  `reaper_pid` are `timeout(1)`, so the controller and reaper are grandchildren
  the wrapper never parented — which is why the resemblance predicate had to
  exist at all.

## 2. Two findings that sharpen the earlier review

* **[verified] Deleting `EMPTY` is an ImportError, not a semantic failure.**
  `reap_leftovers.py:37-39` is `from run_bounded import (… EMPTY, MEMBERS,
  UNKNOWN)`. Remove the symbol and the reaper fails at **module load**, exits
  1, and `run_verification.sh:308` reports UNRESOLVED. The earlier H1
  understated this as a downstream-consumer problem; it is a link-time one.
* **[verified] The external reaper always runs post-mortem, which defeats
  revision 3 by construction.** `run_reaper` is invoked at `:303`, after
  `wait "$driver_pid"` at `:299`. By then the controller is gone, so the
  zombie pin is gone, so revision 3's census can only ever answer
  OWNERSHIP_LOST — and I8 makes that absorbing. **The reaper could never reap
  anything.** This is a fourth structural hole, beyond the three HIGH already
  recorded.

## 3. Fix-2 — the wrapper. Pure deletion. **APPLIED and ACCEPTED.**

> Landed at `bb4a361f`; two repair rounds; accepted on third review at
> `35a973a0`. Line numbers below are pre-Fix-2. What follows is the
> recommendation as written, kept as the record of the reasoning.


Delete `run_verification.sh:120-131`, `:137-142`, `:144-151`, `:154-162`,
`:229`, and the retire block `:235-265`. Reduce `on_cancel` to: mask,
`kill -TERM "$driver_pid"` as the **first statement before any `$( )`**, then
`wait`, then `run_reaper`. Replace `:180-199` with a plain wait — already
bounded by `timeout --kill-after=30` at `:211` — and drop the KILL at `:189`.
Clear `driver_pid`/`reaper_pid` immediately after each `wait`.

* **Closes all of (ii).** The substring predicate and the kill it authorises
  are gone; the 210s window is gone; the wrapper signals only pids it forked,
  at most once, before any substitution. It also closes a **second instance of
  the same defect that revision 3 never noticed**: `await_exit "$reaper_pid"`
  at `:181` with `kill -KILL` at `:189`, where `reaper_pid` is itself a
  `timeout(1)`, so the KILL orphans the reaper.
* **Does not close** controller-death leaks, nor the one-statement reap race
  that is unfixable in `sh`. Cancellation *latency* worsens: with no
  controller kill, the controller is bounded only by its own `timeout` — but
  that bound exists in source today, so this is latency, not containment.
* **Costs** one file, a net deletion of roughly 55 lines, no Python touched,
  no symbol crossing a module boundary, no constant changed.
* **[verified] One trap, and it must be in the same commit.**
  `controller_retired="unknown"` at `:81` and the gate at `:271-278` require
  `terminated` or `killed` for a CANCELLED verdict. Delete the retire block
  without rewriting that gate and **every cancellation exits 2**.

## 4. Fix-1 — the driver. Small, but measure first.

Delete the two `proc.wait(timeout=0.2)` calls in the grace loops; add a
`retired` set to `Registry` under its existing lock so `_signal_group` refuses
a retired pgid; gate the TERM and KILL on "leader still unreaped".

* **Closes all of (i)**, globally rather than per-site — no `killpg` is
  reachable from a state where the pgid's meaning was released.
* **Does not close** descendant leaks. A `nix develop` grandchild outliving
  its leader is now **reported rather than killed**.
* **The risk, and why it must not be landed blind:** if a completed step
  routinely leaves a descendant, PASS becomes unreachable — the same disease
  that killed revision 3, arriving by a different door. That cannot be settled
  by reading. It needs one measured run: does a completed
  `nix develop -c python3 -m unittest` step leave descendants in its pgid?
  **The resource hold currently bars that measurement.**
* **Cheap hedge if needed:** add `settled(pgid)` = census EMPTY, or MEMBERS
  whose pids are exactly `[pgid]` — revision 3's SETTLED expressed in today's
  alphabet as a pure *addition*, so the import coupling in §2 never breaks.
  Six lines. It does not by itself close (i).

## 5. Revision 3 — do not land as revision 3

Not because the mechanism is wrong. The retirement rule survived adversarial
attack and hypothesis (a) held. Because the change set it implies is:

* **10 files** — 3 rewritten, 1 new, 6 selftests — with 18 functions rewritten
  or deleted and ~600 net new lines;
* **atomic, with no coherent intermediate state.** You cannot delete
  `proc.wait()` before RESULT exists; RESULT cannot exist before
  `supervisor.py` does; `EMPTY` cannot go before the reaper stops importing
  it. Every intermediate state is one where the driver cannot report PASS;
* **short of budget before it starts** — `reap_group` costs ~90s per group,
  sequence C registers four, plus a 30s join: 390s against a 180s reserve, and
  revision 3 authorises no constant change while adding its own census loop;
* **holed in two places with no authorised repair** — that budget, and the
  post-mortem reaper of §2;
* **carrying an explicitly absent case table.** Its own §9 says treat N1-N26
  as absent, not passing.

A revision 4 would need: the change-set table as its delta table, an
authorised constant change, a real answer for the post-mortem reaper, and the
case table reworked.

## 6. What this buys, honestly

Revision 3 closes both verified defects and **closes nothing else the two
minimal fixes leave open** — D8 and D9 are unsolvable in revision 3 too, by
its own death table. Its entire marginal benefit is the ability to *kill*
leftovers on the completed path rather than merely *report* them. That is
bought with a new process, an unwritten poll loop, an absent case table, and a
budget 210s short.

## 7. Recommendation, for operator decision

1. **Land Fix-2.** Pure deletion, one file, closes a verified unsound kill
   plus a second instance nobody had noticed. Verdict-gate rewrite must be in
   the same commit.
2. **Measure, then decide Fix-1.** One run answers it. The hold currently
   bars that run, so Fix-1 waits on the hold, not on more design.
3. **Do not land revision 3.** Keep hypothesis (a) — it is the one durable
   result of four rounds.

Neither fix is applied and neither is approved. Both are operator decisions,
and Fix-1 additionally needs a measurement the resource hold currently forbids.


---

# Fix-2: applied, reviewed three times, ACCEPTED. The line of work stops here.

Third review recommends acceptance and recommends **against** a sixth round.

## The count that decides it

| | baseline `9584336a` | current |
|---|---|---|
| `kill -KILL` sites | **4** | **0** |
| `kill -TERM` sites | 1 | 1 |
| `kill -0` polling (spins on zombies) | yes | none |
| stale-pid clears after `wait` | **none** | 2 |

## The baseline is more dangerous than the finding that started this

It was described as "a substring match over `ps` plus a 210s window". That
understated it. **The baseline never clears `driver_pid` after its main
`wait`**, so a cancellation arriving after the driver was reaped finds a
stale, already-reaped pid and sends it `kill -TERM` and then `kill -KILL`
with **no identity check at all** — worse than the controller kill this whole
line of work was about, which was at least gated on a `ps` re-read that could
refuse. Its `kill -KILL` on `reaper_pid` additionally targets a `timeout(1)`,
orphaning the reaper itself.

**[verified]** The baseline contains one `driver_pid=""` — the initialiser —
and none after the wait. The current file has two more.

So on a first real run: **the baseline can SIGKILL an arbitrary process on
the host; the current state cannot send any signal but one SIGTERM to a pid
it owns and has not yet reaped.** Every residual defect in the current state
fails toward UNRESOLVED — a wrong verdict, never a wrong signal. That
asymmetry decides it. Reverting would trade two comment errors for four
unsound kills.

## What the review verified

* **The F1 fix is sound and one-sided.** `driver_waited` has two assignments,
  monotone 0→1, set only inside `on_cancel` when that function held a live
  pid and obtained a status for it. It cannot be 1 with an untrustworthy
  result. It *can* be 0 on a clean cancellation — three ways, all yielding
  CANCELLED-UNRESOLVED. **It can only under-claim, never over-claim**, which
  is the correct failure direction.
* **No stray text anywhere**, in any of the four states. The above-shebang
  insertion I made existed only in the working tree and was fixed before the
  commit; no committed state ever carried it.
* **The reorder is right**: `awaited_pid` is set before it is read on every
  path, and the audit line now carries the final rc.
* **The header table's arithmetic checks out**: `launch_term 2760 60` → 2700
  with a 60s grace = 2760; `launch_term 270 30` → 240 with 30 = 270;
  2760 + 270 = 3030 = `TOTAL_WALL_S`.
* **Pattern broken**: 2 prose defects, **0 code defects** — the first state in
  five rounds not to add a code defect.

## The two prose defects, fixed as a two-line diff

Authorised in that exact form — "if it cannot be done as a diff touching only
`:19` and `:43`, do nothing". **[verified]** the diff is 2 insertions, 2
deletions, at exactly those lines.

* `:43` asserted the reaper "runs on every exit path below, including
  cancellation". False on at least three paths, including a **~7 second**
  window between `reap_started=1` and `reaper_pid=$!` — spanning a
  `timeout … python3` clock read — where the reaper is permanently disabled.
  Now says it is invoked on the paths that can reach it.
* `:19` quoted 3030s as the normal-path bound while the file itself declares
  up to 7s per clock read and 10s for the baseline as **outside** the budget.
  The true figure is ~3054s. Now annotated.

## Still open, unfixed, and not claimed closed

Both predate Fix-2 and neither was made worse. A cancellation before
`driver_pid=$!` sends no TERM and leaves a `timeout --kill-after=60 2700`
job — up to 46 minutes — running orphaned. And the ~7s reaper-launch window
above subsumes the narrower `&`-to-assignment race recorded earlier.

## Why no sixth round

"Convening a sixth round to edit two comment lines is the pathology, not the
cure." Rounds 4 and 5 showed the risk here is **mechanical** — a botched
editor slice — not analytical, so a comment-only round carries real
regression risk against near-zero return.

The capability defect Fix-2 existed to remove is removed, and provably: four
unauthorised kills to zero. **The Fix-2 line stops here.** The remaining
engineering value in `oracle/0004` is in `run_bounded.py` — 319 changed lines
never reviewed at this depth — and in the fact that this script has still
never been executed, which no further reading will change.
