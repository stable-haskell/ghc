<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028-boundproof acceptance-prep record (writer slice)

ACCEPTANCE PREP ONLY. The proof matrix below is CONSTRUCTED and
STATICALLY VERIFIED; both execution phases (native capture, JVM
proofs) are QUEUED with exact missing inputs and are NOT claimed.

Baseline: coordinator overlay freeze
`state/leases/0028-overlay-freeze.json` (218 paths, list sha
`3d35ebcdeae8`); 311 files copied, zero missing, before any work.
Adopted seam: `BOUND-TASK SEAM ADOPTED` note in coordinator
`goals/0024-primop-abi-block-resume-and-families.md` plus coordinator
`notes/evidence/boundtask/0028-boundtask-seam.md` (both read;
boundfix-owned mechanics files treated as read-only).

## Owned files (only writer changes; all NEW)

- `tests/primops/fixtures/boundtask-proof/btproof_probe.h` — C probe
  contract (sha256 `7b12887d…9251c0`).
- `tests/primops/fixtures/boundtask-proof/btproof_probe.c` — C probe
  implementation (sha256 `5310e044…25a7aa`).
- `tests/primops/fixtures/boundtask-proof/BtProofEntry.hs` — ten-leg
  FFI corpus (sha256 `a3ea99ed…fde9bb5`).
- `tests/primops/fixtures/boundtask-proof/BtProofNativeMain.hs` —
  native oracle launcher (sha256 `d10f11b8…a960cba`).
- This record: `notes/evidence/boundtask/0028-boundproof-matrix.md`.
- Machine plan: `notes/evidence/boundtask/0028-boundproof-plan.json`.

No other path written. No BoundTask\*.java, Main, Scheduler, SafeIo,
RootSnapshot, Codegen, carrier, or registration file touched. No
MANIFEST.json / SHA256SUMS change. No commit (isolated worktree
cannot lock its git HEAD: worktree metadata read-only; same
condition the boundfix slice reported). No push. No
flag-only/osBound shortcut anywhere: identity evidence is
pthread-registry/TLS-observed through the C probe only (the one
`isCurrentThreadBound` mention in the tree is a doc comment stating
it is never consulted).

## C probe (btproof\_probe.\*)

Curated C11, pinned Nix CC
(`/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/cc`,
clang 21.1.8, aarch64-apple-darwin), flags
`-std=c11 -Werror=vla -pedantic -Wall -Wextra`, ahead-of-time only
(no runtime compilation). API: `self_id` (per-pthread small-int
registry, 64 slots, fail-closed EAGAIN, never aliases),
`tls_set/get` (`_Thread_local` u64), `sleep_ms` (EINTR-retried
nanosleep), `fail_errno`, four mutex+cond gates (`wait/open/
entered/reset`; waits take a finite timeout and report 1 on
expiry — no unbounded wait exists), overlap enter/leave/max/reset,
span `fill` (payload + NUL), `abi_version` (= 1). Gate assignment:
0 fork-progress, 1 mask-matrix (drained + reset per cell),
2 overlap, 3 cap0.

## Proof matrix (legs; HYPOTHESIS — pinned only at capture)

Output contract: `btproof.<leg>.<field>=<value>` lines, fixed leg
order, stdout flushed per leg. Hard failures exist ONLY for
protocol integrity (ABI ≠ 1, C hang-guard rc 1, spin-fuel
exhaustion): a trip means broken fixture/environment, never a
semantic verdict. Capture profile: threaded RTS (`-threaded`),
pinned GHC 9.14 oracle binary (below), C file linked in.

| # | leg | observes | hypothesis (unverified until capture) |
|---|-----|----------|----------------------------------------|
| 1 | roundtrip | unsafe→SAFE→unsafe ids + TLS on bound main | boundStable=True, safeElsewhere=True, tlsBoundStable=True; tlsSafe informational (worker cell) |
| 2 | forkProgress | forkIO child (performGC + sum) completes while main is inside safe C; child opens the gate | rc=0, childSum=50005000 |
| 3 | errno | getErrno after safe EINVAL / unsafe ENOENT failures | safe=22, unsafe=2 |
| 4 | maskMatrix | ordinary-safe vs interruptible × {Unmasked, MaskIntr, MaskUnintr}; (inner,post) per cell | safe×all: RIGHT:0 + LEFT:BtProofAsync; Intr+Unmasked: during-shape (LEFT:BtProofAsync, or EINTR RIGHT:-1 + LEFT — capture pins which); Intr+MaskIntr: uncertain (capture pins); Intr+MaskUnintr: deferred/EINTR + LEFT post (capture pins exact inner) |
| 5 | leases | caller-owned span fill across a safe call (poisoned buffer + 1-byte span) | rc=63, payloadBytes=63, terminated=True, singleRc=0, singleTerminated=True |
| 6 | repeatFlush | 5 iterations of unsafe/safe id + TLS | boundStable=True, all tls iters 12345; safe ids informational |
| 7 | commonWorker | two children overlap inside the region before the gate opens (NEGATIVE: refutes a serializing common worker) | entered=2, maxDuring=2, maxAfter=2 |
| 8 | tlsIsolation | bound main cell vs forkOS-bound child cell across yield/MVar; plus forkIO migration probe | mainStable=True, childStable=True, cellsDiffer=True; unbound.\* informational (migration-visible; capture runs 3×, records variance) |
| 9 | returnBeforeBind | 200 alternating unsafe/safe roundtrips | unsafeMismatch=0; boundId/safeSample informational |
| 10 | cap0 | bound main parked in safe C; helper sleeps, opens the gate via a safe call | rc=0, helperSlept=0, helperOpened=0 |

Rendezvous design (why the cells are race-free): every Haskell-side
wait is MVar/fuel-bounded and every C-side wait carries a 5 s
hang-guard; the parent opens a gate only after the C waiter count
proves occupancy (mask cells additionally take the thrower's
attempting-MVar first, proving throwTo was invoked mid-block); every
cell drains (`entered` → 0) before reset, so abandoned
interruptible waiters cannot leak into the next cell.

## Queued proofs (honest; NOT run)

Phase N — native capture. Runs SERIAL after the structcap heavy
window frees. Exact missing inputs: (N1) coordinator signal that
the structcap heavy window is free (serial-only rule); (N2) a
capture runner owning the pinned build+run commands in
`0028-boundproof-plan.json` (threaded RTS, `-threaded`, C linked
in, no network); (N3) protected recording of the emitted outputs as
oracle expectations (INV-TEST-001: this slice must not author the
expectations it would later be judged against). NOT claimed here.

Phase J — JVM proofs. Runs after coordinator wiring lands. Exact
missing inputs: (J1) the 10 staged integration needs from
`0028-boundtask-seam.md` (Main/Scheduler/SafeIo/RootSnapshot/
Strerror/NativeSegment wiring — integrator-owned); (J2) the
documented FFI emission path for unsafe/safe/interruptible calls
reaching the mechanics (codegen/carrier/registration —
integrator-owned); (J3) the differential harness invocation
comparing JVM output against the Phase N oracle line-for-line
(plus the 3× variance note for leg 8 unbound.\*). NOT claimed here.

## Evidence (static verification + unit-runnable C only)

- `cc -std=c11 -Werror=vla -pedantic -Wall -Wextra -c
  btproof_probe.c`: exit 0, zero warnings. Extra pass with `-Werror`:
  exit 0. Header-only TU: exit 0. `nm -g`: all 14 `btproof_*`
  symbols defined (T).
- Pinned GHC
  `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
  (9.14 Stable Haskell Edition): `-fno-code` on both Haskell files:
  exit 0, zero warnings; `-fno-code -Wall`: exit 0, zero warnings.
  Bootstrap `ghc` 9.8.4 `-fno-code`: exit 0 (cross-check only).
- C smoke driver (`/tmp`-only, NOT committed; bounded: 2 threads,
  ≤1 s waits, all misuse paths): `BTPROOF-SMOKE: all checks passed`,
  exit 0. Scratch removed after the run.
- One real fixture bug class avoided by verification: `interruptible`
  requires `InterruptibleFFI` (grammar confirmed in pinned
  `ghc-src` Parser.y/Lexer.x), and FFI marshalling needs C-type
  constructors in scope; both fixed before the clean check.
- Resource budget: narrow construction + static checks only; wall
  time well under 300 s; `-Xmx1g` untouched (no JVM run); no
  suites/Hello/network/push.

## Gaps

- Both execution phases queued (missing inputs N1–N3, J1–J3 above).
- Leg 4 Intr-cell inner shapes and leg 8 unbound.\* values are
  explicitly variance-tolerant until Phase N pins them.
- No commit: worktree metadata read-only (see above); changes are
  uncommitted for coordinator intake, author `Moritz Angermann
  <moritz@zw3rk.com>`, no tool attribution.
