# allocation-counter fixtures (alloc-charge slice)

Real thread allocation-counter observations. `Entry.hs` holds the
`NOINLINE` unboxed primop entries (tight set/get roundtrips plus real
allocation bracketing); `NativeMain.hs` is the exact/approx-robust
driver; `ConDeltaMain.hs` is the narrow constructor-delta driver
(`con <installed> <n> <c0> <c1> <delta> <checksum>`, every number
observed).

Typecheck only (no codegen, no link, no capture; network-disabled):

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
FIX=tests/primops/fixtures/allocation-counter
"$GHC" -fno-code -v0 -outputdir /tmp/alloc-counter-tc -i"$FIX" "$FIX/Entry.hs"
"$GHC" -fno-code -v0 -outputdir /tmp/alloc-counter-tc -i"$FIX" "$FIX/NativeMain.hs"
"$GHC" -fno-code -v0 -outputdir /tmp/alloc-counter-tc -i"$FIX" "$FIX/ConDeltaMain.hs"
```

Expect exit 0 on all three (also clean under `-Wall -Werror`).
Native outputs are UNCOOKED: capture happens only under the
integrator-owned lease. No native-vs-JVM equality is claimed here.

## Charge semantics (landed, fc6aef78)

Constructor charging is the `Codegen.allocate` hunk (commit
`fc6aef78`, in-tree): after each `allocate` success (both the N-shape
and the fixed-shape branch) the emitter measures
`8 * constructorSizeWords(cons[ci])` and debits the running fiber via
`AllocationCharge.chargeAfterSuccess` (stack `[con]` preserved).
Guest counter: signed Int64 bytes, downwards from 0, two's-complement
wrap; current-offset 0 (no nursery).

Charged on the JVM:

- Saturated constructors via `Codegen.allocate`: `8 * (1 +
  max(1, payloadWords))` bytes. Reference shapes used below: `Box`
  (4 closures) 5 words = 40 B; `(:)` 3 words = 24 B; `I#`/`I64#`
  (one 8-byte field) 2 words = 16 B; `(,)` 3 words = 24 B.
- `newByteArray#` / `newPinnedByteArray#` /
  `newAlignedPinnedByteArray#`: `8 * (2 + ceil(n/8))` bytes via the
  `*Charged` wrappers (`ByteArrayFamily`; already in the installed
  compiler). Charges used below: n=0 -> 16, n=1 -> 24, n=8 -> 24,
  n=9 -> 32.

Held out (uncharged; `otherKindBytes` refuses): thunks, PAPs and
fun-values, statics, pointer arrays (`Array#`/`SmallArray#` and kin),
card marking, compact debit. Allocation LIMITS are refused scope: no
limit enable/disable or breach-delivery entries exist
(`AllocationCounterOps`, `AllocationCharge`), so driving a counter
arbitrarily negative never trips anything.

## Acceptance runbook (leased batch, after the batched rebuild)

Gate 0 (read-only): the rebuilt compiler must contain the charge.
`javap`/`strings` on `ghc-jvm-compiler.jar:ghcjvm/compiler/Codegen.class`
must show `AllocationCharge`/`constructorSizeWords` references (the
2026-10-16 install predates the hunk: 0 references).

Step 1 -- native capture (observation only, UNCOOKED): build each
driver with the oracle GHC and run under the lease. `NativeMain`
needs `-threaded` (forkIO); `ConDeltaMain` needs none.

```sh
GHC=<oracle 9.14>; FIX=tests/primops/fixtures/allocation-counter; T=$(mktemp -d)
cp "$FIX/Entry.hs" "$FIX/NativeMain.hs" "$T/"; (cd "$T" && "$GHC" --make -O1 -threaded -o natmain NativeMain.hs)
cp "$FIX/Entry.hs" "$FIX/ConDeltaMain.hs" "$T/"; (cd "$T" && "$GHC" --make -O1 -o condelta ConDeltaMain.hs)
"$T/natmain"; "$T/condelta"
```

Step 2 -- JVM build: `ghc_jvm.py build --io --out <dir> --entry
Main.main -O0|-O1 Entry.hs NativeMain.hs` (and the same pair with
`ConDeltaMain.hs`). GHC accepts `module Main` in these filenames as
the root module (probed `--make -fno-code`, exit 0); the two drivers
are never built together.

Step 3 -- JVM run: `ghc_jvm.py run --io <program.jar> Main.main` and
check the rows below. Record O0 and O1 separately; never compare
across levels (worker/wrapper and inlining change per-element box
counts: ~128 B/element at O0 vs ~112 B/element at O1 is the
estimator, runs rule).

### JVM row contracts (NativeMain)

FIXED rows (derived from the charge/set/read contracts; assert
byte-exact). `self V V` for V in 0, 1000, -7, 2000, -1, maxBound,
minBound, maxBound-1, minBound+1; `other-self 2000 2000`;
`other-self -1 -1`; `setread 0 0`; `setread -7 -7`; and:

```text
alloc 0 0 0 -16 16 0 -1
alloc 0 1 0 -24 24 1 65
alloc 0 8 0 -24 24 8 65
alloc 0 9 0 -32 32 9 65
wrap 9223372036854775807 8 9223372036854775807 9223372036854775783 24 8 65
wrap -9223372036854775800 8 -9223372036854775800 9223372036854775792 24 8 65
```

Why fixed: each entry is `NOINLINE` and `State#`-threaded with no
heap allocation between the bracketing effects (primops only; the
boxed result tuple mentions `c1`, so it cannot float before it).
Set stores value+0, reads subtract 0, charges subtract with wrap.
Premise relied upon: `IO` bind glue between the driver's set and
read effects allocates no saturated constructor (binds are
PAP/closure traffic, uncharged even when allocated).

Predicate + checksum rows (assert `P == 1` and the checksum):

```text
other-cross-target 1
other-cross-main 1 128064000
retained-big 1 450120000
retained-wrap 1 450120000
retained-mono 1 98056000 128064000
```

Checksums are pure: `retainBoxes n` builds `Box k (k+1) (k+2) (k+3)`
for k = 1..n, so checksum = 2n(n+1) + 6n (8000 -> 128064000,
15000 -> 450120000, 7000 -> 98056000). Predicates hold with large
margins on the JVM (per-element charge >= 112 B: `retained-big`
sees ~1.7 MB against a 262144 threshold; `retained-wrap` wraps
since ~1.7 MB >> 100000).

OBSERVED rows (record, do not byte-compare to native):

- `read <c0>`: ambient counter, path-dependent. No assertion.
- `other 0 8 0 <c1> <delta> 8 65` and `other 0 0 0 <c1> <delta> 0
  -1`: `c0 == installed` fixed (same bind-glue premise); `delta`
  observed with floor `>= 24` (n=8) / `>= 16` (n=0) from the
  byte-array charge alone (result boxes and opt-level inlining move
  it, so no exact value is derived).

### JVM row contracts (ConDeltaMain)

- `c0 == installed` on every row (same bind-glue premise).
- Checksums derived: n=1 -> 10, n=100 -> 20800.
- `c1`/`delta` observed with structure: `delta > 0`,
  `delta(n=100) > delta(n=1)`, and the `(minBound+8, 100)` row wraps
  (`c1 > 0`, since `delta >> 8`).
- No native-vs-JVM equality on any absolute row: native accounting
  is accurate only to about 4 KiB and other-target reads on a
  running thread ignore its nursery chunk, while JVM counts are
  exact per the formulas above.

### Limit acceptance (absence only)

Limits stay refused scope, so limit acceptance can only mean
absence: the `wrap`/`retained-wrap`/con-wrap rows drive counters
through and past `minBound` and the programs still exit 0 with all
rows printed (nothing trips, faults, or delivers). No limit
enable/disable/breach semantics exist in-tree to accept, and none
are invented here.
