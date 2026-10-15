<!-- SPDX-License-Identifier: Apache-2.0 -->
# Exact vector FMA selected-lane corpus preparation

Status: source preparation only. No GHC, frontend, native or JVM execution has
run for these files. This is a new target-side vector acceptance input, not an
oracle or a weighted-sum model. No compatibility, native-vector parity,
successful compilation or runnable producer-route claim is made.

The independent scalar oracle is commit
`68846bcb8210867e076870bce91c7f1933ef4bdf`, module `FmaExactOracle` (SHA-256
`3b221105d9addca259b6d68252804af088c39e15a74b20798c0d26664cc429dc`).
Its two 24-row input tables are copied exactly here. Its source, launcher,
expectations, the earlier sealed FMA model and all production files remain
untouched. This module neither imports that oracle nor computes expected values.

## Actual vector path

For each shape, `packInputs<Shape>` packs all physical lanes. Operand triple
for lane j is table row `(baseRow+j) mod 24`; no splat or scalar-FMA substitution
is used. Each lane in one vector receives a distinct triple row (L <= 16 < 24),
although legitimate zero/NaN/boundary cases can repeat an individual operand.
`apply<Shape>` receives three runtime vectors and invokes exactly the selected
vector FMA primitive. `run<Shape>` unpacks the result, selects one physical lane
with explicit case arms, then returns that lane's raw bits or NaN flag.
No checksum, sum or other lane aggregate reaches the observation.

Input selectors, packing helpers, vector operation helpers, lane observation
helpers, decoder and exported entry have NOINLINE boundaries. This expresses
runtime-operand intent; surviving primitive nodes and full lane transport still
require actual post-STG capture and compiled execution. A source-only check is
not evidence that optimization or backend lowering preserves those sites.

Pinned GHC 9.14 revision `2c2ebfa8a18a017f023d3681efc98e6731281abd` defines
`FLOAT_VECTOR_TYPES` at `compiler/GHC/Builtin/primops.txt.pp:4117-4120`,
pack/unpack at 4139-4148 and all four vector FMA templates at 4289-4312.
For shape V with L scalar lanes S, pack has type `(# S,...,S #) -> V`,
unpack has type `V -> (# S,...,S #)`, and every FMA has type `V -> V -> V -> V`.

Source constraint: pinned `libraries/base/src/GHC/Exts.hs:117-151` explicitly
hides all 24 vector FMA names from its `GHC.Prim` re-export. Accordingly this
module imports only those 24 names directly from `GHC.Prim`; types, pack/unpack,
bitcasts and scalar classification come from `GHC.Exts`. This is an ordinary
pinned-GHC primitive import, with no FFI, private RTS header or emulation.
Legacy `VecFmaEdgeSlice` also uses these names but its unqualified GHC.Exts-only
source is not proof of successful compilation for the pinned source profile.

The 24 concrete calls, in stable shape/variant order, are:

- `fmaddFloatX4#`, `fmsubFloatX4#`, `fnmaddFloatX4#`, `fnmsubFloatX4#`.
- `fmaddFloatX8#`, `fmsubFloatX8#`, `fnmaddFloatX8#`, `fnmsubFloatX8#`.
- `fmaddFloatX16#`, `fmsubFloatX16#`, `fnmaddFloatX16#`, `fnmsubFloatX16#`.
- `fmaddDoubleX2#`, `fmsubDoubleX2#`, `fnmaddDoubleX2#`, `fnmsubDoubleX2#`.
- `fmaddDoubleX4#`, `fmsubDoubleX4#`, `fnmaddDoubleX4#`, `fnmsubDoubleX4#`.
- `fmaddDoubleX8#`, `fmsubDoubleX8#`, `fnmaddDoubleX8#`, `fnmsubDoubleX8#`.

## Exhaustive selector bijection

Exports are `entry :: Int# -> Int#`, `scalarSelector :: Int# -> Int#`, and
`selectorCount :: Int` (= 8065). No native launcher is included.

| Shape index | Shape | L | Offset | Valid selectors | Observations |
|---|---|---:|---:|---|---:|
| 0 | FloatX4 | 4 | 0 | 0..767 | 768 |
| 1 | FloatX8 | 8 | 768 | 768..2303 | 1536 |
| 2 | FloatX16 | 16 | 2304 | 2304..5375 | 3072 |
| 3 | DoubleX2 | 2 | 5376 | 5376..5759 | 384 |
| 4 | DoubleX4 | 4 | 5760 | 5760..6527 | 768 |
| 5 | DoubleX8 | 8 | 6528 | 6528..8063 | 1536 |

For each shape with its offset and lane count L:

`n = offset + 2*((24*variant + baseRow)*L + lane) + obs`

- variant 0,1,2,3 = fmadd,fmsub,fnmadd,fnmsub.
- baseRow = 0..23; lane = 0..L-1.
- obs = 0 for result bits, 1 for separately observed NaN classification.

The inverse takes k=n-offset, obs=k mod 2, t=k div 2, lane=t mod L,
caseRow=t div L, baseRow=caseRow mod 24, variant=caseRow div 24.
There are `(4+8+16+2+4+8)*4*24*2 = 8064` distinct observation selectors,
with no unused valid positions. Selector **8064** is the default probe, so the
complete later consumer must check **8065** results. Both exported functions
return -1 for every negative or >=8064 selector; no mask aliases invalid inputs.

For each valid selector, the independent scalar lookup index is exactly:

`192*obs + 96*width + 24*variant + ((baseRow+lane) mod 24)`

Here width=0 for the three Float shapes and 1 for the three Double shapes.
`scalarSelector` implements only this index mapping; it never supplies expected
result bits. The default's -1 mapping lies outside the scalar output table;
check the vector default result against explicit -1 separately (the scalar
entry also returns -1 for invalid selectors). Across all shapes every scalar
case is selected at every physical lane of each matching shape.

## Frozen observation policy and exact input tables

NaNs canonicalize to `0x7fc00000` (Float) or `0x7ff8000000000000` (Double),
with separate self-inequality classification 1. No NaN payload or sign is
constrained. All non-NaNs keep exact raw bits, including signed zeros,
subnormals and infinities; their classification is 0. Float Word32# bits are
zero-extended through Word# into Int# on the frozen 64-bit machine model.
Double Word64# bits are viewed as signed Int# patterns. Bits and flags are
separate entry calls to the same deterministic case, not a flag inferred by
parsing the returned bits. No decimal floating-point conversion is used.

The raw (x,y,z) triples below are the sealed scalar corpus's inputs, not
expected outputs. Each lane rotates through this same table with the formula
above; all four variants receive the selected triple unchanged.

| Row | Purpose | Float x,y,z | Double x,y,z |
|---|---|---|---|
| 0 | product cancellation, negative z | 3f800001,3f7ffffe,bf800000 | 3ff0000000000001,3feffffffffffffe,bff0000000000000 |
| 1 | product cancellation, positive z | 3f800001,3f7ffffe,3f800000 | 3ff0000000000001,3feffffffffffffe,3ff0000000000000 |
| 2 | square residual | 3f800001,3f800001,bf800002 | 3ff0000000000001,3ff0000000000001,bff0000000000002 |
| 3 | halfway, even significand | 3f800000,3f800000,33800000 | 3ff0000000000000,3ff0000000000000,3ca0000000000000 |
| 4 | halfway, odd significand | 3f800001,3f800000,33800000 | 3ff0000000000001,3ff0000000000000,3ca0000000000000 |
| 5 | +0,+1,-0 | 00000000,3f800000,80000000 | 0000000000000000,3ff0000000000000,8000000000000000 |
| 6 | -0,+1,+0 | 80000000,3f800000,00000000 | 8000000000000000,3ff0000000000000,0000000000000000 |
| 7 | -0,-1,-0 | 80000000,bf800000,80000000 | 8000000000000000,bff0000000000000,8000000000000000 |
| 8 | +0,-1,-0 | 00000000,bf800000,80000000 | 0000000000000000,bff0000000000000,8000000000000000 |
| 9 | subnormal halfway | 00000001,3f000000,00000001 | 0000000000000001,3fe0000000000000,0000000000000001 |
| 10 | half min-subnormal | 00000001,3f000000,00000000 | 0000000000000001,3fe0000000000000,0000000000000000 |
| 11 | max-subnormal to min-normal | 007fffff,3f800000,00000001 | 000fffffffffffff,3ff0000000000000,0000000000000001 |
| 12 | subnormal residual | 00800000,3f000000,807fffff | 0010000000000000,3fe0000000000000,800fffffffffffff |
| 13 | deep underflow with -0 | 00800000,00800000,80000000 | 0010000000000000,0010000000000000,8000000000000000 |
| 14 | overflow cancellation | 7f7fffff,40000000,ff7fffff | 7fefffffffffffff,4000000000000000,ffefffffffffffff |
| 15 | overflow/cancellation mirror | 7f7fffff,40000000,7f7fffff | 7fefffffffffffff,4000000000000000,7fefffffffffffff |
| 16 | exact max-finite cancellation | 7f7fffff,3f800000,ff7fffff | 7fefffffffffffff,3ff0000000000000,ffefffffffffffff |
| 17 | infinity times zero | 7f800000,00000000,3f800000 | 7ff0000000000000,0000000000000000,3ff0000000000000 |
| 18 | opposite infinities | 7f800000,3f800000,ff800000 | 7ff0000000000000,3ff0000000000000,fff0000000000000 |
| 19 | negative infinity operand path | ff800000,bf800000,ff800000 | fff0000000000000,bff0000000000000,fff0000000000000 |
| 20 | quiet NaN in x | 7fc12345,40000000,3f800000 | 7ff8123456789abc,4000000000000000,3ff0000000000000 |
| 21 | signaling NaN in y | 3f800000,7f800001,bf800000 | 3ff0000000000000,7ff0000000000001,bff0000000000000 |
| 22 | negative quiet NaN in z | 3f800000,40000000,ffc54321 | 3ff0000000000000,4000000000000000,fff8fedcba987654 |
| 23 | asymmetric signed finite | bfc00000,40100000,3f400000 | bff8000000000000,4002000000000000,3fe8000000000000 |

## Qualification and integration still pending

A later Main decision must explicitly adopt this new corpus's producer route.
ADR0024's existing INTDIV-only `--jstg-only` exception does not authorize an FMA
capture. No new exception, native transparency or vector-platform support is
implied here. Do not run a native vector backend merely to obtain expected
values: the independent scalar-GHC oracle is the intended exact mathematical
observation reference; native-vector parity remains unclaimed.

After an explicit resource grant and route adoption, capture the actual module
with the pinned frontend and retain complete document closure, source/tool
hashes and effective flags. Establish all 24 vector FMA sites with the expected
three matching vector operands and result shape, six packs/unpacks and the
runtime selected-lane path. Compile the real entry and drive every selector
0..8064 under frame checking, bounded execution and owned cleanup. Compare
all 8064 values with independently captured scalar output via the mapping
above, plus the explicit default -1. Assert both NaN flags and bits, retaining
every shape/variant/baseRow/lane/obs identity; do not replace exact observations
with a weighted aggregate. Preserve independent native outputs, failures and
protected expectations. No source/compiler/FE/JVM result is recorded yet.

## Prepared compiled-entry consumer

Two test-only Java sources now prepare the actual execution leg:
`jvm/compiler/test/ghcjvm/compiler/FmaExactHaskellCheck.java` and
`jvm/compiler/test/ghcjvm/rts/FmaExactHaskellBridge.java`. They have not been
typechecked or executed. The existing compiler-test classpath must supply the
compiler, RTS and ASM dependencies; Main owns build/reg-suite wiring. Under the
existing bounded JDK 25 driver, the only supported argument forms are:

```
ghcjvm.compiler.FmaExactHaskellCheck --jstg FmaExactVector.jstg.json [HOME.jstg.json ...] NATIVE-SCALAR385.out
ghcjvm.compiler.FmaExactHaskellCheck --haskell PROGRAM.jar NATIVE-SCALAR385.out
```

`--jstg` calls current `Main.compile` with every supplied home document together.
`--haskell` loads the program JAR entries. Both use the ordinary Linker to resolve
`FmaExactVector.entry` with formal arity 1 and `[int] -> [int]`. Missing,
inconsistent or refused document/link closure is a failure; no placeholder
document, ambient Haskell module or model function supplies the entry.
Unknown modes/options and incomplete argument forms fail. File arguments that
start with a dash must be spelled with an explicit path such as `./-file`.

The last argument is always the **independent native scalar 385-row output**,
not an expanded vector expectation file. The consumer validates the complete
oracle before compiling or executing a target: at most 16 KiB, ASCII, exactly
385 LF-terminated rows, indices 0..384 in order, one space between canonical
signed-64 decimal columns, Float-bit rows 0..95 in unsigned Word32 range,
classification rows 192..383 equal to 0 or 1, matching bits/classification and
the fixed canonical NaN words, and default row 384 equal to -1. No NaN payload
normalization or other repair is applied to an oracle or observed target value.

The Java consumer independently freezes shape offsets `0,768,2304,5376,5760,6528`
and lane counts `4,8,16,2,4,8`. It decodes every vector selector using this
README's formula and compares the actual returned long with the corresponding
scalar row. It does not execute or trust target `scalarSelector`. Selector 8064
is compared with scalar default row 384 (-1). Before the printed sweep, one
additional actual entry call with selector -1 must equal that same independent
default row. This negative-boundary probe is silent, giving 8066 actual calls
while preserving exactly 8065 printed rows. A mismatch names the shape,
variant, base row, lane, observation and scalar index. Only a matched actual
value is emitted as `n value`, once per selector, with no PASS trailer or sum.
Successful complete stdout would contain exactly 8065 LF-terminated rows;
partial stdout accompanying a failed run is not a passing result.

Each bridge call creates a fresh single-capability Scheduler and fresh root
with checking enabled, fuel 100000 and explicit-stack limit 1000. The startup
lifted-result stop frame is replaced with a real one-word/zero-reference result
frame. That frame captures the returned `w[0]` once and pops itself through the
ordinary Dispatcher return protocol. A bare DONE without this receipt cannot
produce a value. The bridge accepts ordinary scheduler YIELD/resume, bounded
by 500 dispatches per selector, and fails on blocking, fault, raise, idle/no
result, leftover stack or exhausted dispatch budget. Every call unbinds its
carrier and shuts down its owner on success or failure; cleanup failures retain
the original failure. No scheduler, register bank or stack is reused between
selectors. External wall/CPU/RSS/output caps still belong to the existing driver.

## Independent expected-output expansion before target execution

Main must retain the native O0/O1 385-row captures independently, validate their
agreement under the declared scalar profile, and bind their hashes. Main then
creates and hashes the expanded 8065-row expected output **before** the target
run, in separate evidence or reg-suite wiring. No old oracle or golden changes
are part of these sources. The independent expansion is this fixed enumeration:

```
for each (width,L,offset) in [(0,4,0),(0,8,768),(0,16,2304),
                            (1,2,5376),(1,4,5760),(1,8,6528)]:
    for variant in 0..3, baseRow in 0..23, lane in 0..L-1, obs in 0..1:
        n = offset + 2*((24*variant + baseRow)*L + lane) + obs
        scalar = 192*obs + 96*width + 24*variant + ((baseRow+lane) mod 24)
        emit n + " " + signed_decimal(native385[scalar]) + LF
emit "8064 -1" + LF
```

The native input is immutable during this expansion. Never obtain expected
values or lookup indices from the target's entry, scalarSelector, JVM FMA
helper, observed stdout, checksum or a post-failure normalizer. Future
`haskell-diff` wiring must compare target stdout with this independently
expanded file; feeding the scalar 385-row file directly to that byte comparison
would have the wrong format. The consumer itself still takes the native385
file and performs its own exact per-selector comparison. Producer-route
adoption, actual captured site/ABI evidence, Java typechecking and real JVM
agreement remain pending; source-only synthetic parser/map checks do not
qualify those outcomes.
