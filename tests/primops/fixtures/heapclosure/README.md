<!-- SPDX-License-Identifier: Apache-2.0 -->
# HeapClosure scalar fixture (0028-heapclosure)

Status: `partial`. Source shapes for the partial `closureSize#` slice,
plus post-force `closureSize#` observations on fresh ordinary
constructors. JVM size pins live in `HeapClosureSizeCheck`; this fixture
pins the Haskell constructors, their value projections, and the
per-runtime size observations.

## Files

| File | Role |
|---|---|
| `HeapClosureScalarEntry.hs` | `Triple` (`Word8#`/`Addr#`/`Word8#`), `HCNothing` (nullary), `HCPair` (`Int#`/`Word8#`): strict fields, `NOINLINE` builders, scrutinising `NOINLINE` projection entries, runtime-derived inputs; plus post-force `closureSize#` observers (`tripleSize`/`nothingSize`/`pairSize` via `sizeEntry`) |
| `HeapClosureScalarMain.hs` | Native/JVM driver printing one `sel value` row per selector, then one `size sel words` row per selector |

## Contract rows

Both runtimes must print exactly (value projections):

```text
0 11
1 108
2 26
```

Size rows (`size 0`/`size 1`/`size 2`) are independent per-runtime
observations of post-force `closureSize#` on fresh
`Triple`/`HCNothing`/`HCPair`. Their values are UNCOOKED: no expected
size is recorded here and no native-vs-JVM size equality is claimed
until real runs exist on each runtime. The JVM pins (`Triple` 4,
`HCNothing` 2, `HCPair` 3 words) are logical-layout pins, not native
predictions.

No addresses are printed. GHC compile and native execution are queued
behind the heavy lease (compile requested via the coordinator on
release); native-vs-JVM row equality and nullary/static/
minimum-padding native validation are Root-owned (out of slice
budget): the slice performs no GHC capture. Claims stay PARTIAL: no
unpackClosure/compact/BCO/full-closureSize claim follows from this
fixture.
