<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028-oomdiag: allocation/CPU profile (bounded JFR, FIXED -Xmx1g)

Run3 SYNCED: O0 ENTRY+SLICE (WT inputs, same jars/flags as Run2b) +
`-XX:StartFlightRecording=filename=/tmp/.../run3-O0sync.jfr,`
`settings=profile,maxsize=100m,dumponexit=true`, plus `--trace-phases`,
`-Xlog:gc*`, `/usr/bin/time -l`, `timeout 600`.

- rc 1, wall 346.38s real (JFR overhead + GC variance vs Run2b 279s),
  1206.02s user, maxRSS 1276526592 B, peak 1279297216 B.
- Same OOM: `Arrays.copyOf` → `DirectClassBuilder.withMethod` →
  `Codegen.buildClass(:529)` → `Codegen.compile(:488)`. Stdout 388 B
  (JFR startup + 3x `Error in Periodic task: Java heap space` at
  323s/327s/344s; tail JFR samples may be incomplete).
- JFR file 59 MB (within 100m bound), 5 chunks, 346s. GC log 8.7 MB,
  82218 lines. Trace: codegen-compile (Slice) 345.0s, heap 1072583168 B.
- JFR event counts: `GCPhaseParallel` 1.3M, `ObjectAllocationSample`
  71668, `ExecutionSample` 13119, `OldObjectSample` 29.

## Top allocators by bytes (JFR `allocation-by-class`)

| Object type | Pressure |
|---|---:|
| java.util.LinkedHashMap$Entry | 73.52% |
| java.util.HashMap$Node[] | 15.54% |
| java.util.LinkedHashMap | 3.40% |
| jdk.internal.classfile.impl.Util$Writable[] | 2.81% |
| ImmutableCollections$ListItr | 1.29% |
| LinkedHashMap$LinkedKeyIterator | 1.08% |
| LinkedHashMap$LinkedKeySet | 0.87% |
| LinkedHashSet | 0.50% |
| Codegen$Local | 0.23% |
| byte[] | 0.13% |

89% in `LinkedHashMap$Entry` + `HashMap$Node[]` (map/set copies).
Classfile `Writable[]` only 2.81%; the terminal `Arrays.copyOf` OOM is
the last straw, not the bulk.

## Top sites by bytes (`allocation-by-site`)

| Site | Pressure |
|---|---:|
| LinkedHashMap.newNode | 73.52% |
| HashMap.resize | 15.54% |
| HashSet.<init> | 3.40% |
| Arrays.copyOf(Object[]) | 2.84% |
| freeInto (direct) | 0.49% |
| Method.alloc | 0.23% |

## Top methods by time (`hot-methods`, 13119 samples)

| Method | Samples | Pct |
|---|---:|---:|
| HashMap.putVal | 6368 | 48.54% |
| AbstractCollection.addAll | 4448 | 33.91% |
| HashMap$HashIterator.<init> | 1150 | 8.77% |
| HashMap.getNode | 235 | 1.79% |
| HashMap.resize | 148 | 1.13% |
| Codegen.freeInto | 82 | 0.63% (leaf only; callers below) |

91% of CPU in HashMap put/addAll/iterate.

## Caller stacks (the smoking gun)

`ObjectAllocationSample` (71668 events, depth 15): top Codegen frame
`freeInto(...):3383` appears 389582 times; `:3403` 59K, `:3379` 31K,
`:3376` 24K, `:3412` 19K. `buildClass:529` 3388, `compile:488` 3206.

Representative stack (weight 408.6 MB, 08:20:00Z):

```text
LinkedHashMap.newNode
HashMap.putVal ← HashMap.put ← HashSet.add
AbstractCollection.addAll ← LinkedHashSet.<init>
Codegen.freeInto(...):3376
Codegen.freeInto(...):3383 (x8 recursive)
```

`ExecutionSample` (13119 events): `freeInto:3383` 107933 occurrences;
same `putVal ← addAll ← LinkedHashSet.<init> ← freeInto:3379 ←
freeInto:3383...` chain.

## Mechanism (read-only source inspection)

`Codegen.freeInto` (`Codegen.java:3338-3414`) copies `LinkedHashSet`s
at every `CaseE` (`b2 = new(bound)` line 3376, per-alt `b3 = new(b2)`
line 3379) and every `LetE` (`b2`, `joins2`, per-Closure `b3` lines
3387-3403). Each copy is O(|bound|); bound grows with nesting depth.
`freeExpr` → `freeInto` is called per `freeCont` per `materialize` per
case, repeatedly over the same large O0 expressions. For O0's 466 KB
unoptimized binds with deep case/let nesting, this is quadratic in
expression size, churning 89% of bytes and 91% of CPU in map copies
inside `codegen-compile`, exhausting -Xmx1g before `ClassFile.build`
completes. The `Arrays.copyOf` OOM in `DirectClassBuilder.withMethod`
is where the heap finally gives out, not the allocator.

O1 avoids it via 7x smaller avg binds (10 KB vs 80 KB) + worker/
wrapper splitting that reduces nesting/bound size per `freeInto` call.
See `20-input-shape.md`.
