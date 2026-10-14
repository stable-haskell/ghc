<!-- SPDX-License-Identifier: Apache-2.0 -->
# OffAddr 16-bit fixture

`OffAddr16Positive.hs` uses all twelve 16-bit read, write, and index primops.
The normal names use element offsets scaled by two; `Word8As` names use raw
byte offsets. The operations cover signed minimum, unsigned maximum, an
unaligned signed value, and an unaligned unsigned interior value. The
companion main is intended for native/JVM differential runs at `-O0` and
`-O1`; expected output is:

```text
-65536
131070
-65536
65538
```

This fixture was added as source only. It has not been compiled or run here.

`OffAddr16Entry.hs` provides the closed unary `Int# -> Int#` JVM entry, with
all twelve primops in four arms and explicit `realWorld#` state sequencing.
`NativeEntryMain.hs` is the separate native oracle driver; the JVM leg links
the entry module directly without an `IO`/`base` dependency in the kernel.
