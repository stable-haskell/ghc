# Muse memory narrow-mix fixture

Independent Haskell input for the cross-entrypoint narrow CAS boundary:
the same pinned lane is driven through both `casInt8Array#` /
`casInt16Array#` and `atomicCasWord8Addr#` / `atomicCasWord16Addr#`
(the `Addr#` comes from `mutableByteArrayContents#` on the same pinned
array, exactly as in `SubwordAddrCasEntry`).

Status: native oracle CAPTURED by Root (see History); JVM
compiled-Haskell leg still UNRUN (no febuild/diff against the
installed prefix has been executed; the native observation below is
not installed-JVM qualification and not an official harness pass).

## Profile bindings

- Source GHC 9.14 (pinned commit `2c2ebfa8a18a017f023d3681efc98e6731281abd`),
  base 4.22, JSTG 2.2 draft, RTS 0.4 draft, JDK 25, macOS arm64 LE.
- `MuseMemoryNarrowMixEntry.entry :: Int# -> Int#`, selectors 0-15
  (even = second-operation witness, odd = final lane via the opposite
  path from the last writer), fallback `-987654321#`.
- `MuseMemoryNarrowMixNativeMain` prints `selector observation value`
  rows for selectors 0-7 x observations 0-1 (16 rows).

## Native oracle rows (captured, confirmed)

```
0 0 52
0 1 86
1 0 52
1 1 86
2 0 187
2 1 -69
3 0 -69
3 1 187
4 0 22136
4 1 -25924
5 0 22136
5 1 39612
6 0 1
6 1 1
7 0 1
7 1 1
```

Derivation notes: 8-bit wins move lane 1 `0x12 -> 0x34 -> 0x56`
(both views coincide below the high bit); 8-bit losses leave `0xBB`,
which reads `-69` through the `Int8#` view (`readInt8Array#`,
loss witness) and `187` through the `Word8#` view
(`readWord8OffAddr#`, loss witness); 16-bit wins move index 1
`0x1234 -> 0x5678 -> 0x9ABC`, second witness `22136` in either
view, final `-25924` through the `Int16#` view (`readInt16Array#`)
and `39612` through the `Word16#` view (`readWord16OffAddr#`);
16-bit losses leave `0x0001`. No thread concurrency in this
fixture; the Java regression `MuseMemoryNarrowMixCheck` pins the
concurrent leg (Root: PASS, 45 checks, exit 0, empty stderr).

## History (preserved; do not rewrite)

- Commit `355d1af7b` shipped this fixture with a hand-derived,
  UNCONFIRMED oracle that read `3 1 -69` and `5 1 -25924`.
- Root's native capture (fresh pinned-GHC `-O0 -rtsopts` compile of
  the exact `355d1af7b` fixture under the qualified native
  tool/sandbox route; program exit 0, empty stderr; 16 rows retained)
  produced `3 1 187` and `5 1 39612` instead; the other 14 rows
  matched byte for byte. The cohort assertion therefore FAILed on
  the two hand-oracle rows.
- Adjudication (contract, not runtime defect): both rows read the
  final lane through the Addr path (`readWord8OffAddr#` /
  `readWord16OffAddr#`), whose witnesses zero-extend per the retained
  pinned primop semantics (`NarrowAddrCasCheck`,
  `SubwordAddrCasCheck`); the hand oracle had wrongly applied the
  signed ByteArray view. The executable fixture and the Java
  assertions were correct as written and are unchanged; only this
  README table, the derivation notes, and the entry-file comments
  were corrected. The original `355d1af7b` table and the initial
  external report stay in history as provenance.

## Rerun recipe (Root-owned; reference only)

Native oracle recapture (reference flags from the captured run;
execute only under the qualified native tool/sandbox route):

```
ghc -O0 -rtsopts MuseMemoryNarrowMixNativeMain.hs -o memory-native
./memory-native +RTS -M384m -RTS
```

Expected: exit 0, empty stderr, the 16 rows above on stdout.
Direct-Java concurrent leg (reference flags from the W5 direct-java
leg; compile the test module alone against the unchanged qualified
RTS jar, no RTS rebuild):

```
javac --release 25 -Xlint:all -Werror <rts-test-sources>
java -Xmx384m -XX:ActiveProcessorCount=4 -Xverify:all --enable-native-access=ALL-UNNAMED \
  -cp <rts-outroot> ghcjvm.rts.MuseMemoryNarrowMixCheck
```

Expected: exit 0, final line `muse-memory-narrow-mix-checks 45`.
A JVM compiled-Haskell (febuild/diff) leg for this fixture does not
exist yet and is Root/coordinator-owned at integration; nothing here
claims it.

The maintained prebuilt-class selector is `make rts-memory-narrow-mix-check`
under the existing shared controller (see root USAGE).
