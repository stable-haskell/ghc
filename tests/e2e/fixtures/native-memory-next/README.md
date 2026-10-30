<!-- SPDX-License-Identifier: Apache-2.0 -->
# native-memory-next: unsafeThaw aliasing family (PREPARATION ONLY)

## Chosen family

`unsafeThawArray#` / `unsafeThawSmallArray#` — the in-place
immutable-to-mutable aliasing contract ("without copying").

## Exact contract (pinned source, read-only)

Pinned GHC source (`primops/vendor/primops.txt.pp`, rev `2c2ebfa8`):

- `UnsafeThawArrayOp "unsafeThawArray#"`: `Array# a -> State# s -> (# State# s, MutableArray# s a #)` —
  "Make an immutable array mutable, without copying."
  `out_of_line = True`, `effect = ReadWriteEffect`.
- `UnsafeThawSmallArrayOp "unsafeThawSmallArray#"`: `SmallArray# a -> State# s -> (# State# s, SmallMutableArray# s a #)` —
  "Make an immutable array mutable, without copying."
  `out_of_line = True`, `effect = ReadWriteEffect`.

Implementation (already landed, NOT touched by this preparation):

- Emitter: `jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java`
  (`unsafeThaw` closure shared by both primops).
- RTS: `jvm/rts/src/ghcjvm/rts/HsArray.java` (`unsafeThaw()` clears the
  informational frozen flag on the same closure).
- Family claims: `primops/families/array.json` (`UnsafeThawArrayOp`,
  `UnsafeThawSmallArrayOp`; plain emitters, no control effect, no parks).

## Why this is the ONE truly uncovered ready family

Gap analysis (goals 0011/0024 memory/atomic coverage, read-only):

- Every other Goal 0011/0024 memory/atomic lane has a retained executable
  differential: `arrayview` (accepted: clone/thaw views + ENTER
  regression), `arraysize` exec (copy/size/shrink-small), `mutvar-atomic`,
  `bytearrayatomic` (accepted), `offaddratomic` (accepted), `addrcopy` /
  `bytearrayaddrcopy` / `bulk` (accepted), `ArrayFreezeVsUnsafe`,
  `ArrayClone`, `ArrayRW`, `SmallArrayRW`, `MutVarCas`, stable/touch/keepAlive
  corpora, plus the contents/keepAlive/wide-char slices owned by in-flight
  writers (not touched here).
- `unsafeThawArray#` / `unsafeThawSmallArray#` have emitter + RTS + Spec-shape
  coverage ONLY: `ArrayViewCheck` ViewOp shapes plus size observations in
  `ArrayViewEntry`/`ArrayViewExec`/`ArrayViewNativeMain` arms 2 and 5.
  A copying (non-aliasing) thaw passes all of that: the load-bearing
  "without copying" alias semantic — a write through the thawed handle is
  visible through the original frozen alias — has zero retained executable
  coverage (no conformance case, no e2e fixture/pipeline, no exec test,
  no reg manifest leg).
- Ready: exact source contract above, deterministic single-threaded
  observable, no new primop/ABI/RTS work needed, no overlap with the
  cgrun007/algebraic lanes or any in-flight writer slice.

Out of scope for this preparation (explicitly NOT claimed): thread-safety of
concurrent thaw+write (data race by definition), thaw of an array still
referenced by a live mutator (caller contract), size changes through the
thawed handle.

## Independent oracle

Pinned native GHC from `artifacts/native-ghc/manifest.json` (same oracle as
the `pinned_bytearray_overlap` and `arraysize` differentials), at `-O0` and
`-O1`. O0 and O1 must agree byte-exactly before any JVM comparison.

## Regression inputs (`Main.hs`, same harness shape as `pinned_bytearray_overlap`)

Four self-checking arms, each `NOINLINE` at the STG boundary. Per the senior
contract review, NO arm reads through an obsolete pre-thaw handle: after
`unsafeThawArray#`/`unsafeThawSmallArray#` the frozen input is never touched
again (its caller contract forbids further use, so an obsolete-alias read
cannot serve as a portable native-GHC differential oracle). All content reads
go through live handles or a supported re-freeze:

1. Array roundtrip: freeze `[10,20,30]`, thaw, write index 1 to `99` through
   the thawed handle, `sizeofMutableArray#`, re-freeze, read indices 0/1/2
   through the NEW frozen array. Model: `(99, 10, 30, 3)`.
2. Small-array mirror with `SmallArray#` primops. Model: `(99, 10, 30, 3)`.
3. Second thaw: freeze, thaw, write index 0 to `77`, freeze, thaw again,
   write index 1 to `88`, freeze, read both through the final live frozen
   array. Model: `(77, 88)` (repeated thaw/freeze transitions preserve
   earlier writes; no obsolete handle is read at any step).
4. Empty boundary: thaw of a zero-length array/small array, size queries
   only (no reads). Model: `(0, 0)`.

The load-bearing "without copying" alias semantic (a write through the
thawed handle visible through the original frozen alias) is NOT asserted as
upstream-compatible Haskell acceptance here: it requires the undefined
obsolete-alias read. It belongs to an internal JVM RTS identity/no-copy
regression (e.g. `HsArray.unsafeThaw` clearing the flag on the same closure)
where the selected-profile identity contract can be asserted safely.

Predicted stdout (UNRUN — native/JVM execution owed, see below):

```text
ok array thaw write freeze roundtrip preserves content
ok small thaw write freeze roundtrip preserves content
ok second thaw after freeze preserves earlier writes
ok empty thaw has size zero
```

The checked-in `expected.stdout` carries these exact predicted bytes;
sha256 `965847895a3e47daf14b8bfd2949db50a1643a4cde8de7301479f522c48e5e80`
(computed from the checked-in bytes, not observed from execution).

## Requested follow-up path (coordinator-owned)

1. Compile `Main.hs` with the pinned oracle GHC at `-O0`/`-O1`; confirm the
   predicted bytes above and freeze the observed sha256 in the new pipeline
   test (do NOT weaken the model on mismatch — file a finding instead).
2. Add ONE e2e pipeline test (mirroring
   `test_native_pinned_bytearray_overlap_pipeline.py`) plus ONE reg manifest
   (`unsafe-thaw-alias.json`, native + febuild + haskell-diff legs); no
   shared-path edits beyond what the coordinator owns.
3. If the JVM side diverges, the fix belongs to `HsArray`/emitter owners,
   not to this fixture.

## Status

PREPARATION ONLY. No test driver, manifest, inventory, RTS, ABI, or shared
change is included. Native O0/O1 and JVM execution are UNRUN.
