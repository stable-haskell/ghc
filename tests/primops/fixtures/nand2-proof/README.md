# fetchNand generated-continuation proof sources (NAND2)

STATUS: **blocked-on-nand-adoption**. The `.hs` files in this directory
are authored for review and parked unexecuted: zero GHC compilations or
executions were performed in the authoring lane (Lane D constraint: no
compilation or execution of project code; source reads plus stdlib text
inspection only). The scalar model (`Nand2ScalarModel.py`) and its suite
(`tests/primops/test_nand2_scalarmodel.py`) are STAGED (pure stdlib
Python, no GHC/java/nix/network); the coordinator runs all
qualification.

## Lineage (retained)

Base sources verified by full SHA-256 at authoring time (matches the D5
contract bindings byte-exactly where bound):

- `/tmp/ROOT-NAND-TWO-NEXT-CONTRACT.md`
  `224ab4672226a7402f145254e20801dee0b7afb0b13d5da0989a592d0b2b4fa2`
  (matches the goal 0024 `SHA224ab467` citation)
- `primops/vendor/primops.txt.pp`
  `8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a`
  (exact D5 binding match; `fetchNandIntArray#` :2355-2363,
  `fetchNandWordAddr#` :2555-2563)
- `docs/adr/0022-bytearray-atomic-storage-ordering.md`
  `803a76c2e5e41eb39c8f6c20b7de7023e4ae2452cc2e968e32fdbdd03e0d8650`
  (exact D5 binding match)
- `tests/primops/fixtures/offaddratomic/OffAddrAtomicSlice.hs`
  `6ebfc5fb10812e92dafd918bc0186f9dc97f4f159bf53bc87d248e1036c241b7`
  (worker idiom; default probe `987654321#` convention)
- `tests/primops/fixtures/bytearray-atomic/ByteArrayAtomicSlice.hs`
  `dd3fc6a305f85e2bc722fbf238c10b1d445ad11a256c801202f767384e1942b7`
  (array atomic idiom)
- Proof-staging shape: retained Lane B STRUCT/MEM180 outputs
  (`VecStruct*` model/entry/bounce, MEM180
  slice/entry/native-main/scalar-model/driver), read-only.

Verified absent before authoring: `tests/primops/fixtures/nand2-proof/`,
`tests/primops/test_nand2_*`, and any `Nand2*`/`nand` file under
`tests/`, `jvm/`, `primops/`. Both fetchNand names are unimplemented on
this tip (`primops/implemented-names.txt` has the fetchAdd/Sub/And/Or/Xor
siblings but zero `nand` rows); every other primop referenced here is
implemented (newByteArray#/newPinnedByteArray#, mutableByteArrayContents#,
write/read/atomicRead IntArray#, atomicWrite/atomicRead WordAddr#,
plusAddr#, touch#, int2Word#, word2Int#).

## Files

- `Nand2Slice.hs` — 25 workers: 6 heap-array singles, 6 pinned-array
  singles, 2 nonzero-index singles (heap idx 2, pinned idx 3), 6 live
  pinned Addr singles (lane 0), 3 sequential double-NAND workers, and 2
  adjacent-cell sentinel workers. Every worker takes its NAND operand as
  the `Int#` argument and folds old witness(es) plus the final read into
  one `Int#`.
- `Nand2Model.hs` — pure Haskell reference mirroring the slice
  worker-for-worker (`nandNew`, per-arm init/operand tables, `armModel`).
- `Nand2ModelMain.hs` — model oracle printer (same rows as the native
  launcher, needs no NAND support).
- `Nand2Entry.hs` — `entry :: Int# -> Int#`, arms 0-24 plus the default
  probe (`987654321#`).
- `Nand2NativeMain.hs` — native oracle launcher (arms 0-25).
- `Nand2ScalarModel.py` — staged scalar-model differential driver
  (cell-array simulation vs closed-form arithmetic on all 25 arms plus
  parked-source lints; emits `expected.json`, `coverage.json`,
  `lint.json`).
- `README.md` — this file.

Committed companion outside this directory:

- `tests/primops/test_nand2_scalarmodel.py` — 22-test suite (staged,
  discovered by `primops-check`). Shared registration (family JSON,
  Specs, reg case, Loader rows, inventory, Make leaf, memory-order row)
  is coordinator-owned and deliberately absent here.

## Coverage

All 25 arms pin exact old/new bit patterns per the D5 discriminator:

- Inits 0, -1/all-ones, MAX, MIN, and the complementary alternating
  masks ALT0 (`0x0F0F...`) / ALT1 (`0xF0F0...`), over heap array, pinned
  array, and live pinned Addr.
- Nonzero array indices (heap 2, pinned 3), exercising word scaling.
- Two sequential NANDs (heap, pinned, Addr; pinned ALT0 first operand,
  arm operand second).
- Adjacent-cell sentinels (heap guards at indices 1/3 around target 2;
  Addr guards at lanes +8/+16 around lane 0).
- Every NAND stage returns an old witness distinct from the new cell
  value (return-new mutants fail); NAND never equals AND on any arm
  (complement-of-AND); the suite level discriminates OR, XOR, and
  return-new folds. Complementary masks make OR agree with NAND on the
  ALT arms by construction (pinned as a documented property, not a gap).

## Construction constraint (NAND-only)

The corpus references exactly the two held NAND names plus
already-implemented primops: a dedicated lint fails if any other
`fetch*` primop is referenced by corpus code. Every span is in-bounds by
construction (32-byte arrays, indices 0-3, 8-aligned lanes). Execution is
single-threaded and sequential, so the CX succeeds on the first attempt
and no YIELD is observable here (the JVM profile is fail-closed on
invalid storage while native bounds are unchecked, so faulting arms
would diverge by design and are absent).

## Claim boundary

This corpus pins sequential success-path old/new exactness plus
generated return-continuation delivery (the old witness must arrive
exactly once through the compiled `(# s, r #)` continuation into the
fold). Retry/YIELD/resume-continuation liveness, SC/ordering, contention
linearization, negatives, and mixed native/Pin paths stay owned by the
RTS/Check legs and the coordinator per D5 discriminators 2-5. There is
no Bounce twin: NAND has no deterministic Haskell-level yield trigger
(unlike STRUCT's MVar twin), so a live-across-resume Haskell probe would
be nondeterministic by design.

## Run staged (coordinator-owned; NOT run in the authoring lane)

```sh
# Scalar model: 25/25 arms agree + all lints green, emits JSON to OUTROOT.
python3 tests/primops/fixtures/nand2-proof/Nand2ScalarModel.py \
  --outroot /tmp/nand2-proof-out

# Committed suite (also runs under primops-check discovery).
python3 -m unittest tests.primops.test_nand2_scalarmodel -v
```

## Run post-adoption (parked recipe, do not run before the gate)

Gate: coordinator-owned D5 NAND integration (AtomicNandOps/
AtomicNandResume/AtomicNandCheck, NandFamily, `primops/families/nand.json`,
the two Specs, registration, handler, Loader rows, inventory, Make leaf,
memory-order row).

1. Native oracle capture with the pinned GHC 9.14
   (`artifacts/native-ghc/manifest.json`):
   `Nand2Slice.hs + Nand2NativeMain.hs` at `-O1`, stdout lines
   `n fold` for arms 0-25; byte-compare folds against
   `/tmp/nand2-proof-out/expected.json` and against the
   `Nand2ModelMain` rows (model-vs-native-slice).
2. JVM FE builds of `Nand2Entry.entry` at `-O0` and `-O1`
   (`Nand2Slice.hs + Nand2Entry.hs`).
3. Entry differentials `diff-O0`/`diff-O1` (native vs JVM, 25 arms +
   default probe; no UNDEF expected).
4. Coordinator adopts the shared registration (reg case with native +
   febuild + diff legs mirroring `offaddr.json`/`vecoffaddr-nmem-hs.json`
   shape) and flips case status per review.

## File inventory (sha256 at authoring)

- `Nand2Slice.hs` (364 lines)
  `2097162715eaebb4993c52fa9b64851a01d48c735a5d1b5b7be8844a0db11947`
- `Nand2Entry.hs` (58 lines)
  `20ec9183e6d6621856c659d1006854d4824ea40dae0c164f9af5813395011bea`
- `Nand2NativeMain.hs` (18 lines)
  `ccad4d8ac976483406f51fb3e65fcf0c19a6815d1d7bf9121e59d54170a8d6d3`
- `Nand2Model.hs` (153 lines)
  `58c8bf54497673d14cb2a6fa66b476645b733e8c2c79eaaa5f4f4e7b978d99f5`
- `Nand2ModelMain.hs` (16 lines)
  `7c871cfdb250a175a419009f1de11a69bbcb2ff7e5fdd0424db850a7fb14ec70`
- `Nand2ScalarModel.py` (598 lines)
  `3b9eac2ed3b1fa15afebb340ddc8afe0cdba3b48baac8f41d69fb13f9da9704d`
- `tests/primops/test_nand2_scalarmodel.py` (303 lines)
  `51a10404b9c0f5a7b5b0fbe479a676fc565402e423a4c005760c5dccfaf9e3fe`

(This README is excluded from its own inventory to avoid self-hash churn.)
