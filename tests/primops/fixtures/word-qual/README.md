# word-qual phase 1: frozen bound-input corpora (Goal 0024)

Light prep only: freeze the qualification input bound for the 34
registered Word64/bit operations, prove the frozen files agree with the
existing check drivers and native mains, and stage the exact phase-2
capture plan. No native builds and no `--program` captures happened in
this phase; all verification below is JVM-only plus static parsing.

Base commit: `98baa19524a98bd9ed01d9555f6bbffbf7c0b7b7`.
Author: Moritz Angermann <moritz@zw3rk.com>.

## Layout

| file | contents |
|---|---|
| `INVENTORY.md` | registered-op inventory (34 ops): Spec shapes, family claims, check/slice map, exclusions |
| `PLAN.md` | phase-2 capture plan: exact commands, pinned oracle, O0/O1, seeds, budgets |
| `verify_corpora.py` | durable verifier: corpus files vs check `.java` vs native-main `.hs` |
| `unary-word-inputs.txt` | 20 int-lane inputs (signed) for the 10 wide unary bit ops |
| `unary-narrow-inputs.txt` | 24 int-lane inputs (signed) for narrow clz/ctz + narrow bit-reverse |
| `unary-word64-inputs.txt` | 26 word-lane inputs (unsigned) for the 5 Word64 unary lanes |
| `pairs-pdep-inputs.txt` | 33 `(src, mask)` pairs (unsigned) for wide pdep/pext + Word64 deposit/extract |
| `pairs-narrow-pdep-inputs.txt` | 77 edge + 64 seeded-random pairs (unsigned) for narrow pdep/pext |

`verify_corpora.py` parses the check sources and native mains with
regexes (it duplicates no literal); any drift on any side fails loudly.
Corpus line formats mirror each check's printed corpus lines (signed
`%d`-style for int-lane families, unsigned for word-lane families) so
phase-2 diffs are direct.

## Bound-input rationale

The corpora are exact mirrors of the existing drivers' hardcoded
`INPUTS`/`PAIRS` and the native mains' `inputs`/`pairs` — not extensions.
Rationale:

1. The existing checks' `--program`/`--haskell` modes drive hardcoded
   inputs; only those values can be qualified through the existing
   checks without coordinator-owned check edits. Freezing exactly that
   set keeps phase 1 disjoint from the coordinator's files.
2. A committed, reviewable bound closes silent drift today: the check
   list and the native-main list are maintained as two independent
   literals, and only the verifier ties them together.
3. Extensions (wider random sweeps, adversarial masks) belong to phase 3
   at the earliest and require check edits; they are out of scope here.

Coverage carried by the frozen bound, per family:

- Zero, one, small values (2, 3, 7, 42, 127/128, 255/256) everywhere.
- Every narrow width boundary as neighbors: 32767/32768, 65535/65536,
  2147483647/2147483648, 4294967295/4294967296.
- 64-bit extremes: `maxBound`, `minBound`/sign-bit-only, all-ones, -1,
  -2, -256, -65536 (int-lane files).
- Structured patterns: `0x5555…`/`0xAAAA…` interleavings in both orders,
  asymmetric hex `0x0123456789ABCDEF`/`0xFEDCBA9876543210` in both
  orders, `0x8000…0001`, half-swapped `0x00000000FFFFFFFF`.
- Narrow pdep/pext additionally: single bits at/around each width
  boundary (8/16/32: bit w-1, bit w, against each other, against
  all-ones, against width-mask), masks wider than the value and values
  wider than the mask (high bits must be ignored, upper result zero),
  plus 64 xorshift64 pairs (seed `0x4E50584445585438`, fixed in the
  native main so -O0/-O1 agree).

## Verification (phase 1, JVM-only)

```sh
python3 tests/primops/fixtures/word-qual/verify_corpora.py
```

Expected: six `ok` lines plus the line-count contracts and
`word-qual corpora: ALL OK`. Also proven: tampering (appending one
value) fails closed with rc=1, then the file was restored.

```sh
make rts-build-fast compiler-build-fast compiler-test-build-fast
CP=.build/jvm/rts:.build/jvm/compiler:.build/jvm/compiler-test
for c in WordBitOpsCheck WordBitNarrowCheck WordBitReverseCheck \
         PdepPextCheck NarrowPdepPextCheck Word64BitOpsCheck; do
  timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.$c
done
```

All six checks print their `PASS` line (phase-1 evidence under
`/tmp/word-qual-own/ref/`). `--native-corpus` reference outputs were
captured there too (200/144/72/66/196 lines); the narrow-pdep native
corpus (846 lines per O-level) is produced in phase 2.

No step above builds native code, runs `--program`/`--haskell`, edits a
shared file, or touches the network.
