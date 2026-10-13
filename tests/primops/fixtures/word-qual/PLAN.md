# word-qual phase-2 capture plan (Goal 0024)

Heavy phase. Runs ONLY on coordinator go (heavy permit held by another
lane at phase-1 time). One attempt stream at a time; acknowledge slot
use BEFORE starting; no overlapping MD5-oracle/native/Hello/full-module
job from this side. All commands run from the worktree root.

## 0. Pins and preflight

Pinned oracle (from `artifacts/native-ghc/manifest.json`):

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
$GHC --version
# The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)
sha256sum $GHC
# 4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483  (must equal manifest binary_sha256)
```

Link libiconv (reg-suite pin;
`tests/primops/reg_suite.py: LIBICONV_LIBDIR`):

```sh
ICONV_LIB=/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib
test -d "$ICONV_LIB" || echo "MISSING libiconv dir"
```

(An older lane report used
`/nix/store/x66vl94b37qshkwsbcwsa6izzl36467a-libiconv-115.100.1/lib`;
both dirs exist at phase-1 time. Prefer the reg-suite pin; outside
`nix develop` pass `-optl-L$ICONV_LIB`. Inside `nix develop` the
toolchain link path applies.)

```sh
OUTROOT=/tmp/word-qual-phase2; mkdir -p $OUTROOT/native $OUTROOT/jvm $OUTROOT/prog
git rev-parse HEAD   # record; must be the coordinator-blessed base
python3 tests/primops/fixtures/word-qual/verify_corpora.py  # ALL OK gate
```

Budgets: JVM runs `timeout 120`, `-Xmx1g` (reg-suite caps are
120s/512m; 1g matches the slice reports). Native/FE builds are heavy:
`timeout 180` max per leg, sequential, one heavy job at a time.

## 1. Native oracle builds (O0 + O1) and captures

One binary per native main per O-level (12 builds). Exact shape
(reg-suite `native` leg, `ghc --make`, plus `-i` for the slice import):

```sh
for OPT in O0 O1; do
  for MAIN in WordBit WordBitNarrow WordBitReverse PdepPext NarrowPdepPext Word64; do
    timeout 180 $GHC --make -${OPT} -itests/primops/fixtures \
      -outputdir $OUTROOT/native/${MAIN}-${OPT}.out \
      -o $OUTROOT/native/${MAIN}-${OPT} \
      -optl-L$ICONV_LIB \
      tests/primops/fixtures/${MAIN}SliceNativeMain.hs || exit 1
  done
done
sha256sum $OUTROOT/native/*-O? > $OUTROOT/native/binaries.sha256
```

Run and capture (native-run sandbox per reg-suite; plain run shown):

```sh
for OPT in O0 O1; do
  for MAIN in WordBit WordBitNarrow WordBitReverse PdepPext NarrowPdepPext Word64; do
    timeout 120 $OUTROOT/native/${MAIN}-${OPT} > $OUTROOT/native/${MAIN}-${OPT}.txt || exit 1
  done
done
wc -l $OUTROOT/native/*.txt
```

Expected line counts (from `verify_corpora.py` contracts):

| main | lines per O-level |
|---|---|
| `WordBit` | 200 (10 ops x 20) |
| `WordBitNarrow` | 144 (6 ops x 24) |
| `WordBitReverse` | 72 (3 ops x 24) |
| `PdepPext` | 66 (2 ops x 33) |
| `Word64` | 196 (5x26 + 2x33) |
| `NarrowPdepPext` | 846 (6 ops x 141) |

Gate 1 — O0/O1 stability (`NOINLINE` wrappers must hold):

```sh
for MAIN in WordBit WordBitNarrow WordBitReverse PdepPext NarrowPdepPext Word64; do
  cmp $OUTROOT/native/${MAIN}-O0.txt $OUTROOT/native/${MAIN}-O1.txt || echo "DIVERGE $MAIN"
done
```

All six `cmp` must be silent (byte-identical). Any divergence stops the
phase (constant-folding/strictness change: diagnose, do not weaken).

## 2. JVM `--native-corpus` references and native/JVM agreement

Prereq: `make rts-build-fast compiler-build-fast compiler-test-build-fast`
(or coordinator's packaged jars). Classpath:

```sh
CP=.build/jvm/rts:.build/jvm/compiler:.build/jvm/compiler-test
```

Capture JVM emitter references (five checks; narrow-pdep has no
`--native-corpus` — see step 3):

```sh
timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.WordBitOpsCheck --native-corpus \
  > $OUTROOT/jvm/WordBit.jvm.txt
timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.WordBitNarrowCheck --native-corpus \
  > $OUTROOT/jvm/WordBitNarrow.jvm.txt
timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.WordBitReverseCheck --native-corpus \
  > $OUTROOT/jvm/WordBitReverse.jvm.txt
timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.PdepPextCheck --native-corpus \
  > $OUTROOT/jvm/PdepPext.jvm.txt
timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.Word64BitOpsCheck --native-corpus \
  > $OUTROOT/jvm/Word64.jvm.txt
```

Gate 2 — native/JVM byte agreement (native O0 is the oracle side):

```sh
cmp $OUTROOT/native/WordBit-O0.txt          $OUTROOT/jvm/WordBit.jvm.txt
cmp $OUTROOT/native/WordBitNarrow-O0.txt    $OUTROOT/jvm/WordBitNarrow.jvm.txt
cmp $OUTROOT/native/WordBitReverse-O0.txt   $OUTROOT/jvm/WordBitReverse.jvm.txt
cmp $OUTROOT/native/PdepPext-O0.txt         $OUTROOT/jvm/PdepPext.jvm.txt
cmp $OUTROOT/native/Word64-O0.txt           $OUTROOT/jvm/Word64.jvm.txt
```

All five silent. (Phase-1 note: the checks' `require()` already gate
JVM output against independent in-check models; this `cmp` adds the
pinned-GHC oracle as the second model.)

## 3. Narrow pdep/pext `--emitter-corpus` replay

```sh
timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.NarrowPdepPextCheck \
  --emitter-corpus $OUTROOT/native/NarrowPdepPext-O0.txt \
  > $OUTROOT/jvm/NarrowPdepPext.jvm.txt
cmp $OUTROOT/native/NarrowPdepPext-O0.txt $OUTROOT/jvm/NarrowPdepPext.jvm.txt
```

Gate 3: `cmp` silent (the check replays every native line through
emitted bytecode, cross-checks its independent oracle, and echoes
byte-identically; ragged/incomplete native input fails the run).

## 4. `--program` / `--haskell` captures (frontend artifacts)

Prereq: `make frontend jvm` (packaged `ghc-jvm-frontend`,
`ghc-jvm-compiler.jar`, `ghc-jvm-rts.jar`). FE build shape (reg-suite
`febuild` leg; heavy, one at a time, `timeout 180`):

```sh
python3 scripts/ghc_jvm.py build --out $OUTROOT/prog/WordBit \
  --entry WordBitSlice.population -O1 tests/primops/fixtures/WordBitSlice.hs
```

Repeat per slice, one entry each (the check links every entry in the
jar; the build entry only roots the program):

| slice | build `--entry` | check capture command |
|---|---|---|
| `WordBitSlice` | `WordBitSlice.population` | `WordBitOpsCheck --program $OUTROOT/prog/WordBit/program.jar` |
| `WordBitNarrowSlice` | `WordBitNarrowSlice.leading8` | `WordBitNarrowCheck --program …/WordBitNarrow/program.jar` |
| `WordBitReverseSlice` | `WordBitReverseSlice.reverse8` | `WordBitReverseCheck --program …/WordBitReverse/program.jar` |
| `PdepPextSlice` | `PdepPextSlice.deposit` | `PdepPextCheck --program …/PdepPext/program.jar` |
| `Word64Slice` | `Word64Slice.popcount64` | `Word64BitOpsCheck --program …/Word64/program.jar` |
| `NarrowPdepPextSlice` | `NarrowPdepPextSlice.deposit8` | `NarrowPdepPextCheck --haskell …/NarrowPdepPext/program.jar $OUTROOT/native/NarrowPdepPext-O0.txt` |

Capture (each `timeout 120 java -Xmx1g -cp $CP …`, stdout to
`$OUTROOT/prog/<Main>.prog.txt`).

Gate 4 — program/retained-reference byte agreement:

```sh
cmp $OUTROOT/jvm/WordBit.jvm.txt                $OUTROOT/prog/WordBit.prog.txt
cmp $OUTROOT/jvm/WordBitNarrow.jvm.txt          $OUTROOT/prog/WordBitNarrow.prog.txt
cmp $OUTROOT/jvm/WordBitReverse.jvm.txt         $OUTROOT/prog/WordBitReverse.prog.txt
cmp $OUTROOT/jvm/PdepPext.jvm.txt               $OUTROOT/prog/PdepPext.prog.txt
cmp $OUTROOT/jvm/Word64.jvm.txt                 $OUTROOT/prog/Word64.prog.txt
cmp $OUTROOT/native/NarrowPdepPext-O0.txt       $OUTROOT/prog/NarrowPdepPext.prog.txt
```

All six silent. (Narrow compares against the native file directly: the
`--haskell` mode echoes verified native lines.)

Optional `--registered` legs (already wired at base; run for the
record, must print their registered/admission ok):

```sh
timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.Word64BitOpsCheck --registered
timeout 120 java -Xmx1g -cp $CP ghcjvm.compiler.NarrowPdepPextCheck --registered
```

## 5. Seeds

The ONLY seed in the retained corpora is the narrow-pdep xorshift64
seed `0x4E50584445585438` (`take 64`, `pairUp` over
`iterate xorshift`, seed IS the first src), fixed in
`NarrowPdepPextSliceNativeMain.hs` and mirrored in
`pairs-narrow-pdep-inputs.txt [randoms]`. JVM-side `SplittableRandom`
streams inside the checks exercise extra (non-retained) direct cases
and are check-internal; phase 2 does not capture them.

## 6. Evidence to preserve (OUTROOT, not the repo)

Binaries + `binaries.sha256`; all six `*-O0.txt`/`*-O1.txt` + shas;
`cmp` transcripts for gates 1–4; `program.jar` bytes + shas;
`verify_corpora.py` output; `git rev-parse HEAD`. Coordinator owns any
reg-case/manifest integration afterwards.

## 7. Stop rules

- Any gate-1 divergence: STOP, diagnose (folding/strictness), no rerun
  with different flags to force agreement.
- Any gate-2/3/4 mismatch: STOP, keep all outputs, file the divergence
  with source, flags, both outputs, seed, runtime config (test policy).
- Lost heavy slot / MD5 oracle starts: STOP after the current bounded
  command, preserve partial outputs, resume on re-grant.
- Never edit oracle expectations, thresholds, or goal criteria to pass.
