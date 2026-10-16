<!-- SPDX-License-Identifier: Apache-2.0 -->
# stack overflow report acceptance programs (Goal 0028)

Compiled-Haskell inputs for the `reportStackOverflow` acceptance run (the
run itself is the integrator's heavy window; everything below the
typecheck is QUEUED, not executed). Two programs, each `module Main`
with an explicitly exported NOINLINE `probeAction` stable `--io` entry
(mythreadid precedent); native runs `Main.main` normally.

## Files

| File | Role |
|---|---|
| `Main.hs` | Self report: `myThreadId#` into the import, then `SELF-CONTINUED` |
| `SecondTid.hs` | Cross report: parent reports the parked child's tid, then `CROSS-CONTINUED` |
| `README.md` | This file: staged exact commands, all queued |

`SecondTid.hs` declares `module Main` (GHC exempts `Main` from the
file/module name match; the `--io` entry stays `Main.probeAction` for
both programs). No `expected.txt` is shipped: expected bytes are blessed
only from real capture runs in the integrator window, never guessed.

## Call shape (pinned)

Both programs use the pinned `Sync.hs:929-935` shape:

```haskell
foreign import ccall unsafe "reportStackOverflow" reportStackOverflow
  :: ThreadId# -> IO ()
```

called with a `ThreadId#` from `myThreadId#` (self) or `fork#`
(cross). The import is `UnliftedFFITypes`-admissible: proven by the
`-fno-code` typecheck below, which is the only execution performed here.
Markers go through the allowlisted `capi write` STATIC-literal channel
(mythreadid precedent). `SecondTid.hs` orders every observable by two
MVars (fork-two precedent): the child parks on an empty MVar (initial
stack only, deterministic size) while the parent reports the child's
tid, then a completion MVar hands control back before the marker.

The marker AFTER the call proves return-without-exit: natively the
Haskell caller exits 2 only after the report (`TopHandler.hs:191-193`);
the report leg itself (`RtsUtils.c:191-193`, target TSO's
`tot_stack_size`) never exits, so a printed marker plus rc 0 is the
acceptance signal on each runtime.

## Typecheck (EXECUTED here, light)

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
$GHC -fno-code Main.hs && $GHC -fno-code SecondTid.hs
$GHC -fno-code -Wall -Werror Main.hs && $GHC -fno-code -Wall -Werror SecondTid.hs
```

Observed: both compile silently under `-fno-code`, including with
`-Wall -Werror`; no artifacts written to this directory (scratch copies
only).

## Native capture (QUEUED behind the integrator's heavy window — do not run)

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
ICONV_L=/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib
cp Main.hs SecondTid.hs <scratch>/ && cd <scratch>
for prog in Main SecondTid; do
  for opt in O0 O1; do
    $GHC --make -${opt} -outputdir out-${prog}-${opt} -o ${prog}-${opt} ${prog}.hs \
      -optl-L${ICONV_L}
    ./${prog}-${opt} >${prog}-${opt}.out 2>${prog}-${opt}.err; echo "${prog} ${opt} rc=$?"
  done
done
sha256sum *.out *.err
```

Prediction (hypothesis, capture decides): rc 0 on all four runs;
stdout exactly `SELF-CONTINUED\n` / `CROSS-CONTINUED\n`; stderr one
`Stack space overflow` line each. Bless stdout/stderr bytes plus the
rc values into `expected.txt` (or per-program/per-level files) with the
sha256 record before any JVM comparison.

## JVM differential (QUEUED behind admission + the heavy window — do not run)

Requires the `reportStackOverflow` ccall admission (integrator-owned)
and `make frontend jvm`. Per program (`Main`, `SecondTid`) and level
(`-O0`, `-O1`), from the repo root:

```sh
python3 scripts/ghc_jvm.py build --out <scratch>/jvm-${prog}-${opt} \
  --entry Main.probeAction --io -${opt} --timeout 300 \
  tests/primops/fixtures/stackreport/${prog}.hs
grep -c 'reportStackOverflow' <scratch>/jvm-${prog}-${opt}/jstg/*.jstg.json
JH=/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3
$JH/bin/java -Xverify:all -XX:-UsePerfData -Xmx1g \
  -cp .build/jvm/ghc-jvm-rts.jar:.build/deps/bcprov-jdk18on-1.83.jar \
  ghcjvm.rts.Main --io <scratch>/jvm-${prog}-${opt}/program.jar Main.probeAction \
  >jvm-${prog}-${opt}.out 2>jvm-${prog}-${opt}.err; echo "rc=$?"
```

The `grep -c` must report >= 1 (non-vacuous; the integrator tightens it
to the admitted JSTG label). No `--enable-native-access`: every path
here is pure-profile (fd writes via the channel path, no FFM).

Comparison (staged): native and JVM stack sizes differ by construction
(native TSO chunks vs JVM allocated slots), and the JVM line may carry
the uniform `prog: ` belch prefix while native may not — capture
decides the second point. Compare markers byte-exact and report lines
shape-exact with a recorded normalization:

```sh
norm() { sed -E -e 's/^[A-Za-z0-9_.-]+: Stack space overflow/Stack space overflow/' \
  -e 's/current size [0-9]+ bytes/current size N bytes/'; }
cmp ${prog}-${opt}.out jvm-${prog}-${opt}.out
cmp <(norm <${prog}-${opt}.err) <(norm <jvm-${prog}-${opt}.err)
```

Record which normalizations fired per program/level as the differential's
normalization record; a bare status or size comparison without it is not
an acceptance signal (H3-9 precedent: stderr bytes disambiguate).

## Out of scope here

Counter arithmetic across grow/spill/restore, tid validation
negatives, message byte layout, and the prefix present/absent matrix are
pinned by `StackOverflowReportCheck`, not by entries: at Haskell level
only the streams, markers, and rc values are observable.
