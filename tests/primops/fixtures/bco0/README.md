<!-- SPDX-License-Identifier: Apache-2.0 -->
# BCO0 dialect fixture (0028-bco-dialect)

Status: `partial`. Source shapes for the REAL first BCO dialect: `newBCO#`
over exactly the two-op program `PUSH_G 0; ENTER` (native `Word16 [11,0,58]`,
instruction LE bytes `0b 00 00 00 3a 00`, NO instruction-count prefix),
empty literals, a one-entry ptr table holding a boxed `Int 42`, arity 0,
and an 8-byte zero bitmap (copied `Word64[0]` stack slots), wrapped with
`mkApUpd0#` and forced through TWO `NOINLINE` consumers.

JVM unit pins live in `BcoCheck` (dialect refusal matrix, aliasing, AP_UPD
exactness, entry selection, update/black-hole/unwind delegation) and
`BcoFamilyCheck` (handler shapes, emission, live execution); this fixture
pins the Haskell program, its value projections, and the staged
update/indirection probes.

## Files

| File | Role |
|---|---|
| `Bco0Entry.hs` | Dialect builders (`mkInstrs` paints the six bytes with `setByteArray#`: this pinned GHC keeps no scalar byte writes; `mkLits`/`mkPtrs`/`mkBitmap`/`mkBco`/`mkThunk`), the TWO `NOINLINE` consumers (`consume1`/`consume2`), the entry-style `entry` selector (`runRW#` build + consumer arms, expected `42#`/`42#`), and the STAGED probes (`probeDoubleForce`, `probePtrShare`, `probeEntry`: expected `84#`/`1#`) |
| `Bco0Main.hs` | Native/JVM `--io` driver printing one row per consumer |
| `README.md` | This file: contract rows plus staged (unexecuted) commands |

## Contract rows

Both runtimes must print exactly:

```text
0 42
1 42
```

Row 0 observes `consume1` (unboxed projection), row 1 observes `consume2`
(boxed). No addresses are printed. The probe selectors are STAGED and
unexecuted here: arm expectations (`probeEntry 0#` = `84#`, `probeEntry 1#`
= `1#`) bind the queued legs only. Claims stay PARTIAL DIALECT: no
general-BCO claim follows from this fixture.

## Execution status

Typecheck (executed now, pinned oracle GHC, `fno-code`):

```sh
/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
  -fno-code -Wall -Werror \
  tests/primops/fixtures/bco0/Bco0Entry.hs tests/primops/fixtures/bco0/Bco0Main.hs
```

Native capture (QUEUED behind the heavy lease — stage exact commands, do not run):

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
FIX=tests/primops/fixtures/bco0
$GHC -O0 -outputdir /tmp/bco0-native-O0 -o /tmp/bco0-native-O0/bco0 \
  -i$FIX $FIX/Bco0Main.hs -main-is Main
/tmp/bco0-native-O0/bco0 | tee $FIX/Bco0-O0.native.out
$GHC -O1 -outputdir /tmp/bco0-native-O1 -o /tmp/bco0-native-O1/bco0 \
  -i$FIX $FIX/Bco0Main.hs -main-is Main
/tmp/bco0-native-O1/bco0 | tee $FIX/Bco0-O1.native.out
cmp $FIX/Bco0-O0.native.out $FIX/Bco0-O1.native.out
printf '0 42\n1 42\n' | cmp - $FIX/Bco0-O0.native.out
```

JVM leg (QUEUED behind the heavy lease AND the integrator-owned
`WeakTrace`/registration wiring — stage exact commands, do not run):

```sh
# After the integrator lands Primops/Admission/Loader registration plus
# state-aware BCO tracing: entry-style corpus through the real pipeline
# (frontend -> jstg2 -> compiler -> jar), launching Bco0Entry.entry for
# selectors 0-1 (expect 42/42) and Bco0Entry.probeEntry for selectors 0-1
# (expect 84/1). If the --io Main links at queue time, run it too and
# byte-compare against Bco0-O0.native.out; else the entry corpus is the
# JVM leg (entry-style precedent: tests/primops/test_addrarith_exec.py).
```

## Pinned sources

Bytecode numbers and interpreter behavior come from the pinned GHC source
root `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source` (read-only):
`rts-headers/include/rts/Bytecodes.h:36,82`,
`rts/Interpreter.c:97-118,1466-72,1509-14,1803-42,2514-24`,
`rts/PrimOps.cmm:2156-77`, `compiler/GHC/Builtin/primops.txt.pp:3867-82`.
