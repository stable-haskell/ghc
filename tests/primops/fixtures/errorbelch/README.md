<!-- SPDX-License-Identifier: Apache-2.0 -->
# errorBelch2 compiled-Haskell acceptance fixtures

Status: PREPARED. Both programs typecheck with the pinned oracle (see
below). Native capture and JVM execution are QUEUED behind the
integrator's heavy window: exact commands are staged here, nothing below
the typecheck has been run. No expected-output file is committed; the
capture record is produced by the queued commands. No oracle is touched.

## Pinned ground truth

GHC 9.14 revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`, store
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`:

| Source | Fact |
|---|---|
| `libraries/ghc-internal/cbits/PrelIOUtils.c:12-15` | `void errorBelch2(const char *s, char *t) { errorBelch(s,t); }`: the linkable non-varargs wrapper (the FFI cannot call varargs functions) |
| `libraries/ghc-internal/include/HsBase.h:561` | `void errorBelch2(const char *s, char *t);` declaration |
| `libraries/ghc-internal/src/GHC/Internal/TopHandler.hs:217-226` | `foreign import ccall unsafe "HsBase.h errorBelch2"`, called via `withCAString "%s"` / `withCAString msg` |
| `libraries/ghc-internal/src/GHC/Internal/Conc/Sync.hs:959-963` | `foreign import ccall unsafe "HsBase.h errorBelch2"`, called via `withCString "%s"` / `withCString msg` |
| `rts/RtsMessages.c` (`rtsErrorMsgFn`) | `if (prog_name != NULL) fprintf(stderr, "%s: ", prog_name); vfprintf(stderr, s, ap); fprintf(stderr, "\n");`: prefix, literal message (`%s`), single unconditional LF |
| `rts/RtsFlags.c:51,2618-2638` | `prog_name` is the basename of `argv[0]` (may be `""`) |
| `libraries/ghc-internal/src/GHC/Internal/Foreign/C/String.hs` | `withCString` encodes with the locale (`getForeignEncoding`); `withCAString` truncates each `Char` to 8 bits with no conversion; both document "may /not/ contain any NUL characters" but enforce nothing |

Oracle toolchain:
`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
(version 9.14). Symbol evidence: `errorBelch2` is defined (`T`) in the
oracle's `libHSghc-internal-9.1400.0.a`, so the fixtures link natively
with no extra flags or C shims. Plain `ccall` (not `capi`) means the
native code generator emits a direct symbol reference; the `HsBase.h`
header qualifier mirrors the observed call sites and needs no include
path.

## Programs and predeclared bytes

`ErrorBelchCString.hs` mirrors the `Sync.hs` caller; `ErrorBelchCAString.hs`
mirrors the `TopHandler.hs` caller. Both emit five stderr rows, each
followed by a stdout continuation marker proving return-without-exit
(all five markers plus rc 0). `P` below is the program name: natively
the binary basename (`RtsFlags.c:51`), on the JVM leg the program jar
basename (`Scheduler.programName`); the differential normalizes the
`P:` token and compares everything else byte-exact.

Shared stdout (both programs):

```
MARKER-plain
MARKER-percent
MARKER-nonascii
MARKER-nul
MARKER-lf
```

Shared stderr rows 1, 2, 4, 5:

```
P: plain message\n
P: 100% literal %s %d %n %% {braces}\n
P: ab\n
P: already terminated\n\n
```

Row 2 passes `%` sequences through literally (no printf engine: the
format is exactly `%s`). Row 4 pins de-facto first-NUL C truncation for
`"ab\0cd"` (precondition-violating input on both marshallers; behavior
is deterministic on both legs). Row 5 pins the unconditional single LF.

Row 3 (`"caf\xe9 na\xefve \x2713"`) differs by marshaller:

| Caller | Row 3 stderr bytes after `P: ` |
|---|---|
| `withCString` (`LC_ALL=C.UTF-8`) | `63 61 66 C3 A9 20 6E 61 C3 AF 76 65 20 E2 9C 93 0A` (UTF-8: U+00E9, U+00EF, U+2713) |
| `withCAString` | `63 61 66 E9 20 6E 61 EF 76 65 20 13 0A` (low 8 bits: `0xE9`, `0xEF`, `0x13`) |

Target-defined edge (documented, not a divergence to fix): native prints
`": "` for an empty `prog_name` (its guard is `!= NULL`), while the JVM
leg omits the prefix for empty names per the `Scheduler` contract.

## Staged commands

Typecheck (RUN NOW; `-fno-code` typechecks only: no codegen, no link, no
execution; interface files land in scratch dirs, never in the tree):

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
FIX=tests/primops/fixtures/errorbelch
mkdir -p /tmp/ebelch-hi-c /tmp/ebelch-hi-ca
$GHC -fno-code -v0 -outputdir /tmp/ebelch-hi-c "$FIX/ErrorBelchCString.hs"
$GHC -fno-code -v0 -outputdir /tmp/ebelch-hi-ca "$FIX/ErrorBelchCAString.hs"
```

Result: both typecheck clean (rc 0, no output). Re-run verbatim to
re-verify.

Native capture (QUEUED; run in the integrator's heavy window, offline,
one attempt, `timeout 600`, `set -euo pipefail`):

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
FIX=tests/primops/fixtures/errorbelch
OUT=$(mktemp -d)
locale -a | grep -qx 'C.UTF-8'
cp "$FIX/ErrorBelchCString.hs" "$FIX/ErrorBelchCAString.hs" "$OUT/"
cd "$OUT"
for prog in ErrorBelchCString ErrorBelchCAString; do
  for opt in O0 O1; do
    "$GHC" "-$opt" "$prog.hs" -o "$prog-$opt"
    LC_ALL=C.UTF-8 ./"$prog-$opt" >"$prog-$opt.stdout" 2>"$prog-$opt.stderr"
    echo "rc=$? $prog $opt"
  done
done
shasum -a 256 ErrorBelch*.stdout ErrorBelch*.stderr
```

Predeclared: rc 0 everywhere; stdout the five markers; stderr per the
tables above with `P` the binary basename (invoked as `./<prog>-<opt>`).
Keep the full log, the eight outputs, and their shasums as the capture
record.

JVM execution (QUEUED; same heavy window, after the integrator's
Admission/Codegen/Loader mapping lands): compile each fixture with the
jvm-ghc pipeline, run under the pinned JDK with
`--enable-native-access=ALL-UNNAMED` and `LC_ALL=C.UTF-8` (the locale
matters for the `withCString` row's encoding), capture stdout/stderr
separately, and diff against the native capture modulo the `P:` prefix
token: byte-identical otherwise, at both `-O0` and `-O1` fixture builds.
