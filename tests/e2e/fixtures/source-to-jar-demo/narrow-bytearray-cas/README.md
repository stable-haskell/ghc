# narrow-bytearray-cas fixture (Goal 0028; prep-only, UNVERIFIED)

Owned COPIES of the protected narrow-CAS primop corpus, reused
through the INSTALLED source-to-JAR route with local imports by
`tests/e2e/test_packaged_haskell_narrow_cas.py`. The protected
originals live under `tests/primops/fixtures/narrowbacas/` and are
never edited, moved, or re-derived here.

## Copies (byte-exact; drift fails the test)

| Owned copy in this dir | Protected source | sha256 |
|---|---|---|
| `NarrowByteArrayCasEntry.hs` | `tests/primops/fixtures/narrowbacas/NarrowByteArrayCasEntry.hs` | `60183f6ed9209e106287df6c9f38e62951ee69b087ecc304b8e09623d307ef52` |
| `NarrowByteArrayCasNativeMain.hs` | `tests/primops/fixtures/narrowbacas/NarrowByteArrayCasNativeMain.hs` | `df4d0363bdbbaf9f2f0314d2a80c2290538637291bfc90c92871c3b3b4c57c48` |

The test byte-asserts EVERY owned copy against its protected
original before install (no single-source mirror constant: this is
a multi-module corpus). Install mapping per leg work dir:
`NarrowByteArrayCasNativeMain.hs` (module Main) installs as
`Main.hs` (packaged-convention filename, identical bytes);
`NarrowByteArrayCasEntry.hs` installs under its own module name so
the sibling import resolves in place (same mechanism as demo leg
03c `localimport`; the installed driver resolves sibling imports
in place and takes one `module Main` source plus `-O0`/`-O1`).

## Mechanism: 16 selectors x 2 observations = 32 printed lines

`Main` prints one line per `(selector, observation)` pair,
`selector` 0..15 outer, `observation` 0..1 inner, as
`<selector> <observation> <entry(selector*2+observation)>` --
32 lines total. Each `entry` case allocates and initializes a
fresh 8-byte lane, performs the real width-specific primop
(`casInt8Array#` / `casInt16Array#`) exactly once, then returns
one of two independent observations:

- observation 0: the returned CAS witness (`old`, the lane value
  at CAS time -- equal to `initial` in this single-threaded
  corpus);
- observation 1: the lane contents after the CAS (`current` --
  `update` on match, else `initial`).

Printed selector `s`: variant `s // 4`, shape `s % 4`:

| `s` | Variant | Primop | Lane |
|---|---|---|---|
| 0..3 | heap 8-bit | `casInt8Array#` | `newByteArray#`, index = shape |
| 4..7 | pinned 8-bit | `casInt8Array#` | `newPinnedByteArray#`, index = shape + 4 |
| 8..11 | heap 16-bit | `casInt16Array#` | `newByteArray#`, index = shape |
| 12..15 | pinned 16-bit | `casInt16Array#` | `newPinnedByteArray#`, index = shape |

Shape table (initial, expected, update) and resulting
`(observation 0, observation 1)` after sign extension:

8-bit shapes:

| shape | initial | expected | update | match? | obs0 | obs1 |
|---|---|---|---|---|---|---|
| 0 | `0x12` | `0x12` | `0x34` | yes | 18 | 52 |
| 1 | `0x80` | `0x80` | `0xFF` | yes | -128 | -1 |
| 2 | `0xFF` | `0x00` | `0x00` | NO | -1 | -1 |
| 3 | `0xAA` | `0xAA` | `0x55` | yes | -86 | 85 |

16-bit shapes:

| shape | initial | expected | update | match? | obs0 | obs1 |
|---|---|---|---|---|---|---|
| 0 | `0x1234` | `0x1234` | `0x5678` | yes | 4660 | 22136 |
| 1 | `0x8000` | `0x8000` | `0xFFFF` | yes | -32768 | -1 |
| 2 | `0xFFFF` | `0x0000` | `0x0000` | NO | -1 | -1 |
| 3 | `0xAAAA` | `0xAAAA` | `0x5555` | yes | -21846 | 21845 |

Single-threaded CAS semantics make heap and pinned variants print
identical values; the lane-type coverage (heap vs pinned) is in
which allocator/primop path executes, not in the bytes.

## Exact expected bytes (DERIVED-UNVERIFIED, 274B)

Hand-simulated from the corpus source and documented CAS
semantics (`casInt8Array#`/`casInt16Array#` return the previous
value; `int8ToInt#`/`int16ToInt#` sign-extend). NOT yet observed
from any run -- the leased-window native-GHC leg is the
authority. If that run prints different bytes, this derivation
(and the test constant) is wrong, never the protected corpus;
fix the constant with rationale, never the corpus or the
differential reg-case.

```text
0 0 18
0 1 52
1 0 -128
1 1 -1
2 0 -1
2 1 -1
3 0 -86
3 1 85
4 0 18
4 1 52
5 0 -128
5 1 -1
6 0 -1
6 1 -1
7 0 -86
7 1 85
8 0 4660
8 1 22136
9 0 -32768
9 1 -1
10 0 -1
10 1 -1
11 0 -21846
11 1 21845
12 0 4660
12 1 22136
13 0 -32768
13 1 -1
14 0 -1
14 1 -1
15 0 -21846
15 1 21845
```

274 bytes total (every line `\n`-terminated, no trailing blank
line). The test asserts these exact bytes plus length 274, empty
stderr, and exit 0 on all four legs (installed JVM `-O1`,
installed JVM `-O0` opt-in, native `-O0`, native `-O1`).

## Status: OWED (prep-only, nothing run)

- All four legs UNVERIFIED: written without any build or test run.
- Native `-O0`/`-O1` legs (env
  `GHC_JVM_NARROW_CAS_NATIVE_GHC`) confirm the 274B derivation
  against real GHC first; only then is the constant promoted
  from DERIVED-UNVERIFIED to observed.
- Installed `-O1` leg (env
  `GHC_JVM_NARROW_CAS_INSTALL_HOME`) is the acceptance; the
  installed `-O0` leg needs the separate explicit opt-in
  (`GHC_JVM_NARROW_CAS_O0=1`) after `-O1` qualification.
- Every leg SKIPS LOUDLY without its env selector; a skip is NOT
  acceptance.
- Protected companions (read-only, owned elsewhere): the two
  `tests/primops/fixtures/narrowbacas/` sources above,
  `tests/primops/reg_cases/narrowbacas.json` (native/febuild/
  haskell-diff reg-case; differential, carries no static
  expected stdout), `primops/families/narrowbacas.json`, and the
  `reg_suite.py` FAMILIES entry.
