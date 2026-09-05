<!-- SPDX-License-Identifier: Apache-2.0 -->
# `patches/ghc/` — Goal 0002 overlay on pinned `stable-ghc-9.14`

INTERFACE-MAP assigns this tree to Goal 0002 as the overlay on the
pinned GHC (`ghc_rev 2c2ebfa8`).

## Slice 1 contents

| path | role |
|---|---|
| `HOOK.md` | Source/revision citation: file, function, line, pass order |
| `ASSUMPTIONS.md` | GHC-internal assumptions for a future rebase |
| `series` | Quilt/patch series. Empty in slice 1: no GHC rebuild |
| `sentinel/` | Executable pre/post-unarise observer |

Slice 1 does **not** add a JSTG exporter, a canonical bundle, or the
golden corpus. Those are later 0002 slices. `jstg/` is Goal 0003.

## Why there is no `.patch` yet

The pinned oracle already dumps STG at the pre-unarise and
post-unarise points (`-ddump-stg-from-core`, `-ddump-stg-unarised`,
`-ddump-stg-final`). The sentinel uses those dumps. Attaching a
comment-only GHC patch would require rebuilding GHC to execute and
would not change the observation. A later exporter patch belongs here
when that slice exists; it must default off (AC7).

## How to run the sentinel

From this repository, using the Goal 0020 oracle (sha256
`4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`),
**`-O0` only**:

```text
make -C patches/ghc/sentinel check
```

That target:

1. verifies the oracle binary hash;
2. compiles `sentinel/Sentinel.hs` at `-O0` with each dump flag;
3. requires every unarise-sensitive needle present in PRE and absent
   in POST (and in Final STG);
4. runs inverted/empty controls that must fail closed;
5. compiles once with no dump flags and requires a silent log plus
   compiler exit 0.

Do not use `PATH` `ghc`. That is bootstrap 9.8.4.

## Disabled path (AC7)

`make -C patches/ghc/sentinel disabled` then
`make -C patches/ghc/sentinel check-disabled`. Ordinary `-O0 -c`
produces no STG dump header. The compiler is the unpatched oracle.

## Slice 5: canonical bundle (AC4 / AC7)

`adapter/bundle.py` writes `GHC-JVM-ADAPTER-BUNDLE-v0`
(`kind=goal0002-adapter-output`, `not=jstg-v1`). It is not the JSTG v1
format. Membership and non-emptiness are asserted before hashing.
`--disabled` writes no bundle file.

```text
python3 -m unittest discover -s patches/ghc/adapter -v
make -C patches/ghc/corpus bundle bundle-disabled bundle-empty
```
