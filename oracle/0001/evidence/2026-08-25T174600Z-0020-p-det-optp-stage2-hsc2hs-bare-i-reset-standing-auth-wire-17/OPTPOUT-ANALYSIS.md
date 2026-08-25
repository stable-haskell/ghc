<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire 17 OptPOutStableError analysis (174600Z)

Parent: `d104038` (Revision 40). Helper SHA-256
`88f790350c9b4ee656cfcc3bf97adc563088035077338cbee89a6bfda5032c70`.
Incomplete out `i1dm2zny…`. No semantic fix in this slice. No wire 18.

## Production excerpt (FACT)

From `hsc2hs-package.log` (byte-identical to
`…/stage2/logs/host/aarch64-apple-darwin/hsc2hs-0.68.10-hsc2hs`):

```
[12 of 12] Compiling Main
OptPOutStableError
Preprocessing executable 'hsc2hs' for hsc2hs-0.68.10...
Building executable 'hsc2hs' for hsc2hs-0.68.10...
```

Compare successful `hpc-bin` on the same incomplete out: after Main comes
`[N of N] Linking …`. Here Linking never appears.

Helper `main()` prints only the class name when capture is off
(`ARGV_SHAPE_ON_ERROR = False`). Production did **not** record `str(exc)`.

## Filesystem (FACT)

| Observation | Value |
|-------------|-------|
| Haskell `.o`/`.hi` for all 12 modules | present under `…/hsc2hs-tmp/` |
| `utils.o` / any `cbits` object | **absent** |
| `hsc2hs` executable | **absent** |
| Shadow under `hsc2hs-tmp` | only `…/autogen/cabal_macros.h` (mode `0600`) |
| GHC-82272 | cleared (modules compiled) |

## Cabal phase (FACT)

`hsc2hs.cabal` declares `c-sources: cbits/utils.c`. Cabal `gbuild` for
`GBuildExe` (Distribution.Simple.GHC):

1. `runGhcProg compileOpts { ghcOptNoLink = True }` — Haskell `--make -no-link`
2. build C sources via `componentCcGhcOptions` (`GhcModeCompile` → `-c`)
3. `Linking…` / `runGhcProg linkOpts`

Wire-16 capture already proved the Haskell step uses package cwd
`/nix/store/6qyyjmklz3yi5d4yga0p4a07mp2870i1-source` (read-only) and
`h2010_library_make` with `exec_cwd=hsc2hs-tmp`. Revision 40 cleared that
step. The next Cabal GHC invocation is the C compile.

`componentCcGhcOptions` does **not** set `ghcOptCppIncludes` (no
`$out` `-optP-include` cabal_macros). Class is `no_out_optp` + `-c`.

Prior production class (libffi 100000Z capture): `-c`, `rsp=1`,
`branch=no_out_optp`, `source_dirs_n=0`. Libffi cwd was writable under
`$out`; hsc2hs cwd is the read-only package store path.

## Exact payload (VERIFIED offline against live helper)

Replay against helper `88f79035…` with:

- `cwd` = `/nix/store/6qyyjmkl…-source` (`os.access(W_OK) == False`)
- `@rsp` body ≈ Cabal Cc shape: `-c`, `cbits/utils.c`, `-odir` under `$out`/`hsc2hs-tmp`, `-I` autogen
- no `$out` `-optP` file

raises:

```
OptPOutStableError: response file shadow root not writable
```

Site: `writable_rsp_root` when `source_dirs == []` (no_out_optp) and cwd is
not writable — does not consult `-odir` / `hsc2hs-tmp`.

Same argv **without** `@rsp` transforms successfully (branch `no_out_optp`).
Haskell link-shaped replay (drop `-no-link`, add `-o`) still succeeds under
`h2010_library_make` (not this gate).

Boundary (not required for production Cc): `-c` + `$out` `-optP-include`
falls to `identify_source_dirs` → `source dir is not writable`.

## Smallest verified cause

| Label | Claim |
|-------|-------|
| FACT | Rev40 cleared GHC-82272; 12 modules compiled |
| FACT | Failure is post-Main, pre-Linking; `utils.o` absent |
| FACT | Phase is Cabal C-source compile of `cbits/utils.c` |
| FACT | Production log token is only `OptPOutStableError` |
| VERIFIED | Live helper raises `response file shadow root not writable` on Cc `@rsp` + `no_out_optp` + read-only package cwd |
| DECISION (174600Z) | No semantic fix / no wire 18 until a fix proposal records this seam |

Distinct from wire-16 (`-isrc/` under `exec_cwd=hsc2hs-tmp`) and from
libffi `cwd_local_rsp` (writable `$out` cwd).

## Follow-up (175100Z Revision 41)

Helper `84af39af…`: empty `source_dirs` `@rsp` falls back to writable absolute
`-odir`/`-outputdir` under roots; confined absolute `@` when cwd is read-only
(relative `.c` kept). Writable cwd still wins (libffi). Characterization green.
Semantic wire 18 is the next production falsifier.

## Provenance

| Item | Path / id |
|------|-----------|
| Package log | `hsc2hs-package.log` / store log under incomplete out |
| Excerpt | `hsc2hs-package.log.excerpt.txt` |
| Incomplete out | `i1dm2znyr29jpsdz9yldp8a6x0v1lrk6-ghc-jvm-native-oracle-9.14` |
| Drv | `35dffsaddzw4h32hb8gq2bp1xb1kqnz1-ghc-jvm-native-oracle-9.14.drv` |
| Wire-16 cwd / `-i` class | `…/162700Z-…-wire-16/CAPTURE-ANALYSIS.md` |
| Libffi no_out_optp rsp | `…/101000Z-…-libffi-no-out-optp-rsp-semantic/root-cause.md` |
| Characterization | `tests/provenance/test_optp_stage2_hsc2hs_wire17_cbits_rsp_readonly_cwd_175000Z.py` |
