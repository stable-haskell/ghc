<!-- SPDX-License-Identifier: Apache-2.0 -->
# No live-recipe proposal (E6/E7 falsified)

This is **not** a recipe change. It does **not** edit `nix/native-ghc.nix`
or `nix/cabal-e1-storedir-wrapper.py`. It does **not** start a compiler
build. It does **not** weaken AC6 / I-063.

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

## Verdict

**No live-recipe knob.** One exact compile-time input was **not** proven
as the E5 every-`.hi` flags mismatch.

E6 P-DET-GHCVERSION-REL **MUST NOT** proceed: it cannot change
`mi_sr_flag_hash`.
E7 P-DET-UUID **MUST NOT** proceed: `-optl-Wl,-no_uuid` cannot change
`mi_sr_flag_hash`, and neither E5 realization passed that flag.

## Code path (FACT)

`mkSelfRecomp` calls `fingerprintDynFlags`, then stores
`FingerprintWithValue flag_hash (Just flags)` only if
`Opt_WriteSelfRecompFlags`. E5 dumps print
`no detailed info, recompile with -fwrite-if-self-recomp-flags`.

Hashed `IfaceDynFlags` fields:

- `flattenIncludes includePaths` after clearing quote-implicit
- `picPOpts` (`-U__PIC__` / `-D__PIC__` only)
- `opt_P_signature` (way `-optP` + `toolSettings_opt_P_fingerprint`)
- `hcSuf`
- `codeGenFlags` (includes `Opt_ObjectDeterminism`)
- `debugLevel`

Not hashed: `ghcVersionFile`, linker opts, `-optc`, `-i`, `-odir` **as
ifacePaths**, unit IDs, TMPDIR, response-file path.

**Leak:** `setOutputDir` calls `setStubDir`, and `setStubDir` does
`addGlobalInclude [stubDir]`. That `-I` **is** hashed. Probes confirm
two `-outputdir` values change the flags fingerprint. Cabal always
passes `-outputdir` / `-I` autogen+odir and `-optP-include cabal_macros.h`.

`getGhcVersionIncludeFlags` emits pipeline `["-include", path]` only.
Package `collectIncludeDirs` are CC/asm `-I`, not `DynFlags`.

Cabal 3.17 writes GHC ≥9.4 response files; GHC expands `@file` before
flag parse. Probes: `@rsp -Ipath` equals argv `-Ipath`.

## E5 trees (FACT)

Nonce-normalized `setup-config` is **byte-identical** for
ghc-bignum, ghc-prim, Cabal, and base. The only differing recorded
strings are sandbox nonces:

- `-ghcversion-file=/nix/var/nix/builds/NONCE/source/rts/include/ghcversion.h`
- `-optc-ffile-prefix-map=/nix/var/nix/builds/NONCE=/build`
- package source `/nix/var/nix/builds/NONCE/source/libraries/<pkg>`

Wrap compiler, `$out` stage2 build/store paths, and `llniv2pm` are
the same in both configs. Neither embeds `9zx9g6p3`.

`--show-iface` (known-good `llniv2pm/bin/ghc` only), prefix-norm of
exactly the two output prefixes: Dummy / ghc-prim Dummy / Id / Prelude
keep ABI+src; flags+interface hashes differ. Paths_Cabal also differs
in ABI+src. Prefix-norm does **not** equalize any dump. Dummy dumps
contain no `/nix/store` and no `/nix/var/nix/builds`.

## Probes (FACT, shared `-outputdir`)

GHC 9.14 stage2, identical argv twice: flags hash stable
(`353b54c76e2feaf3c077befa5b7d166c`).

| Input | Flags hash changes? |
| --- | --- |
| `-I` a vs b | yes |
| `-optP-include` path a vs b | yes |
| `-optP-D` | yes |
| `-outputdir` a vs b | yes |
| `-fobject-determinism` | yes |
| `@rsp -I` vs argv `-I` | no (equal) |
| `-ghcversion-file` a vs b vs absent vs relative | **no** |
| `-optl-Wl,-no_uuid` | **no** |
| `-optc-ffile-prefix-map` | **no** |
| `-i` | no |
| `-j1` vs `-j8` | no |
| `TMPDIR` | no |
| `-this-unit-id` | no (ABI yes) |
| `-fwrite-if-self-recomp-flags` | no |

`-fwrite` dumps show hashed `includes:` = the `-outputdir` stub path,
plus explicit `-I` when present. E6/E7/filemap dumps match baseline
includes.

## Why not propose `-outputdir` / `-I` as E5's cause

Those inputs **can** change every module's flags hash. Cabal always
passes them. E5 `setup-config` records the same `$out` stage2 build
path on both realizations after nonce normalization. So they are
**not** the proven differing E5 input.

E6/E7 **did** differ (or would be added) and **cannot** change flags.
They fail the "must be able to change every `.hi` flags mismatch"
gate.

## Cheap falsifier (research, not a compiler build)

Re-run the shared-outdir Dummy probe:

- `+` identical argv twice → same flags
- `-` `-ghcversion-file` two paths → same flags (E6 stays dead)
- `-` `-optl-Wl,-no_uuid` → same flags (E7 stays dead)
- `+` `-I` / `-outputdir` two paths → flags differ

If a later slice claims E6/E7 closes Dummy flags `ece2d2f5` vs
`0b108357`, this falsifier rejects it without a GHC rebuild.

Next permitted research (not authorized here): recover **actual**
Cabal GHC `@response` argv for Dummy from a bounded Cabal invocation,
or recompile Dummy with `-fwrite-if-self-recomp-flags` under wrap.
Do not spend a native-ghc build to confirm a predicted no-op.

## Protected

- Live recipe hashes stay
  `nix/native-ghc.nix` `0d162fa1…`, wrapper `c56eb455…`
- No E6-E7 in the recipe
- No post-process
- No check-compiler execution
- No `oracle/expected/0001/`
- No push
