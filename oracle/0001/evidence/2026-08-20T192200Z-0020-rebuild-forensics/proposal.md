<!-- SPDX-License-Identifier: Apache-2.0 -->
# Falsifiable deterministic-build proposals (not executed)

This is a proposal. It does **not** edit `nix/native-ghc.nix`.
It does **not** normalize artifacts after build.
It does **not** weaken Goal 0020 AC6 or I-063.

Verified facts from this forensics pass are labeled **FACT**.
Unrun experiments are labeled **PROPOSAL** with an explicit falsifier.

## FACT: smallest content-differing set

Same file list (3280 entries). Content differs in 2244 files:
2215 `.hi`, 15 `.a`, 13 loose `HS*.o`, `bin/ghc`.
`lib/settings`, `source.json`, all 54 `package.conf.d/*.conf`, and
`package.cache` are byte-identical. mtime is 1.0 on both trees.
uid/gid differ (wheel vs nixbld) and are **not** NAR fields.

## FACT: Nix private-build paths are compiled in

`bin/ghc` contains 303 strings of one prefix
`/nix/var/nix/builds/nix-PID-NONCE/`. The seven relative suffixes
(Cmm Parser/Lexer, GHC.Parser, RTS AutoApply.cmm.h, Paths-related
autogen Constants.hs) are **identical** across realizations. Only
the nonce differs (`nix-40913-764422641` vs `nix-41031-19990418`).
The same prefixes appear in `HSghc-9.14.o`, both debug RTS objects,
Cabal/haddock `HS*.o`, `Paths_Cabal.hi`, and `Paths_haddock_api.hi`.

`nix/native-ghc.nix` does not pass `-fdebug-prefix-map` or
`-ffile-prefix-map`. Cabal `Paths_*` records the stage2 store under
that private build directory.

## FACT: almost every `.hi` still differs without those paths

2213 of 2215 `.hi` files have **no** `/nix/var/nix/builds/` bytes
and still differ. First differing byte is always at offset 12–32
(interface header after magic `01face64` `"9140"`). Bodies also
diverge (median thousands of differing bytes). Package `abi:`
lines in `.conf` stay identical (`ghc-9.14` abi
`f220ec88b5fd0b78ba3f1bc949ac96cf`).

This is **not** proven here to be UniqueSupply races, timestamps,
or parallelism. It is proven that path embedding is insufficient
to explain the `.hi` set.

## FACT: Mach-O UUID and code-signature offset

`bin/ghc` LC_UUID
`76B939CC-E2FC-3736-93D5-9371555108E9` vs
`EDDBF80C-E50F-361F-BA19-D2AE5896DF45`.
Payload +1296 bytes; `LC_CODE_SIGNATURE` `datasize` identical;
`dataoff` shifts by 1296. Ad-hoc linker-signed CD size/hash count
match. UUID is recorded; it is **not** proven as an independent
cause versus a function of other bytes.

## FACT: recipe knobs present, unused for determinism

`enableParallelBuilding = true;`
`THREADS=$NIX_BUILD_CORES`
empty `tarfile.open(..., "w:gz")` with unpinned gzip mtime
(build intermediate; **not** in `$out`).
No `SOURCE_DATE_EPOCH` in `native-ghc.nix`.

## PROPOSAL P-DET-PREFIX (smallest path-embedding experiment)

Pass GHC/C `--debug-prefix-map`/`-ffile-prefix-map` (and Cabal
equivalent) so `${NIX_BUILD_TOP}` and `/nix/var/nix/builds` map to
a fixed `/build`. Do not post-process `$out`. Do not strip UUIDs
after link.

**Falsifier:** two offline realizations of the **same drv identity
after that recipe change** still contain distinct
`/nix/var/nix/builds/nix-PID-NONCE/` strings in `bin/ghc`.

A matching pair of binary SHA-256 / NAR hashes is required for
AC6; removing the strings alone is not AC6.

## PROPOSAL P-DET-PATHS (Cabal Paths_*)

Bind `Paths_Cabal` / `Paths_haddock_api` datadir to a
deterministic prefix (`$out` or `/build`), not the private build
store.

**Falsifier:** `Paths_Cabal.hi` still contains `nix-PID-NONCE`.

## PROPOSAL P-DET-IFACE (interface-header class)

One supervised recipe with `THREADS=1` and
`enableParallelBuilding = false` (still offline, still no
post-build normalize). Compare `.hi` first-diff histogram.

**Falsifier:** 2213 non-Paths `.hi` files still all differ.

If that falsifier hits, parallelism is not the sole `.hi` cause.
Do not treat this proposal as a root-cause claim.

## Explicitly rejected

- Post-build UUID/`strip`/normalizer to force hash match
  (operator instruction; also hides the defect).
- Weakening AC6 / I-063.
- A third compiler build in this forensics slice.
- Editing `nix/native-ghc.nix` before isolated review of this
  proposal.
