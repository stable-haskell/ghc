<!-- SPDX-License-Identifier: Apache-2.0 -->
# Ordered determinism experiments (not executed)

This is a proposal. It does **not** edit `nix/native-ghc.nix`.
It does **not** normalize artifacts after build.
It does **not** weaken Goal 0020 AC6 or I-063.
It does **not** start a compiler build.

192200Z `P-DET-PREFIX` as GHC `-fdebug-prefix-map` is **withdrawn**.
Pinned GHC 9.14 has no such Haskell flag. C uses
`-optc-ffile-prefix-map`. Cabal Paths_* are a store-dir prefix, not a
compiler prefix-map.

Each experiment has its own falsifier. Do not batch them into one
recipe change. One heavy job at a time. A recipe edit creates a new
drv; AC6 then requires two matching realizations of **that** drv.

## Order

### E1 P-DET-STOREDIR (first)

Rewrite cabal `--store-dir` to a nonce-free path (`$out/cabal-store`
or equivalent) in the existing cabal wrapper. Do not patch the GHC
Makefile. Do not post-process `$out`.

**Independent target:** Cabal Paths_* strings, store `-I` includePaths
in `fingerprintDynFlags`, RTS `AutoApply.cmm.h` `__FILE__` under
store-dir.

**Falsifier:** two offline realizations of the **new** drv still
contain distinct `nix-PID-NONCE` in `Paths_Cabal.hi`, **or** Dummy.hi
`--show-iface` flags fingerprint still differs.

### E2 P-DET-BUILDDIR

Rewrite cabal `--builddir` to a nonce-free path (`$out/stageN` or
equivalent). Independent of store-dir.

**Independent target:** generated `GHC/Cmm/Parser.hs` /
`GHC/Parser.hs` strings in `bin/ghc` (builddir, not store).

**Falsifier:** those Parser.hs suffixes still contain `nix-PID-NONCE`
in `bin/ghc`.

### E3 P-DET-C-FILEMAP

Pass `-optc-ffile-prefix-map=${NIX_BUILD_TOP}=/build` (and C--/CPP
equivalents if a residual remains). Not a Haskell flag.

**Independent target:** C/Cmm `__FILE__` that still use `NIX_BUILD_TOP`
after E1/E2.

**Falsifier:** `AutoApply.cmm.h` or other C suffixes still contain
`nix-PID-NONCE`.

### E4 P-DET-OBJECT-DETERMINISM

Add `-fobject-determinism` to Cabal `program-options` / ghc-options.
CI/Makefile do not set it. `defaultFlags` does not include it.
`codeGenFlags` does, so the flags fingerprint **will** change versus
today; compare two new realizations, not against `7152296f…`.

**Independent target:** UniqueRenamer on Cmm; `.o` / `.a` after path
classes are stable.

**Falsifier:** after E1–E3 path strings are stable, `HS*.o` / archives
still differ.

### E5 P-DET-THREADS

`THREADS=1` and `enableParallelBuilding = false`. Independent of
object-determinism (`-j` remains in `cabal.project.common` unless
also removed; record that).

**Falsifier:** 2213 non-Paths `.hi` still all differ.

### E6 P-DET-GHCVERSION-REL (optional / likely no-op for flags)

Relative `-ghcversion-file=rts/include/ghcversion.h` like Hadrian.
`ghcVersionFile` is **not** in `IfaceDynFlags`.

**Falsifier:** Dummy flags fingerprint unchanged (predicted) and AC6
still fails. Skip if E1 already matched Dummy flags; do not spend a
full compiler build to confirm a predicted no-op unless review
requires it.

### E7 P-DET-UUID (last)

Darwin `-optl-Wl,-no_uuid`. settings today: `-Wl,-no_fixup_chains`
only. Last because UUID can be a function of other bytes.

**Falsifier:** `LC_UUID` still differs, or payload still differs with
equal UUID.

## Explicitly rejected

- GHC `-fdebug-prefix-map` (does not exist in 9.14).
- Post-build UUID/`strip`/normalizer.
- Weakening AC6 / I-063.
- Treating string-removal as AC6.
- A third compiler build in this forensics slice.
- Editing `nix/native-ghc.nix` before isolated review of **this**
  ordered plan.
- Cabal `install-dirs prefix:` as a Paths_* fix (store pkgroot
  ignores it).
- `--enable-relocatable` for libraries (`hasLibs` forces absolute).
