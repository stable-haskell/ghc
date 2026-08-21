<!-- SPDX-License-Identifier: Apache-2.0 -->
# No live-recipe proposal (E5 `.hi` semantic diff)

This is **not** a recipe change. It does **not** edit
`nix/native-ghc.nix` or `nix/cabal-e1-storedir-wrapper.py`.
E6/E7 remain **forbidden**. No native-ghc derivation build.

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

## Verdict

**No live-recipe knob.** Six E5 `.hi` pairs name the same first
causal field: `mi_sr_flag_hash` (`IfaceDynFlags` fingerprint). The
value that produced that fingerprint is **not** in the files
(`FingerprintWithValue hash Nothing`). This slice identifies the
semantic field and rules out ABI/usage/decl propagation. It does
**not** name the DynFlags input that still differs between the two
E5 realizations.

Do not proceed to E6/E7. Do not post-process `$out`. Do not treat
RelBin byte offset 13 as a semantic field. Do not use branch
`ghc-9.14`.

## Why not propose a flags dump / fwrite recipe

Turning on `-fwrite-if-self-recomp-flags` would change every `.hi`
and is a live-recipe experiment, not a decode of the existing E5
bytes. The operator asked to decode the files that already exist.

## Cheap falsifier

A later claim that E5 `.hi` bytes differ in ABI, src, usages, decls,
or imported-module interface hashes is false for these six pairs.
A later claim that Dummy flags mismatch *causes* `Data.Maybe` usage
mismatch is false: usages stay equal and hash ABI.

If a later slice expands `IfaceDynFlags` from a new compile, it must
not edit these original `.hi` files or weaken AC6.
