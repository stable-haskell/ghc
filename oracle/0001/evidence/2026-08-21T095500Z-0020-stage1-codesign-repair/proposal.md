<!-- SPDX-License-Identifier: Apache-2.0 -->
# No live-recipe proposal (stage1 codesign forensic enablement)

This is **not** a recipe change. It does **not** edit
`nix/native-ghc.nix` or `nix/cabal-e1-storedir-wrapper.py`.
Ad-hoc re-sign of a **duplicate** `ghc` is forensic enablement only.
E6/E7 remain **forbidden**. No native-ghc derivation build.

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

## Verdict

**No live-recipe knob.** Orig and repaired-copy stage1, with identical
Dummy/Empty argv, produced byte-identical `.hi` and identical
IfaceDynFlags, including `opt_P_signature` fingerprint0. Stage1
binary difference is not the hashed flags input.

Do not add `codesign` to the Nix recipe from this slice. Do not
proceed to E6/E7.

## Cheap falsifier

If a later slice claims the two E5 stage1 GHCs inject different
`toolSettings_opt_P_fingerprint` under identical argv, Dummy.hi
SHA-256 `3f1508ecd3a37ae0495052b71bcc8ebe849cd248533802e911ede376d6950605`
on both sides of this probe rejects it.
