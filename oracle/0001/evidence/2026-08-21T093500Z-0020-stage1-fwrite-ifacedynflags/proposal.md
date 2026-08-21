<!-- SPDX-License-Identifier: Apache-2.0 -->
# No live-recipe proposal (stage1 fwrite IfaceDynFlags)

This is **not** a recipe change. It does **not** edit
`nix/native-ghc.nix` or `nix/cabal-e1-storedir-wrapper.py`.
E6/E7 remain **forbidden**. No native-ghc derivation build.

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

## Verdict

**No live-recipe knob.** Copy stage1 did not store IfaceDynFlags
(compile SIGKILL). Orig stored `opt_P_signature` is fingerprint0.
`--info` differs only in LibDir/unlit/Global Package DB paths, which
are not `fingerprintDynFlags` members. Settings files are identical.

The decoder limit on E5 `.hi` (fwrite off) is **not** crossed for a
two-sided IfaceDynFlags diff. Do not propose E6/E7, post-process, or
a LibDir rewrite.

## Cheap falsifier

If a later slice produces copy Dummy.hi with fwrite and shows
`cpp-options.signature` other than `(0000…0) []` while orig stays
fingerprint0 under identical argv, that would be the first two-sided
opt_P proof. This slice did not get that file.
