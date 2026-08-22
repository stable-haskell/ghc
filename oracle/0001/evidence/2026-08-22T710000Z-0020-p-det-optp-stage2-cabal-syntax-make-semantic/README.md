<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX-MAKE semantic proposal (710000Z)

700000Z v2 capture closed forensic gaps. Bounded fix: writable `-outputdir`
shadow root for existing `is_cabal_library_make_optp_probe` when cwd is
read-only. **Not wired.**

| Item | Value |
|------|-------|
| Live helper | `de900dd4…` |
| Proposed helper | `9fab9f39…` |
| Capture exc | `source dir is not writable` |
| v2 argv | 140 modules, rsp=1, n=215 tokens |
| Review | `720000Z` adversarial MAY/MUST-NOT-WIRE |

Stop: explicit MAY required before copy to `nix/optp_out_stable.py`. No build.
