<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 one-realization CG argv analysis (123500Z; corrected)

## Facts

- **Host** ComponentsGraph flag hashes: `b43d8aa3…` ≠ `13aa0237…` ≠ `b839a31c…` (ABI/iface/src equal).
- **Build** ComponentsGraph flag hash: `f2e34e3e…` identical on all three outs.
- Harvested live argv/rsp is **build** Cabal (`stage1/build/build`); maps to D12 cpp tuple with relative `.p-det-optp-out-stable/stage1/…` `-I`/`-optP`/`-outputdir`; `picPOpts` absent.

## Verdict

Exact causal member **not** named from one realization.

Remaining gap is **not** cross-realization comparison of this harvest.
Gap: **`host_stage1_componentsgraph_live_argv_absent`**.

Same-drv `--check` of `5p3rhmxb…` **withdrawn** for the host residual (would only re-capture build argv).
