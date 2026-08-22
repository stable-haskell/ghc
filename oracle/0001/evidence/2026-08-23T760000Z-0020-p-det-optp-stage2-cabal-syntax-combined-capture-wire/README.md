<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX combined capture wire (760000Z)

750000Z MAY after 740000Z investigation (`2c289c5`) and combined-helper review.
One supervised NEW-drv `.#native-ghc-capture --offline`; enablement removed
post-capture.

| Item | Value |
|------|-------|
| Drv | `n3yi9jdircvig6f22d3y1lc5mrqnw7jd-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `d4x8nwk17ln3zsn4ymivfgxbmc7y5nrx-ghc-jvm-native-oracle-9.14` |
| Wall | ~1711s |
| Helper | `d55edb4a…` (9fab9f39 semantic + v2 diagnostics) |
| Invocation order | `OptPOutStableError` → v1 → `OptPCaptureExc` → v2 → `OptPRspCapture` |
| Exception | `OptPCaptureExc err=other msg=source dir is not writable` |
| v2 argv | `modes=--make leftover=140 rsp=1 n=215 err=other` |
| rsp | `OptPRspCapture v1 leftover=140 n=215` |

Preserve prior incomplete outs: `d3402mv6`, `5qbzcn4a`, `bql5hykw`, `m9cw7y7s`,
`idk3w4z`, `m2rny7q1`, `pgcg3a3n`, `fn83yaj`, `0c76rq9`, etc.
