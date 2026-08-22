<!-- SPDX-License-Identifier: Apache-2.0 -->
# Base install abi-hash wire first realization (630000Z)

Supervised NEW-drv `.#native-ghc --offline` after 620000Z MAY wire (helper
`de900dd4…`). Capture env off.

## FACT

| Item | Value |
|------|--------|
| drv | `idk3w4z8231qfx54jqmadzl5ql0a7hnj-ghc-jvm-native-oracle-9.14.drv` |
| incomplete out | `m9cw7y7sjn623jcw4flkmpq5ql0a7hnj-ghc-jvm-native-oracle-9.14` |
| exit | 1 (builder 2) |
| wall | ~2494s |
| peak_rss | ~84 MiB process group |

## Package progression (stage2 host, FACT from nix-build.log)

| Package | Result | vs m2rny7q1 (pre-wire) |
|---------|--------|------------------------|
| hp2ps-0.1 | **Completed** | same |
| unlit-0.1 | **Completed** | same |
| base-4.22.0.0 | **Completed** (install) | was **Installing** → `missing-source` |
| Cabal-syntax-3.17.0.0 | **Failed** `[Cabal-7125]` exit 2 | new downstream site |

No `OptPOutStableError` or `OptPArgvCapture` in build log (capture off).

## INFERENCE

610000Z install `--abi-hash` cwd-only probe fixes the captured
`missing-source` class at base **Installing library**. Overall native-ghc
build still fails later at Cabal-syntax rebuild (unrelated to install probe).

## Falsifier status (610000Z)

Hypothesis falsifier ("still fails base install with OptPOutStableError at same
site") is **not met** — base-4.22.0.0 **Completed**.

Preserve incomplete outs: `m9cw7y7s`, `m2rny7q1`, `pgcg3a3n`, `fn83yaj`, etc.
