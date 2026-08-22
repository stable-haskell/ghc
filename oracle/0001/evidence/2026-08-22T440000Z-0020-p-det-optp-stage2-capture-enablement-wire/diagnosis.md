<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CAPTURE first realization

Supervised `.#native-ghc-capture --offline` after enablement wire (`a811bdc`).

## FACT

| Item | Value |
|------|--------|
| drv | `/nix/store/dr14aggpsnsfb9kjbc0g246x83qiyxgp-ghc-jvm-native-oracle-9.14.drv` |
| drv hash | `sha256:1d0wpkj9f3hx7vj4hram6c5gkzi3a12qx01a51vhpbqwgd1i70ad` |
| incomplete out | `/nix/store/hr4ymp0qa767z3ijpbaf185v1lnsg0yw-ghc-jvm-native-oracle-9.14` |
| exit | 2 (Cabal-7125 hp2ps+unlit; stage2) |
| wall | ~2392s |
| log bytes | 170575 |
| out-link | absent (build failed) |

## OptPArgvCapture (trusted redacted shape)

**hp2ps** (`captured/stage2-cabal-logs/hp2ps-0.1-hp2ps.log`):

```
OptPArgvCapture v1 modes=--make leftover=18 rsp=1 n=40 err=no-primary-source : -package-env<path> --make -fbuilding-cabal-package -O -static -outputdir <path> ... -optP-include -optP<macros> ... -this-unit-id <id> ... -package-db <path> ...
```

**unlit** (`captured/stage2-cabal-logs/unlit-0.1-unlit.log`):

```
OptPArgvCapture v1 modes=--make leftover=1 rsp=1 n=40 err=no-primary-source : -package-env<path> --make ... -optP-include -optP<macros> ... -package-db <path> ...
```

## INFERENCE

- Actual invocation is **not** synthetic 2-token configure probe (`modes=none n=2`).
- argv uses **--make** mode with **rsp=1** (response file expanded), **n=40** tokens.
- Non-optP tokens include `-outputdir`, `-package-db`, `-this-unit-id`, include paths, etc.
- Enablement path (sandbox `GHC_JVM_OPTP_CAPTURE=1`) **worked**; capture hypothesis **not falsified**.

## Falsified

- Synthetic wrap-probe as actual shape (**NO**)
- Supervisor/host `--impure` env as capture path (**NO**; derivation export required)

## Post-capture

Temporary enablement **removed** before semantic/AC6 (see removal commit). Helper
`9446361e` remains env-gated default-off. Preserve `m75zq7di`, `izarymsg`, DX1.
No `--rebuild`. No semantic fix in this slice.
