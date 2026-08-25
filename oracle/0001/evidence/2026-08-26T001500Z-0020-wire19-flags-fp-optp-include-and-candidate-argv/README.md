<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 flags-fp: optP-include P1 + candidate argv (001500Z)

Goal 0020 **active**. AC6 **false**. `fix_permitted` **false**.
No live recipe edit. No wire 20. No standing-auth retry. No push.

Parents: `234500Z` isolation; `235500Z` sufficiency review (`W19-ISO-ADV-P1-01`).

## Verdict

**Causal input across the two `4wma2186…` realizations remains UNKNOWN.**

This slice **closes W19-ISO-ADV-P1-01**: Cabal’s `-optP-include` /
`-optP<path>` form hashes the **path string** into `opt_P_signature`, so
path-only changes with identical included content **do** change the flags
fingerprint. Reconstructed candidate path pairs from sandbox/out evidence
change FPs as expected but **do not** reproduce Dummy
`d5aff65c…`→`ad5e2fcd…` or Prelude `11e6bb7c…`→`91ff9e96…`. Exact full
compile argv is **not** recoverable from preserved trees.

## P1 close (FACT)

| Probe | Result |
|-------|--------|
| Cabal form, same content, path A vs B | **FP differs** |
| Cabal form, same path string family, content A vs C | **FP differs** |
| Broken 234500Z form (`-optP-include` + bare path) A vs B | **FP equal** (path never entered `opt_P`) |
| Broken form vs no-include control | **FP differs** (only `-include` token hashed) |

Algorithm: `addOptP` → `fingerprintStrings` of `toolSettings_opt_P` list;
Cabal emits `["-optP-include", "-optP" ++ path]` (`sources/Cabal.Program.GHC.optP-include.hs`).

## Tree inventory (FACT)

See `forensics/tree-inventory.json`.

- Sandbox roots from setup-config + wire-18/19 logs:
  `nix-16175-779025566` (baseline) / `nix-42115-324110903` (check).
- Cabal `--builddir`: `{sandbox}/source/_build/stage2`.
- `cabal_macros.h` byte-identical across outs; no nonce/`1jsdhs6s` inside.
- No ghc `.rsp`/`.args` remnants for Dummy/Prelude (only `ResponseFile` modules).
- Wire-19 `.hi` lack `-fwrite-if-self-recomp-flags` detail.
- Both setup-configs embed registered out `1jsdhs6s…` (not `vpfkzw57…`).

## Candidate argv (FACT / missing)

Template (INFERENCE from Cabal + logs, not a captured argv):

```
-optP-include -optP{builddir}/build/host/.../ghc-prim-0.13.1/build/autogen/cabal_macros.h
-I{builddir}/build/host/.../ghc-prim-0.13.1/build
-outputdir {same build leaf}
```

Micro with those reconstructed absolute strings (and nonce-embedded
`-outputdir`) yields distinct FPs base≠check; **zero** match to wire-19
targets (`micro/results.json`).

**Missing for exact match:** captured ghc argv / response file; detailed
IfaceDynFlags on wire-19 `.hi`; live sandbox trees; full package flag set
(language/exts/codegen) for Dummy/Prelude.

## Labels

- **FACT:** P1 closed; inventory; macros identical; no rsp; FPs not reproduced.
- **FALSIFIED as explanation of 234500Z F1==F2:** claim that `-optP-include`
  path sensitivity is inherently absent — that was an argv-form artifact.
- **HYPOTHESIS (still unproven as wire-19 cause):** compile-time absolute
  Cabal `-optP` macros path and/or stub/`-outputdir` include differed by
  sandbox root between realizations.
- **UNKNOWN:** exact `IfaceDynFlags` member/value pair on wire-19 Dummy/Prelude.

## AC6 / gates

AC6 false. `fix_permitted` false. No recipe edit authorized.
