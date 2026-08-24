<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 cross-store `rel_has_store_hash` root cause (060700Z)

## FACT (044400Z forensic)

| Item | Value |
|------|--------|
| Package log | `fs0w5p55…/stage2/logs/host/…/Cabal-syntax-3.17.0.0` SHA `f9275305…` |
| Gate | `OptPShadowRelTrace … site=approved_shadow_relative_optp gate=rel_has_store_hash` |
| Exception | `OptPCaptureExc … msg=shadow relative path escapes cwd` |
| Process cwd | `/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal-syntax` |
| Shadow dest | under `$out`=`fs0w5p55…` `…/build/.p-det-optp-out-stable/…/cabal_macros.h` |

`os.path.relpath(dest, cwd)` embeds `fs0w5p55…-ghc-jvm-native-oracle-9.14`, which
matches `_STORE_HASH_COMPONENT` → gate `rel_has_store_hash`.

## Why the gate exists

Store-hash components in the `-optP` / `@rsp` string would re-introduce `$out`
identity into GHC interface fingerprints (the original OptP nondeterminism class).
The five-gate checker must **not** be deleted.

## Smallest semantic fix

`choose_approved_shadow_rel_base`: when the only failing gate with process cwd is
`rel_has_store_hash`, retry the same five gates with `rel_base` = the approved
shadow `source_dir` containing dest. That relative string is
`.p-det-optp-out-stable/…` (store-hash-free). GHC must then run with
`cwd=rel_base` (`TransformResult.exec_cwd` / `subprocess.run`). Relative
non-`-optP` path flags are absolutized against the original package cwd before
the switch.

Adversarial boundary preserved: a store-hash directory **under** the shadow
still fails both cwd and shadow-base checks.

## Base helper

`base_optp_out_stable.py` SHA-256 `594d9b63…` (pre-fix live).
