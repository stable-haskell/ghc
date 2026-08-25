<!-- SPDX-License-Identifier: Apache-2.0 -->
# Causal isolation note (001500Z update)

## Question

Which stable build input changes the flags fingerprint across the two
same-drv realizations (`1jsdhs6s…` vs `vpfkzw57…` of drv `4wma2186…`)?

## Verdict

**UNKNOWN.** P1 closed; candidates still do not reproduce observed FPs.

## Facts

1. Cabal `-optP-include`/`-optP<path>`: path string is hashed (`opt_P_signature`).
2. Path-only, identical content → flags FP differs (micro P1a≠P1b).
3. 234500Z F1==F2 was bare-path argv (path not in `opt_P`).
4. Sandbox roots and builddir reconstructed from setup-config + logs.
5. Reconstructed candidate micros change FP but match no wire-19 target.

## Falsified

- “`-optP-include` path sensitivity inconclusive / absent” as an algorithm fact.

## Still missing

Exact Dummy/Prelude ghc argv; fwrite detail; sandbox trees.

## Explicit AC6 rejections

Unchanged: LC_UUID/codesig-only and sandbox-nonce OptP alone are not
AC6-sufficient. (Note: Cabal `-optP` **path strings** are a distinct
hashed channel from the earlier “sandbox nonce inside OptP payload”
class that census showed absent.)
