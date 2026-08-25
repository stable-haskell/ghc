<!-- SPDX-License-Identifier: Apache-2.0 -->
# Causal isolation note (234500Z update)

## Question

Which stable build input changes the flags fingerprint across the two
same-drv realizations (`1jsdhs6s…` vs `vpfkzw57…` of drv `4wma2186…`)?

## Verdict

**UNKNOWN.** No falsifiable match to an observed wire-19 flags fingerprint.

## Facts

1. Algorithm: `fingerprintDynFlags` / `IfaceDynFlags` (9.14) and 9.8.4 tuple
   counterpart — see README.
2. Wire-19 Dummy/Prelude: ABI/src/opt equal; flags FP + interface hash differ;
   no `-fwrite-if-self-recomp-flags` detail on disk.
3. `ghc-prim` setup-config: only three sandbox-nonce strings differ; nonce-norm
   identical; both record `1jsdhs6s…` build paths.
4. Micro (shared `-outputdir`): GHC 9.14 repeatable; ghcversion / prefix-map /
   `-i` not hashed; `-I`, `-optP-D`, distinct `-outputdir`, `-fobject-determinism`
   change FP; wire-19 FPs not reproduced.

## Falsified

Sandbox nonce strings in setup-config as the hashed cause of flags-FP drift.

## Hypothesis (not a decision)

Compile-time hashed include/`opt_P` member (possibly absolute stub/`-outputdir`)
differed between builds without appearing as a nonce-norm setup-config delta.

## Explicit AC6 rejections

Unchanged: LC_UUID/codesig-only and sandbox-nonce OptP are not AC6-sufficient.
