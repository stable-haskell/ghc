<!-- SPDX-License-Identifier: Apache-2.0 -->
# Next evidence gap

## Exact gap
Prove whether the **stable `__DATA,__data` reloc target pair-swap** (Message.o / HSghci / Cabal Make·Simple exemplars) shares one causal root with **unique local-label spelling**, or is an independent emitter-order residual.

## Falsifiable next read-only step
1. On Message.o only: identify the owning GHC asm/data emitter locus that places the two adjacent DATA relocs for
   `_ghcizm9zi14_GHCiziFFI_zdfBinaryFFIType_closure` and
   `_ghcizm9zi14_GHCiziRemoteTypes_zdfBinaryRemoteRef_closure`.
2. State whether that locus iterates an unordered container (or otherwise non-deterministic order) **without** changing `__text` bytes.
3. Separately, name the unique-label allocation API whose spelling change alone explains NoRegs.o’s strtab-only 9-byte delta.

Do **not** implement a fix, broaden Option A/T1b, or launch Rule-14 until a fresh independent review sets `implementation_permitted=true` for one minimal lever (or explicitly authorizes two sequenced levers).
