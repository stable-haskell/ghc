<!-- SPDX-License-Identifier: Apache-2.0 -->
# T1b --check stage1 Mach-O mechanism study (230500Z)

Read-only comparison of preserved outs after 223500Z/224000Z.

Baseline `w83jjgvy…` vs check mirror `.cache/preserved-check-rrg5ni7q/…`.

## Facts
- 20 sampled stage1 `.o` (from prior payload/codegen sample): **all** have identical Mach-O section payloads (`__text` / `__cstring` / `__data` / `__const`).
- Instruction/data **code bytes do not differ** in this sample.
- 15/20 become byte-equivalent after normalizing GHC unique local labels (`_L*`, `_i*_str`) by `(suffix, type, sect, value)`.
- 4/20 keep a residual **stable external** `__DATA,__data` reloc `(addr → symbol)` pair-swap (e.g. Message.o: `BinaryFFIType` ↔ `BinaryRemoteRef`).
- Message.o: exactly 2 differing bytes, both in reloc `symbolnum` fields; nlist+strtab+section data identical.
- NoRegs.o: all 9 differing bytes are in the string table (unique spellings).

## Not proven
- A single GHC source lever that covers both unique-label spelling and stable DATA reloc swaps.
- AC6. No fix. No Option A / T1b edit. No heavy build.
