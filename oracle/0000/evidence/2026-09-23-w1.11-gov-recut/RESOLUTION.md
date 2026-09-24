<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.11 governor Spec-union re-cut — conflict resolution

**VERDICT:** `coord/verdicts/W1.11-r3-recut-2a62f6ae.md` — RE-CUT AGAIN.  
**Base:** exact master at start `281b8f15` (includes W1.13 @ `4856e61c` + PG-1 + W1.1-r3-gate).  
**Incoming tip:** `2a62f6ae` (MutVar family on W1.12-era Spec).

## Conflict files (union)

| File | Resolution |
|---|---|
| `Makefile` | Feature lists **union**: validate/census/native `exception,numeric,addr,array,bytearray,mutvar`; check-jvm `exception,numeric,array,bytearray,mutvar` |
| `Primops.java` | Keep W1.13 `registerByteArrayFamily` **and** W1.11 `registerMutVarFamily`; `SPEC_ABI=ghc-jvm-spec-w1.14`; digest recomputed over 367 rows |
| `CompilerAbiCheck.java` | ABI w1.14; row count **367**; keep AR-6 names gate; call `mutVarFamilyMatchesTable` |
| `Loader.java` | Allowlist **union**: ByteArray + ByteArrayOps + MutVar |

## Inventory

| Surface | Count |
|---|---|
| `Primops.names()` production | 367 (= 362 + 5 MutVar/ptr-eq) |
| `implemented-names.txt` / specs.tsv | 367 |
| `SPEC_INVENTORY_DIGEST` | `d9c0e28c5c216beb7785ce56ac52bd1da3ea20581b7367598cb9628c9cfa52d6` |

MutVar names added: `newMutVar#`, `readMutVar#`, `writeMutVar#`, `casMutVar#`, `reallyUnsafePtrEquality#`.
