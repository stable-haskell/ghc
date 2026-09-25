<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coverage map — R-9 linker + R-10 Reader

| ID | Defect | Fix surface | Test | RED (parent `f533b7c3`) | GREEN (tip) |
|----|--------|-------------|------|-------------------------|-------------|
| C1a | word into lifted/ref field | `Linker.staticValue` | SelfCheck R-9 C1a; Repro | LINKED | Refused word-in-ref |
| C1b | undersized args | `Linker.enter` size check | SelfCheck R-9 C1b; Repro | LINKED | Refused args/fields |
| C1c | oversized args → IOOBE | same | SelfCheck R-9 C1c; Repro | UNCHECKED IOOBE | Refused |
| C1d | ConN word-into-ref shift | C1a path | SelfCheck R-9 C1d; Repro | LINKED wrong ConN | Refused |
| N2/C1e | word8 out of range | `checkWordRange` | SelfCheck R-9 N2; Repro | LINKED | Refused out of range |
| C7 | `super_class=0` ISE | `Loader.check` → Rejected | SelfCheck R-9 C7; Repro; Main exit 5 | UNCHECKED ISE | Rejected / exit 5 |
| C8 | import result_reps omit | Linker compare + Codegen emit | SelfCheck R-9 C8; Repro; Main exit 3 | LINKED | Refused / exit 3 |
| FE-08 | duplicate module manifest | Linker ctor | SelfCheck R-9 FE-08; Repro | LINKED | Refused duplicate manifest |
| FE-08c | duplicate binding | Linker ctor | SelfCheck R-9 FE-08c; Repro | LINKED | Refused duplicate binding |
| N1 | foreign binding id module | Linker ctor | SelfCheck R-9 N1; Repro FE08b | wrong attribution | Refused declared/names module |
| N3 | missing import arity / binding id | Linker plan/ctor | SelfCheck R-9 N3 | NPE/IAE class | Refused |
| V6.1 | exact keys expr/rhs/args | `Reader` allowedKeys | ReaderFe235Harness; Main exit 3 | exit 0 | Refused V6.1 / exit 3 |
| V6.5 | non-rec one bind | `Reader` let | harness; Main exit 3 | exit 0 | Refused V6.5 / exit 3 |
| C6 | LNE + ConRhs CCE | `Reader` refuse | harness; Main exit 3 | ClassCastException exit 1 | Refused V6.5 / exit 3 |

Module gates (writer): `SelfCheck` OK; `jstg-reader-check` OK; `compiler-test` OK.
