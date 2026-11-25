# GHC Quality Lint Report (INV-QUAL-004)

Scope: .

## Summary

| rule | count |
| --- | --- |
| partial | 1098 |
| catchall | 15965 |
| flags | 2182 |
| note-dangling | 17 |
| note-duplicate | 7 |
| total | 19269 |

## Top offender files

| file | findings |
| --- | --- |
| Makefile | 2081 |
| native-hs/plan-model/PlanRouteCheck.hs | 706 |
| native-hs/wasmgc-writer/MstgToWasmGc.hs | 400 |
| tests/primops/fixtures/vecfmaminmax/VecFmaMinMaxModel.hs | 343 |
| tests/primops/fixtures/vecminmax-exact/VecMinMaxSelected.hs | 295 |
| tests/primops/fixtures/vecfmaminmax/VecFmaMinMaxSlice.hs | 259 |
| native-hs/plan-model/FinishedMethod.hs | 236 |
| native-hs/mstg-backend-bridge/MstgToJvmClass.hs | 201 |
| native-hs/mstg-backend-bridge/JvmProductionLower.hs | 176 |
| native-hs/plan-model/ModuleStmMainLower.hs | 168 |

## Top partial functions

| name | count |
| --- | --- |
| read | 445 |
| !! | 431 |
| last | 93 |
| tail | 64 |
| init | 45 |
| head | 19 |
| fromJust | 1 |

## Note graph stats

| metric | count |
| --- | --- |
| definitions | 41 |
| references | 67 |
| distinct titles | 36 |
| dangling references | 17 |

### Titles

| title | definitions | references |
| --- | --- | --- |
| Binary UserData | 0 | 1 |
| Caching the result of configuring the compiler | 0 | 1 |
| Deduplication during iface binary serialisation | 0 | 1 |
| Direct MSTG emission normalizations | 4 | 1 |
| Filepaths and Multiple Home Units | 0 | 1 |
| FingerprintWithValue | 2 | 0 |
| Fingerprinting IfaceDecls | 1 | 0 |
| Fingerprinting recursive groups | 1 | 0 |
| Foreign call results | 1 | 0 |
| Ignoring some flag changes | 1 | 4 |
| Implicit include paths | 7 | 2 |
| No PIE when linking | 1 | 1 |
| Object determinism | 1 | 1 |
| OptFacts WHNF soundness | 2 | 2 |
| Order of deduplication tables during iface binary serialisation | 0 | 2 |
| Orphan-like hash | 1 | 2 |
| Private fields in ModIface | 0 | 1 |
| Repeated -optP hashing | 2 | 34 |
| Representation-polymorphic operation results | 1 | 1 |
| SPECIALIZE to HDoc | 2 | 0 |
| SRTs | 1 | 0 |
| Self recompilation information in interface files | 0 | 1 |
| Sharing of ModIface | 0 | 1 |
| Strictness in ModIface | 0 | 1 |
| Symbolic paths | 0 | 1 |
| Tracking dependencies on primitives | 0 | 4 |
| Translating unboxed sums to unboxed tuples | 1 | 0 |
| Unarisation | 1 | 0 |
| Unique Determinism | 1 | 0 |
| Unique Determinism and code generation | 1 | 0 |
| Updating flag description in the User's Guide | 0 | 1 |
| When to recompile when export lists change? | 2 | 2 |
| Why do we import Prelude here? | 0 | 1 |
| path flags | 1 | 0 |
| path flags and recompilation | 5 | 0 |
| recursive SRTs | 1 | 0 |

## Findings (first 200)

| file:line | rule | name | message |
| --- | --- | --- | --- |
| Makefile:82 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:82 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:82 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:82 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:82 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:82 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:240 | flags | -Werror | GHC command missing -Werror |
| Makefile:240 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:240 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:240 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:240 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:240 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:240 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:241 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:241 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:241 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:241 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:241 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:241 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:274 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:274 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:274 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:274 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:274 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:274 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:290 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:290 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:290 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:290 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:290 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:290 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:306 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:306 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:306 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:306 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:306 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:306 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:322 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:322 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:322 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:322 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:322 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:322 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:338 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:338 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:338 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:338 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:338 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:338 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:548 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:548 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:548 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:548 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:548 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:548 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:942 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:942 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:942 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:942 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:942 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:942 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1078 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1078 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1078 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1078 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1078 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1078 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1087 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1087 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1087 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1087 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1087 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1087 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1106 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1106 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1106 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1106 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1106 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1106 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1144 | flags | -Werror | GHC command missing -Werror |
| Makefile:1144 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1144 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1144 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1144 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1144 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1144 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1145 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1145 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1145 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1145 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1145 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1145 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1186 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1186 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1186 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1186 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1186 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1186 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1200 | flags | -Werror | GHC command missing -Werror |
| Makefile:1200 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1200 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1200 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1200 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1200 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1200 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1201 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1201 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1201 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1201 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1201 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1201 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1215 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1215 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1215 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1215 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1215 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1215 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1216 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1216 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1216 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1216 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1216 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1216 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1217 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1217 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1217 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1217 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1217 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1217 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1221 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1221 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1221 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1221 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1221 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1221 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1454 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1454 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1454 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1454 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1454 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1454 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1466 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1466 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1466 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1466 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1466 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1466 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1542 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1542 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1542 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1542 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1542 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1542 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1570 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1570 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1570 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1570 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1570 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1570 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1594 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1594 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1594 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1594 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1594 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1594 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1606 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1606 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1606 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1606 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1606 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1606 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1618 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1618 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1618 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1618 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1618 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1618 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1631 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1631 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1631 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1631 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1631 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1631 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1643 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1643 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1643 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1643 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1643 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1643 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1655 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1655 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1655 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1655 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1655 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |
| Makefile:1655 | flags | -Wmissing-export-lists | GHC command missing -Wmissing-export-lists |
| Makefile:1666 | flags | -Wcompat | GHC command missing -Wcompat |
| Makefile:1666 | flags | -Wincomplete-uni-patterns | GHC command missing -Wincomplete-uni-patterns |
| Makefile:1666 | flags | -Wincomplete-record-updates | GHC command missing -Wincomplete-record-updates |
| Makefile:1666 | flags | -Widentities | GHC command missing -Widentities |
| Makefile:1666 | flags | -Wredundant-constraints | GHC command missing -Wredundant-constraints |

... and 19069 more (see --json output).
