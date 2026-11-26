<!-- SPDX-License-Identifier: Apache-2.0 -->
# Unified JSTG library directory (`native-hs/jstg/`)

Folded home (WO-Q5B, `INV-QUAL-001`) for the six retired JSTG micro-islands:

| Retired island | Contents now here |
|---|---|
| `native-hs/jstg-ast/` | `AstCheck.hs`, `Jstg/Ast.hs`, `Jstg/SrcLocRewrite.hs` (+ this note's `README.ast.md`) |
| `native-hs/jstg-reader/` | `GateCheck.hs`, `Main.hs`, `Jstg/Gate.hs`, `Jstg/Model.hs`, `Jstg/Json.hs` |
| `native-hs/jstg-validate/` | `*Validate*.hs`, `FullValidation*.hs`, `Composer*.hs`, `fixtures/` subtrees |
| `native-hs/jstg-input/` | `BoundedInput*.hs`, `fixtures/{vectors.tsv,check_vectors.py,README.md}` |
| `native-hs/jstg-lowerer/` | `Lowerer*.hs`, `LowerAddLiteral*.hs` |
| `native-hs/jstg-cas/` | `MstgCasHasher*.hs` |

All check binaries compile with a single include root: `-inative-hs/jstg`.
Module names are unchanged (`Jstg.Ast`, `Jstg.Json`, `Validate`, `BoundedInput`,
`Lowerer`, `MstgCasHasher`, ...), so only `-i` flags and file paths moved.
Check harnesses keep their historical binary names (e.g. `jstg-reader-check`).

See `README.ast.md` for the structured-reader (`Jstg.Ast`) design note.
