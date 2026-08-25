<!-- SPDX-License-Identifier: Apache-2.0 -->
# 155200Z — wire 15 post-run; Revision 38 production-falsified; adversarial hold

| Field | Value |
|-------|--------|
| Parent wire | 144500Z wire 15 (valid supervision) |
| Parent commit | `0be3306` (Revision 38) |
| Helper | `dad2c192fa1197d7e4f6f56f6d879e2dcd2eb64cfdfd542e17407ecbd33dad4f` |
| Incomplete out | `794y7zb9ichcbkn6q39kadzp8m2p5sm6-ghc-jvm-native-oracle-9.14` |
| Wall | 2756.0s |
| Exit | 1 |
| Prior falsified | Revision 37 on wire 14 (`yjjfbykk…`, helper `30100f5e…`) |

## Supervision (FACT — directly captured)

Foreground Cursor-task launch; `child_started`; heartbeats through 2700s;
`done exit=1 stop=None`; `launch-verification.json` audited `ok: true` at
launch. AUTHORIZED was local-only (not committed).

## Outcome (FACT — directly captured)

| Gate | Wire 14 (Rev 37) | Wire 15 (Rev 38) |
|------|------------------|------------------|
| libffi-clib | Completed | Completed |
| hpc-bin | Completed | Completed |
| host:hsc2hs configure | GHC-82272 | **Same GHC-82272** |

Cabal log modules missing: `C`, `Common`, `CrossCodegen`, `DirectCodegen`,
`Flags`, `HSCParser`, `ATTParser`, `UtilsCodegen`, `Compat.ResponseFile`,
`Compat.TempFile`. Those `.hs` files exist under
`/nix/store/6qyyjmkl…-source/src/` (path existence FACT on incomplete outs).

Revision 38 is **production-falsified**.

## Hold (policy)

`docs/operations/FAILURE-CLASSIFICATION.md` two-attempt rule: stop helper
edits; fresh read-only adversarial review before any Revision 39 or wire 16.

See `interface-map.md` for invocation path and fact classes.
