<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.17 Spec-union integrate (VERDICT eb699812 IWFU)

Rebased tip `eb699812` → `daf31a35` FF onto master `0a27ed99`, then
governor Spec-union re-cut:

- Spec tip: `d2fe7023` (`d2fe7023` full)
- Hashes: `86cb6128`

## Spec-union

- `IMPLEMENTED_COUNT` 367 → **375** (+ 8 MVar)
- `primops/implemented-names.txt` + `implemented-specs.tsv` regenerated
- `scripts/generate_primops.py` + `primops/generated/**`
- AR-6 exact equality **GREEN**
- `GOAL-0024` NORMATIVE re-pin `76f3127aa92a949f`

## Follow-ups taken

- BcTake/BcRead/BcPut park+wake+resume harness (105 / 105 / 1085)
- JSTG fixtures moved to `jvm/compiler/test/.../fixtures/mvar-block-cont/`
- MF17-4: frameless Spec BLOCK emitters → Codegen-owned refuse stubs

## Quotes

```
check_primops: 375 implemented names map exactly
AR-6 names gate: count / names == Primops.names() / specs GREEN
BcTake w[0]=105; BcRead w[0]=105; BcPut w[0]=1085
check-jvm mvar → 14/14 same
ownership-ok 33
normative freeze GOAL-0024 GREEN
```

Residuals: MF17-5/6 commit-split debt on prior tip history; BcMixed/Join/Alt/PutG not in today's cut.
