<!-- SPDX-License-Identifier: Apache-2.0 -->
# 063000Z — Rev43 build/include materialize adversarial review

Cleared-context read-only review of bounded Rev43 helper `d0919f64…`
(P-DET-OPTP-BUILD-INCLUDE-MATERIALIZE) after post-review-346 integration
(`e558784`). No recipe/nix/helper/oracle edit by this review. No Nix build.
No AUTHORIZED. No wire 20. No push.

## Verdict

**Rev43 fix accepted.** P1-03 closed to **FACT** via 060000Z forensics
characterization; P1-01 addressed. Dummy flags-fp equalization and
hsc2hs/no_out_optp scope preserved. **No** standing-auth retry,
first-realization, check-rebuild, production build, or wire 20 from this
review alone — operator must authorize one supervised attempt separately.

| Gate | Value |
|------|--------|
| `fix_accepted` | **true** |
| `retry_permitted` | **false** |
| `first_realization_permitted` | **false** |
| `check_rebuild_permitted` | **false** |
| `wire20_permitted` | **false** |
| `production_build_permitted` | **false** |
| AC6 | **false** |
| Goal complete | **false** |

## Independent checks (FACT)

- Base `e558784` (post-review-346 integration; Rev43 design after 050000Z)
- Helper `nix/optp_out_stable.py` SHA-256 `d0919f64…` (Rev43); prior Rev42
  `8bfec1bb…`
- `test_optp_out_stable.py` byte-identical to `870c296`
- Rev42 out `qr3aa9a41…` still **not valid** (rc=1)
- 032000Z forensics: `HsBaseConfig.h` / `EventConfig.h` under real
  `build/include`
- 060000Z tests: **21/21 OK** (16 materialize + 5 characterization)

## Adversarial Q&A

1. **build/include materialization correct?** **FACT:** bounded to
   `.../build/include`; exact header bytes; non-object filter; autogen
   distinct; nested subdirs rejected.
2. **P1-03 closed?** **FACT:** Rev42 empty SHADOW reproduced from git;
   Rev43 materializes forensics headers; pre/post `-I` argv closure.
3. **P1-01 addressed?** **FACT:** `include_dir` now calls
   `materialize_include_tree` for build/include suffix.
4. **Rev42 Dummy scope preserved?** **FACT:** two-out flags-fp equalization;
   non-$out `-I` unchanged; no_out_optp unchanged.
5. **Retry / production / wire20?** **false** from this review alone;
   operator authorization required for one supervised Rev43
   first-realization attempt.
6. **P0/P1?** 0 P0; 2 P1 carry-forward (ABI-src, production not
   re-validated); AC6 false.

## Finding counts

- P0 / critical: **0**
- P1 / high: **2** (carry-forward ABI-src; production validation pending)

## Closures

| ID | Status |
|----|--------|
| REV42-FAIL-ADV-P1-03 | **closed_fact** (060000Z characterization) |
| REV42-FAIL-ADV-P1-01 | **addressed** (Rev43 materialize) |

## Tests referenced (`tests_pass`)

- `tests/provenance/test_optp_stage2_rev43_build_include_materialize_060000Z.py`
- `tests/provenance/test_optp_stage2_rev43_build_include_characterization_060000Z.py`
- `tests/provenance/test_optp_stage2_rev43_build_include_adversarial_review_063000Z.py`

## Constraints honored

Recipe, flake, live helper, `test_optp_out_stable.py`, accepted ADRs, and
oracle expected results untouched by this review. Wrote only this evidence
directory and the adversarial contract test. No push. No wire 20. No
standing-auth launch.
