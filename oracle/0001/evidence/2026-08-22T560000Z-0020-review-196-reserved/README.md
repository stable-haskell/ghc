<!-- SPDX-License-Identifier: Apache-2.0 -->
# Reserve review-196 (45 commits since review-146)

Parent: commit 44 since annotated `review-146` on `7edd669`. This
reservation is commit 45. The 50-commit gate is named `review-196`
(146+50).

## Reservation

Feature wiring of `nix/optp_out_stable.py`,
`nix/cabal-e1-storedir-wrapper.py`, `nix/native-ghc.nix`, and `flake.nix`
capture enablement **stops** until an annotated `review-196` tag exists
after the architecture / correctness / security / resource review.

540000Z / 550000Z base **install-step** capture enablement MAY is recorded
but **not authorized to wire** until `review-196` completes.

Diagnosis and isolated MAY/MUST-NOT may continue. Do not reach 50 commits
since `review-146` without completing that review. Do not place the tag in
this commit.

## Frozen (unchanged here)

- Live helper SHA-256
  `8c4fb4f12fa98b1359576fc93ad782436376ae9cf5786a1954d9753f91376f84`
- Wrap SHA-256 unchanged (`nix/cabal-e1-storedir-wrapper.py`)
- `nix/native-ghc.nix` SHA-256
  `33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae`
- `flake.nix` SHA-256
  `da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2`
- Pin `stable-ghc-9.14` @ `2c2ebfa8a18a017f023d3681efc98e6731281abd`

## Forbidden until review-196

Capture enablement wire. Native-ghc first-realization retry. Semantic
helper edits without fresh MAY. E6/E7. Goal 0020 completion. Goal 0001
unblock. `oracle/expected/0001/`. `--rebuild`. Push.

Preserve incomplete outs: `pgcg3a3n`, `fn83yaj`, `0c76rq9`, `m75zq7di`,
`hr4ymp0`, `izarymsg`, DX1 evidence.
