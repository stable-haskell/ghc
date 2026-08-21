<!-- SPDX-License-Identifier: Apache-2.0 -->
# Reserve review-146 (45 commits since review-96)

Parent: `ed4de28` (44 commits since annotated `review-96` on
`9b7a486`). This reservation is commit 45. Total commits at this
commit: 141. The 50-commit gate is named `review-146` (96+50).

## Reservation

Feature wiring of `nix/optp_out_stable.py`,
`nix/cabal-e1-storedir-wrapper.py`, and `nix/native-ghc.nix` stops
until an annotated `review-146` tag exists after the architecture /
correctness / security / resource review.

Diagnosis and isolated MAY/MUST NOT of P-DET-OPTP-SHADOW-LIFECYCLE
may continue. Do not reach 50 commits since `review-96` without
completing that review. Do not place the tag in this commit.

## Frozen (unchanged here)

- Live helper SHA-256
  `6740cc618f201df561c3562610b689f92e1545599d556384c6b85481a0f5e57a`
- Wrap SHA-256
  `28800b1e835849bf50017bc0ab7bdd98bb97a0b773e8121c550373d02ec2fe39`
- `nix/native-ghc.nix` SHA-256
  `33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae`
- Pin `stable-ghc-9.14` @ `2c2ebfa8a18a017f023d3681efc98e6731281abd`

## Forbidden

E6/E7. Goal 0020 completion. Goal 0001 unblock. `oracle/expected/0001/`.
`--rebuild`. Push. Native-ghc first-realization retry.
