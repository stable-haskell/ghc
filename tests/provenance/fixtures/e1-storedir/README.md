<!-- SPDX-License-Identifier: Apache-2.0 -->
# Frozen E1 P-DET-STOREDIR wrapper

Byte-identical copy of `nix/cabal-e1-storedir-wrapper.py` at
`dbbac97386c0550393e32ba81c65f16a5d83db88` (SHA-256
`e303a4a850c8cf504143f989d60a4e4cf46359757424281ce14db1f142816cb1`).

Used only by `tests.provenance.test_e1_storedir` so historical E1
"store-dir only / do not rewrite --builddir" assertions stay
immutable. Live wrapper contract is `tests.provenance.test_e2_builddir`.
