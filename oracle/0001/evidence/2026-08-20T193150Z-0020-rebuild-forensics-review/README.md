<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated rebuild-forensics review (MUST NOT complete)

Fresh read-only adversarial review at HEAD `c1cf2ae`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent,
`children_active` false. No third compiler build. `nix/native-ghc.nix`
untouched. AC6 / I-063 unchanged.

**VERDICT: MUST NOT complete Goal 0020.** F20-SECOND-BUILD remains
high. FACT vs PROPOSAL split is honest. Path-nonce embedding is
verified. 2213 non-Paths `.hi` diffs are a separate class.
P-DET-PREFIX / P-DET-PATHS / P-DET-IFACE **MAY** be implemented as
sequential recipe experiments. Post-build UUID/strip **MUST NOT**.
String-removal is not AC6.
