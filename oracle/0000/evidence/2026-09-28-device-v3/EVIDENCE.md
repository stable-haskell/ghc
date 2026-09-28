<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 evidence (stream F, 2026-09-28)

Base `aa2f6892`, branch `agent/grok/device-v3`. All logs below were produced
on the branch tip unless noted. Oracle: pinned GHC 9.14
(`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14`,
`-O0`/`-O1`, `-threaded`). JVM: Temurin 25.0.3 (`--release 25`).
Measured on aarch64-darwin.

- `device-check.log`: `java -cp .build/jvm/rts:.build/jvm/rts-test
  ghcjvm.rts.DeviceCheck` — 40/40 `ok`, exit 0 (incl. the 5 per-path
  exit-flush checks and the link-refused check).
- `device-suites.log`: `python3 -m unittest
  tests.conformance.test_device_v3_native
  tests.conformance.test_device_v3_allowlist
  tests.conformance.test_device_v3_launcher` — 25/25 OK (native
  differentials 11, allowlist schema 9, launcher 5).
- `device-mutations.log`: `python3 -m unittest
  tests.conformance.test_device_v3_mutations` — 13/13 OK: green baseline
  plus 9 RED mutant kills, each with its named `FAIL` line, plus the
  patch-hygiene checks (single hunk, slice-local paths, table == patches
  on disk).
- `FAILING-FIRST.md`: the same suites on base `aa2f6892` (scratch worktree
  with only the test files copied over) — red as required, with the exact
  failing test names.

Reproduce (offline, from the worktree root, `JAVA_HOME` set to the pinned
Temurin, inside `nix develop --offline`):

```
make rts-build-fast rts-test-build-fast
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.DeviceCheck
python3 -m unittest tests.conformance.test_device_v3_allowlist \
  tests.conformance.test_device_v3_native \
  tests.conformance.test_device_v3_launcher \
  tests.conformance.test_device_v3_mutations
```

Slice gates also run on the tip (transcripts in the READY file, not
committed here): SelfCheck 194 ok / 0 FAIL, RtsIfaceCheck 89 ok / 0 FAIL,
`make primops-check` PASS, CompilerAbiCheck 503 ok incl. the AR-6 names
gate, `make goal0005-negative` OK. The JVM modules built via the W0.3
loud fallback (nix offline realisation unavailable; markers under the
worktree `.build`, untracked).
