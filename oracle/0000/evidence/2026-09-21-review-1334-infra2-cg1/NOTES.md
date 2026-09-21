# CG-1 regression fixture (outside frozen oracle/0006)

## Provenance (native capture; I2-5 / I2-6)

See `CAPTURE-TRANSCRIPT.md` in this directory for command, exit codes, stdout,
and the oracle binary SHA-256.

- Oracle GHC: `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
  (manifest `artifacts/native-ghc/manifest.json` binary_path /
  `binary_sha256` = `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`)
- Fixtures:
  - `RecMutCapture` — mutual `f`/`g`; ARGS=3 → expected **22** (`n *# 7# +# 1#`)
  - `R3RecFun` — original self-recursive reproducer; ARGS=3 → expected **35**
    (`n *# 11# +# 2#`)
- Expected outputs deliberately differ from ARGS text (I2-5).
- Not added to `oracle/0006/{corpus,expected}` (INV-TEST-001 / FREEZE §7.1).

## Lowering

Pap fields stay `final`. Recursive groups use `Pap.unsafeSharingEnv` over
pre-allocated arrays; codegen fills array *elements* after every Pap is bound,
then emits `Pap.seal()` (`VarHandle.releaseFence`). See
`docs/adr/0013-amendment-proposal-pap-recursive-group-release-fence.md`.
No `setEnv`, no de-finalization. Fixture remains outside `oracle/0006`.

Gate: `make goal0000-tests` (wired into `check` / `CHECKS`).
