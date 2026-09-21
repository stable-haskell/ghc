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
`docs/research/0013-amendment-proposal-pap-recursive-group-release-fence.md`.
No `setEnv`, no de-finalization. Fixture remains outside `oracle/0006`.

Gate: `make goal0000-tests` (wired into `check` / `CHECKS`).

## Recapture (I3-6)

The previous `parent-fail.txt` / `fixed-pass.txt` named `test_builds_verifies_and_matches_native` and an expectation of 3. That text is kept as `parent-fail-historical.txt`.

FACT. Current test `test_builds_verifies_matches_native_and_emits_seal`, infra3 tip, `goal0000-seal-wall-s=9.301`, `Ran 1 test in 9.309s`, OK. File: `fixed-pass.txt`.

FACT. Parent `da0a15c9` (replay of the commit before `1f63b199`) for `Codegen.java` and `Pap.java`, current test: both `RecMutCapture` and `R3RecFun`, at -O0 and -O1, fail verification `Bad local variable type ... b1(Fiber) @41 (reference_check is not assignable from bogus_type)`. File: `parent-fail.txt`.

FACT. Parent `a9f6416c` (replay of the commit before `39d06916`) emits `Pap.sharingEnv` and no `Pap.seal` / `Pap.unsafeSharingEnv`. The current test fails `Method ghcjvm/rts/Pap.unsafeSharingEnv not found` on all four pairs. File: `parent-fail-seal.txt`. RTS test classes were not rebuilt for those two parents, because `PapUnsafeSharingEnvTest` does not compile against the older `Pap`. The jars used were the parent `jvm/rts/src` and `jvm/compiler/src` only. Sources were restored afterward.
