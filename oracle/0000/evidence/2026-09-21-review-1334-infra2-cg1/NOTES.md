# CG-1 regression fixture (outside frozen oracle/0006)

## Provenance (native capture precedes lowering)

- Oracle GHC: `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
  (manifest `artifacts/native-ghc/manifest.json` binary_path)
- Command: `ghc --make { -O0 | -O1 } -outputdir out -o prog Main.hs && ./prog 3`
- Fixture commit (this commit): `b55204182835d7277d42efae8baa38743660a6c3`
- Working tree commit at capture: `fdc0bd70ed1e14fde52b0897bce385a51d3e24e0` (before Pap/Codegen lowering)
- Result depends on captured `n` (ARGS=3), not apply argument 5; mutual `f`/`g`.
- Not added to `oracle/0006/{corpus,expected}` (INV-TEST-001 / FREEZE §7.1).

## Lowering (subsequent commit)

Pap fields stay `final`. Recursive groups use `Pap.sharingEnv` over pre-allocated
arrays; codegen fills array *elements* after every Pap is bound. No `setEnv`,
no de-finalization. Fixture remains outside `oracle/0006`.
