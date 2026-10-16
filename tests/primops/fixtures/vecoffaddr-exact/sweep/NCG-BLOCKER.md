<!-- SPDX-License-Identifier: Apache-2.0 -->
# NCG backend blocker: native OffAddr capture via NCG panics (0 rows)

Status: **backend blocker, preserved evidence**. The pinned oracle GHC's
native code generator (NCG) cannot compile the OffAddr sweep fixtures on
AArch64. This is a BACKEND blocker, not missing JVM emitter evidence:
no native oracle rows exist, so no native/JVM differential can run until
a working native route (the `-fllvm` probe in `LLVM-PROBE.md`) lands.

No blanket native-SIMD-impossible claim is made here: a prior real
128-bit 17-row LLVM success exists in the records
(`tests/primops/llvmtrial/10-trial.md`, PASS, byte-exact vs the frozen
scalar oracle).

## Preserved failure (parent-reported, NOT repeated by this task)

Per the coordinator brief: NCG panics with `Invalid Reg W128 13` at
`-O1` on both legs plus an `-O0` diagnostic; **0 native rows** were
captured. This task did not re-run the NCG route (reproduction would
spend the single heavy lease re-proving a recorded panic).

## Verified artifact (read from the sweep-exec worktree, read-only)

Byte-leg `-O1` NCG build log, exact bytes:

- Path:
  `subagent-v2-01a141ce-09b1-78c0-ad38-4b446f919798-01a1427e-bcff-76e1-8a3d-994aa1ced953/`
  `tests/primops/fixtures/vecoffaddr-exact/sweep/out/native-byte.build.log`
- Size: 437 bytes,
  sha256 `068b699690df1af6a85f59ec65fd53a0c3d44586a237f4a4e6f6483a91e4ddaa`
- Exact argv (from `capture-byte.sh` at that revision):
  `<oracle-ghc> --make -O1 -outputdir out -o prog
  VecOffAddrByteNativeMain.hs -L<nix-libiconv>/lib`,
  cwd = staging tmp holding `VecOffAddrByteEntry.hs` +
  `VecOffAddrByteNativeMain.hs` copies
- Oracle GHC:
  `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
  (sha256 `4239868a...4e6cb483`, matches `inputs.sha256` tooling)
- Verbatim log body:

```text
[1 of 3] Compiling VecOffAddrByteEntry ( VecOffAddrByteEntry.hs, out/VecOffAddrByteEntry.o )
<no location info>: error:
    panic! (the 'impossible' happened)
  GHC version 9.14:
	Invalid Reg
  W128 13
  Call stack:
      CallStack (from HasCallStack):
        pprPanic, called at ./GHC/CmmToAsm/AArch64/Ppr.hs:331:22 in ghc-9.14:GHC.CmmToAsm.AArch64.Ppr

Please report this as a GHC bug:  https://github.com/stable-haskell/ghc/issues

```

Panic site: `GHC.CmmToAsm.AArch64.Ppr` (`pprPanic`, `Ppr.hs:331`) while
compiling `VecOffAddrByteEntry` (`[1 of 3]`, i.e. the first of the
three `--make` units). Same family as the llvmtrial Control-B NCG
refusal (`getRegister' (CmmLit:CmmVec)` at `CodeGen.hs:836` on the
128-bit FMA slice): the AArch64 NCG backend cannot lower this vector
code. The `W128 13` register is a 128-bit vector register the AArch64
pretty-printer has no mapping for.

## Scope notes (INV-TEST-002)

- FACT (verified bytes above): byte-leg `-O1` NCG capture panics with
  `Invalid Reg / W128 13`; 0 rows.
- REPORTED (coordinator brief, preserved; no second on-disk artifact was
  found in this worktree's reachable records): the lane-leg `-O1`
  capture panics identically, and an `-O0` diagnostic shows the same
  backend refusal. Lane NCG behavior is therefore parent-reported, not
  independently re-verified here.
- INFERENCE: any NCG `-O0`/`-O1` retry on these fixtures will panic the
  same way; the LLVM backend route is the qualified next probe.
- NOT claimed: that no native route exists (the LLVM probe is exactly
  that route), or anything about wide (W256+) vectors.
