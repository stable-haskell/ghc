# Goal 0004 freeze inventory recheck

Independent re-measurement of every value in
`oracle/0003/evidence/2026-09-06-oracle-provenance-drift/GOAL-0004-FREEZE-INVENTORY.md`
before that inventory is ratified into `docs/testing/GOAL-0004-FREEZE.md`.

- **Inventory HEAD:** `10681cb6c6b796b1531a99b9b74ce4b850857e57`
- **Recheck HEAD:** `9f9fac0f12ff05c0d03e7b908bdb640019c58058`
- **Method:** sha256 / field / live store object computed from the artefact
  at recheck HEAD. Recorded column is then filled from the committed
  inventory text. Measurement did not start from the inventory.
- **Clean checkout:** `git archive HEAD` into `/tmp/ghc-jvm-archive.DjYW0e`
  (7320 files). A tracked file present there is **clean-checkout**. A Nix
  store object or `JAVA_HOME` JVM is **machine-local**.
- **Not done:** `docs/testing/GOAL-0004-FREEZE.md` was not created or
  edited. `state/goal-state.json` was not edited.
  `artifacts/native-ghc/` was read, not written.

**Counts:** 136 AGREE, 5 DISAGREE, 141 entries.

---

## Disagreements

These are real. Between inventory HEAD `10681cb6` and recheck HEAD
`9f9fac0f`, `git diff --stat` names `docs/spec/JSTG-V1.md` (+32 lines)
and `patches/ghc/jstg/validate.py` (+11 / −2). A freeze ratified from
the inventory without updating these two hashes would pin stale spec
and validator bytes.

| Entry | Inventory recorded | Measured now | Verdict | Clean checkout? |
|---|---|---|---|---|
| docs/spec/JSTG-V1.md sha256 | `358d3c301e48a30ecf5bebebc1a86aa325635b346672ec7484052e97f75f4a4c` | `261efbd1f092d3f8eda158a2e2670a4cbefd2a483d20270b5129491188f6accf` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/spec/JSTG-V1.md bytes | `10327` | `11625` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/jstg/validate.py sha256 | `d99847950382a376a001a5dbb54c2a82ff4e51cc2a2a96cef990b7b3f3762a98` | `96667b781d813fedd50338f66b56f085163881a7aea0de0a3d0785965423c052` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/jstg/validate.py bytes | `15505` | `15978` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| inventory HEAD | `10681cb6c6b796b1531a99b9b74ce4b850857e57` | `9f9fac0f12ff05c0d03e7b908bdb640019c58058` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |

Cause, in one line each:

- **JSTG-V1.md** and **validate.py** changed on master after the
  inventory (R1.1 / R2.1 / R3.5 work in `537a3d29` and `80f8cfaa`).
  Re-hash before ratifying.
- **inventory HEAD** is not an artefact pin; it records when the
  inventory was taken. Expected to differ. Do not copy `10681cb6` into
  the freeze as if it were current.

---

## Machine-local entries

These cannot be verified from `git archive HEAD` alone. That is the H8
shape: a freeze that can only be checked on a machine that already has
the Nix store objects.

| Entry | Inventory recorded | Measured now | Verdict | Clean checkout? |
|---|---|---|---|---|
| nix_output_path | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14` | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| binary_path | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| live yvg3dxx4 bin/ghc sha256 | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | **AGREE** | machine-local (Nix store object; not in `git archive HEAD`) |
| nix_derivation | `/nix/store/9zvzh4aylg7fbrxzkr7096b0bxc9060l-ghc-jvm-native-oracle-9.14.drv` | `/nix/store/9zvzh4aylg7fbrxzkr7096b0bxc9060l-ghc-jvm-native-oracle-9.14.drv` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| live drv sha256 | `305e8322764d72b96ffe7fe26e51c0fcaa509303cf012aa653757020f3bcae31` | `305e8322764d72b96ffe7fe26e51c0fcaa509303cf012aa653757020f3bcae31` | **AGREE** | machine-local (Nix store object; not in `git archive HEAD`) |
| ghc --version | `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)` | `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)` | **AGREE** | machine-local (Nix store object; not in `git archive HEAD`) |
| sentinel ORACLE_GHC | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| runtime-closure.json output | `/nix/store/fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14` | `/nix/store/fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| supersedes.bin / live fwm0rr1n sha256 | `7152296feff9fa4d522cfed8032b3b39b8e3c1a83d1dc9a28a7e4391b773b8af` | `7152296feff9fa4d522cfed8032b3b39b8e3c1a83d1dc9a28a7e4391b773b8af` | **AGREE** | machine-local (Nix store object; not in `git archive HEAD`) |
| JVM-005 fp0 | `ef40f1f38f5647f54cd92ed14278ae400ae2f3ca34f2cbd2aec446cd9c1ce14d` | `ef40f1f38f5647f54cd92ed14278ae400ae2f3ca34f2cbd2aec446cd9c1ce14d` | **AGREE** | clean-checkout for the string in tracked outcomes.txt; the classfile bytes at out/path-a are untracked / machine-local |
| JAVA_HOME | `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3` | `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| java.specification.version | `25` | `25` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| java.class.version | `69.0` | `69.0` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| bin/java sha256 | `0a1eea36b7899323b32caab6f1d0e416ad7208792b076391278062efab4b15d8` | `0a1eea36b7899323b32caab6f1d0e416ad7208792b076391278062efab4b15d8` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| Temurin build | `25.0.3+9` | `25.0.3+9` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |

The **strings** `binary_path`, `nix_output_path`, `nix_derivation`,
`sentinel ORACLE_GHC`, `runtime-closure.json output`, and `JAVA_HOME`'s
package name live in tracked files (clean-checkout). Confirming that
the named store path exists and that its `bin/ghc` / `bin/java` hash
matches is machine-local. On a clean clone without those `/nix/store`
realisations, live sha256 / `ghc --version` / `java -version` are
**ABSENT until Nix realises them**.

`git archive` confirmed every tracked freeze file listed below is
**IN_ARCHIVE**. `docs/testing/GOAL-0004-FREEZE.md` is **NOT_IN_ARCHIVE**
(still ABSENT, as the inventory said).

---

## All entries

| Entry | Inventory recorded | Measured now | Verdict | Clean checkout? |
|---|---|---|---|---|
| artifacts/native-ghc/manifest.json sha256 | `7a5ff5a61ab6d5123c4a0e8bfcc3511b61695e9fdd311eef54c918ee2c2c3043` | `7a5ff5a61ab6d5123c4a0e8bfcc3511b61695e9fdd311eef54c918ee2c2c3043` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| artifacts/native-ghc/manifest.json bytes | `7476` | `7476` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| nix_output_path | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14` | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| binary_path | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| binary_sha256 declared | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| live yvg3dxx4 bin/ghc sha256 | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | **AGREE** | machine-local (Nix store object; not in `git archive HEAD`) |
| nix_derivation | `/nix/store/9zvzh4aylg7fbrxzkr7096b0bxc9060l-ghc-jvm-native-oracle-9.14.drv` | `/nix/store/9zvzh4aylg7fbrxzkr7096b0bxc9060l-ghc-jvm-native-oracle-9.14.drv` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| live drv sha256 | `305e8322764d72b96ffe7fe26e51c0fcaa509303cf012aa653757020f3bcae31` | `305e8322764d72b96ffe7fe26e51c0fcaa509303cf012aa653757020f3bcae31` | **AGREE** | machine-local (Nix store object; not in `git archive HEAD`) |
| nix_output_hash declared | `sha256:11i3ib8jznyvb5wllclpppj288n4vy4mfx8f9aiks8sn56kh1x5d` | `sha256:11i3ib8jznyvb5wllclpppj288n4vy4mfx8f9aiks8sn56kh1x5d` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| ghc_rev | `2c2ebfa8a18a017f023d3681efc98e6731281abd` | `2c2ebfa8a18a017f023d3681efc98e6731281abd` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| ghc --version | `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)` | `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)` | **AGREE** | machine-local (Nix store object; not in `git archive HEAD`) |
| sentinel ORACLE_GHC | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| artifacts/native-ghc/runtime-closure.json sha256 | `b95273218981103e178178a647ae88fbf1e795d5a1745189777197416697e14d` | `b95273218981103e178178a647ae88fbf1e795d5a1745189777197416697e14d` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| artifacts/native-ghc/runtime-closure.json bytes | `840` | `840` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| runtime-closure.json output | `/nix/store/fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14` | `/nix/store/fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14` | **AGREE** | clean-checkout (field in a tracked JSON/Makefile); the store path it names is machine-local |
| runtime-closure.json fingerprint_sha256 | `47dd173153f35f6c1191bdb60ac08699ce28043745584f27f89a012c4002c99d` | `47dd173153f35f6c1191bdb60ac08699ce28043745584f27f89a012c4002c99d` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| supersedes.bin / live fwm0rr1n sha256 | `7152296feff9fa4d522cfed8032b3b39b8e3c1a83d1dc9a28a7e4391b773b8af` | `7152296feff9fa4d522cfed8032b3b39b8e3c1a83d1dc9a28a7e4391b773b8af` | **AGREE** | machine-local (Nix store object; not in `git archive HEAD`) |
| profiles/initial-profile.json sha256 | `59168430bc6e539d5a780cf593e5914face5519147666e65dbecaa8d52af32d0` | `59168430bc6e539d5a780cf593e5914face5519147666e65dbecaa8d52af32d0` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profiles/initial-profile.json bytes | `717` | `717` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.profile_id | `stable-ghc-9.14` | `stable-ghc-9.14` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.source_profile | `stable-ghc-9.14` | `stable-ghc-9.14` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.jstg_abi | `jstg-0.1-draft` | `jstg-0.1-draft` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.rts_abi | `ghc-jvm-rts-0.1-draft` | `ghc-jvm-rts-0.1-draft` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.jdk_profile | `jdk-25` | `jdk-25` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.classfile_major | `69` | `69` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.machine_model | `jvm64` | `jvm64` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.platform_profile | `pure+ffm-darwin-aarch64` | `pure+ffm-darwin-aarch64` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.bytecode_library | `jdk-25-classfile-api` | `jdk-25-classfile-api` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.integration_route | `in-tree-backend-hook` | `in-tree-backend-hook` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.ghc_origin | `https://github.com/stable-haskell/ghc` | `https://github.com/stable-haskell/ghc` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.ghc_rev | `2c2ebfa8a18a017f023d3681efc98e6731281abd` | `2c2ebfa8a18a017f023d3681efc98e6731281abd` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.bootstrap_ghc | `9.8.4` | `9.8.4` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| profile.word_bits | `64` | `64` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| schemas/profile.schema.json sha256 | `7845633b375816e89df06d90ff0f730c1c530caeac0b7a07332d2e1158b9a41f` | `7845633b375816e89df06d90ff0f730c1c530caeac0b7a07332d2e1158b9a41f` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| schemas/profile.schema.json bytes | `1371` | `1371` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/spec/JSTG-V1.md sha256 | `358d3c301e48a30ecf5bebebc1a86aa325635b346672ec7484052e97f75f4a4c` | `261efbd1f092d3f8eda158a2e2670a4cbefd2a483d20270b5129491188f6accf` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/spec/JSTG-V1.md bytes | `10327` | `11625` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| schemas/jstg-v1.schema.json sha256 | `62cdde05722fa53bd4f88d224eead13e6e1dab05157defbda585c2f93d1b32fd` | `62cdde05722fa53bd4f88d224eead13e6e1dab05157defbda585c2f93d1b32fd` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| schemas/jstg-v1.schema.json bytes | `1469` | `1469` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/bundle.txt sha256 | `9917dd52302baa8f5ed277397ce494d7b45d7d8c22c48c5e995e098615f631e1` | `9917dd52302baa8f5ed277397ce494d7b45d7d8c22c48c5e995e098615f631e1` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/bundle.txt bytes | `1291` | `1291` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| bundle.txt magic line | `GHC-JVM-ADAPTER-BUNDLE-v0` | `GHC-JVM-ADAPTER-BUNDLE-v0` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C1Prim-stg.txt sha256 | `90b6edbd725202bccec15d9b46800c0af9712ce8c7946b55994ff7e118d8224c` | `90b6edbd725202bccec15d9b46800c0af9712ce8c7946b55994ff7e118d8224c` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C1Prim-stg.txt bytes | `1386` | `1386` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C2Data-stg.txt sha256 | `c37af52785f874c006327d347d3f962168ed87e9b53586a23fd6fae2969c1303` | `c37af52785f874c006327d347d3f962168ed87e9b53586a23fd6fae2969c1303` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C2Data-stg.txt bytes | `4776` | `4776` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C3Clos-stg.txt sha256 | `ee23fdcf0c407329088ad04fe1435ef948695b446f0ca9250d00f88db052500f` | `ee23fdcf0c407329088ad04fe1435ef948695b446f0ca9250d00f88db052500f` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C3Clos-stg.txt bytes | `2498` | `2498` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C4Rec-stg.txt sha256 | `a762728e266f1b3fe7d995ee53ce33ace45f163443ef21cc166ca80f4ac7f84c` | `a762728e266f1b3fe7d995ee53ce33ace45f163443ef21cc166ca80f4ac7f84c` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C4Rec-stg.txt bytes | `6601` | `6601` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C5Unar-stg.txt sha256 | `5a705c67a8170a12d917f0ab30e63667910ec5fe1346f2836d5a28a57e87a18d` | `5a705c67a8170a12d917f0ab30e63667910ec5fe1346f2836d5a28a57e87a18d` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C5Unar-stg.txt bytes | `1149` | `1149` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C6Xmod-stg.txt sha256 | `0094bc628e65cf452774d4c16974d1de091cf60ad1d54c877e0f029e5995d0e5` | `0094bc628e65cf452774d4c16974d1de091cf60ad1d54c877e0f029e5995d0e5` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C6Xmod-stg.txt bytes | `1141` | `1141` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C7Reject-stg.txt sha256 | `599f70dbd1a92f4781e7220125d4e87fb7f4015ccbfa28534e3329d43f99afb2` | `599f70dbd1a92f4781e7220125d4e87fb7f4015ccbfa28534e3329d43f99afb2` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/corpus/observed/C7Reject-stg.txt bytes | `806` | `806` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/jstg/canonical.py sha256 | `63fff2f39935f996b77f0575a70b3183f0ab54a4824ce5cbcec01406362a0c82` | `63fff2f39935f996b77f0575a70b3183f0ab54a4824ce5cbcec01406362a0c82` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/jstg/canonical.py bytes | `4241` | `4241` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/jstg/features.py sha256 | `3010f79239cd19dec8e2cb7d87225ada7ddd1c9a6a391994f6864dcfd7a69dc3` | `3010f79239cd19dec8e2cb7d87225ada7ddd1c9a6a391994f6864dcfd7a69dc3` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/jstg/features.py bytes | `3737` | `3737` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/jstg/validate.py sha256 | `d99847950382a376a001a5dbb54c2a82ff4e51cc2a2a96cef990b7b3f3762a98` | `96667b781d813fedd50338f66b56f085163881a7aea0de0a3d0785965423c052` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| patches/ghc/jstg/validate.py bytes | `15505` | `15978` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| features.MAGIC | `GHC-JVM-ADAPTER-BUNDLE-v0` | `GHC-JVM-ADAPTER-BUNDLE-v0` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| features.OPTIONAL_PREFIX | `x-` | `x-` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| features.SUPPORTED_FEATURES empty | `True` | `True` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/policy/JSTG-VERSION-POLICY.md sha256 | `c2b6591fa0b58117a72d10c230d6f5c9a5233a06cda7c3ae4bf3f3fa62790f0d` | `c2b6591fa0b58117a72d10c230d6f5c9a5233a06cda7c3ae4bf3f3fa62790f0d` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/policy/JSTG-VERSION-POLICY.md bytes | `3107` | `3107` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/testing/GOAL-0003-FREEZE.md sha256 | `c459b95e3d55daaf98602963ceba259154bd6503eec76a76daf8153b55f26c04` | `c459b95e3d55daaf98602963ceba259154bd6503eec76a76daf8153b55f26c04` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/testing/GOAL-0003-FREEZE.md bytes | `4734` | `4734` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| spikes/classfile/out/jvm-outcomes.txt sha256 | `7252ae8c99ddcadfdb4d971d745615e1b60b8d7d63928adbe4a2cec4f904c3ea` | `7252ae8c99ddcadfdb4d971d745615e1b60b8d7d63928adbe4a2cec4f904c3ea` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| spikes/classfile/out/jvm-outcomes.txt bytes | `1385` | `1385` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| JVM-001 status | `PASS` | `PASS` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| JVM-005 N | `30` | `30` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| JVM-005 fp0 | `ef40f1f38f5647f54cd92ed14278ae400ae2f3ca34f2cbd2aec446cd9c1ce14d` | `ef40f1f38f5647f54cd92ed14278ae400ae2f3ca34f2cbd2aec446cd9c1ce14d` | **AGREE** | clean-checkout for the string in tracked outcomes.txt; the classfile bytes at out/path-a are untracked / machine-local |
| Limits.java sha256 | `885310bb8da37d0a1d7eb00c4a7db989daa2d30d82a893905d154f654525f82b` | `885310bb8da37d0a1d7eb00c4a7db989daa2d30d82a893905d154f654525f82b` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Limits.java bytes | `738` | `738` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Limits.SEED | `20260821` | `20260821` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Limits.METHOD_CODE_MAX | `65535` | `65535` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Limits.POOL_MAX | `65535` | `65535` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Limits.SPLIT_BLOCK_MAX | `8000` | `8000` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Limits.N_REPEATS | `30` | `30` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| flake.nix jdk | `temurin-bin-25` | `temurin-bin-25` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| flake.lock nixpkgs rev | `07e1d92cdc0ed416cfa11ff3ca40d17e61cfba7a` | `07e1d92cdc0ed416cfa11ff3ca40d17e61cfba7a` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| flake.lock nixpkgs narHash | `sha256-PShzS87awOlE5XWkxUGBd/58/F+AtE2ZMgFffKj4r8s=` | `sha256-PShzS87awOlE5XWkxUGBd/58/F+AtE2ZMgFffKj4r8s=` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| flake.lock nixpkgs lastModified | `1787172299` | `1787172299` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| classfile Makefile --release 25 | `True` | `True` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| JAVA_HOME | `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3` | `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| java.specification.version | `25` | `25` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| java.class.version | `69.0` | `69.0` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| bin/java sha256 | `0a1eea36b7899323b32caab6f1d0e416ad7208792b076391278062efab4b15d8` | `0a1eea36b7899323b32caab6f1d0e416ad7208792b076391278062efab4b15d8` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| Temurin build | `25.0.3+9` | `25.0.3+9` | **AGREE** | machine-local (JAVA_HOME / live JVM; not in `git archive HEAD`) |
| oracle/0001/contract.json sha256 | `9566ccf0586b577a27948600eb20f210f910142032ccb1fac57ce1a64ba5a268` | `9566ccf0586b577a27948600eb20f210f910142032ccb1fac57ce1a64ba5a268` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| oracle/0001/contract.json bytes | `12191` | `12191` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md sha256 | `764f6500425cb3ea228accc79a86fea9cf15b15487e0eb1211613c09a24a7b38` | `764f6500425cb3ea228accc79a86fea9cf15b15487e0eb1211613c09a24a7b38` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract seeds.classfile_adversarial | `20260821` | `20260821` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract seeds.reachability_random_graphs | `20260820` | `20260820` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract seeds.storage_microbench | `20260822` | `20260822` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.classfile_method_code_max | `65535` | `65535` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.classfile_constant_pool_max | `65535` | `65535` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.split_block_code_max | `8000` | `8000` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.direct_call_fuel | `64` | `64` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.java_accelerator_max_frames | `256` | `256` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.haskell_logical_stack_limit | `10000` | `10000` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.storage_iterations | `100000` | `100000` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.storage_wall_seconds_max | `120` | `120` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.hrp_max_fixed_point_rounds | `1024` | `1024` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.hrp_max_chain_length | `64` | `64` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.hrp_max_objects | `10000` | `10000` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.hrp_random_graph_count | `32` | `32` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.spike_wall_seconds | `7200` | `7200` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.spike_no_output_seconds | `600` | `600` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.spike_max_processes | `12` | `12` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract thresholds.spike_max_log_bytes | `524288000` | `524288000` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| contract.jdk_profile | `jdk-25` | `jdk-25` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| N_REPEATS key in contract.json | `ABSENT` | `ABSENT` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Thresholds.DIRECT_CALL_FUEL | `64` | `64` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Thresholds.JAVA_ACCEL_MAX_FRAMES | `256` | `256` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| Thresholds.HASKELL_LOGICAL_STACK_LIMIT | `10000` | `10000` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| sources/manifest.json sha256 | `962988f652980005835396980339ceebf0f81321e89b15db930b819a6c607083` | `962988f652980005835396980339ceebf0f81321e89b15db930b819a6c607083` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| sources/manifest.json bytes | `9582` | `9582` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/adr/0002 sha256 | `e0b2e82b6dbc228490426f7b0269bf9f0ab4d975e59fb5ed8bdb600fcd92a58e` | `e0b2e82b6dbc228490426f7b0269bf9f0ab4d975e59fb5ed8bdb600fcd92a58e` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/adr/0003 sha256 | `e931eed0d98bcfb8a9903c8c2a9c6cddde2267b98f8d38264d6d254ad607d5c1` | `e931eed0d98bcfb8a9903c8c2a9c6cddde2267b98f8d38264d6d254ad607d5c1` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/adr/0006 sha256 | `cb76f7965215913178991ec791fd6196aa6e4f61f709809347de59f684ef1428` | `cb76f7965215913178991ec791fd6196aa6e4f61f709809347de59f684ef1428` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/adr/0009 sha256 | `2f6c398445486237092f0df86aafbf416e447b88a0905da8a0e0da9ceedfc4fc` | `2f6c398445486237092f0df86aafbf416e447b88a0905da8a0e0da9ceedfc4fc` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/architecture/INVARIANTS.md sha256 | `2389d06e4ac537ab48cba00562dcce3f8aa3d891b627a61d2e70cea61f41b2ce` | `2389d06e4ac537ab48cba00562dcce3f8aa3d891b627a61d2e70cea61f41b2ce` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/architecture/GOAL-0004-INTERFACE-MAP.md sha256 | `caac499e75f0785be651e42de22529cd073f88aafb6ed818cbeceeaeb64e85cc` | `caac499e75f0785be651e42de22529cd073f88aafb6ed818cbeceeaeb64e85cc` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| flake.nix sha256 | `a81f91f990507e5077ff3e378d38fcfd208ff09b8d5fac7ea712c6095df31bd4` | `a81f91f990507e5077ff3e378d38fcfd208ff09b8d5fac7ea712c6095df31bd4` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| flake.lock sha256 | `af3770c606020fd9ad7fd78e440ab1f0e0c4599b44441c5126e9c413f52b0a81` | `af3770c606020fd9ad7fd78e440ab1f0e0c4599b44441c5126e9c413f52b0a81` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| backend/src/Placeholder.java sha256 | `8cda790bbd4f0ebe74becea432598b0499e612e45c04a5e4bc402403f2083f5c` | `8cda790bbd4f0ebe74becea432598b0499e612e45c04a5e4bc402403f2083f5c` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| spikes/stack/results/stack-cases.txt sha256 | `51bbcfd5078d2d8ce7cd66c8547a91e04bcaf253d576483247a782c5e3111b66` | `51bbcfd5078d2d8ce7cd66c8547a91e04bcaf253d576483247a782c5e3111b66` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/testing/GOAL-0004-FREEZE.md exists | `False` | `False` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| oracle/0004/evidence/ exists | `False` | `False` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| oracle/0004/ exists | `False` | `False` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| oracle/protected/ exists | `False` | `False` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| runtime/ exists | `False` | `False` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| backend/src/Emitter.java exists | `False` | `False` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| docs/testing/GOAL-0001-FREEZE.md exists | `False` | `False` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| goal 0003 status | `active` | `active` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| goal 0003 completion_commit | `None` | `None` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| goal 0004 status | `blocked` | `blocked` | **AGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |
| inventory HEAD | `10681cb6c6b796b1531a99b9b74ce4b850857e57` | `9f9fac0f12ff05c0d03e7b908bdb640019c58058` | **DISAGREE** | clean-checkout (`git archive HEAD` contains this tracked file) |

---

## Notes for ratification

1. Update JSTG-V1.md and validate.py hashes to the recheck values, or
   freeze at `10681cb6` and say so. Do not keep the old hashes on
   `9f9fac0f`.
2. Live GHC (`yvg3dxx4…`, sha256 `4239868a…`) and live JDK (Temurin
   25.0.3+9, class version 69.0) still match the in-tree pins **on this
   machine**. They are not checkout-reachable.
3. `runtime-closure.json` still names `fwm0rr1n…`. That disagreement
   with `ORACLE_SHA256` / `yvg3dxx4…` **AGREES** with the inventory
   (still present). The two oracles still differ as binaries
   (`7152296f…` vs `4239868a…`) and still produce identical post-unarise
   STG for C1Prim/C5Unar (previous joint).
4. `N_REPEATS=30` is still in `Limits.java` and still ABSENT from
   `contract.json`.
5. ABSENT paths are still absent: `GOAL-0004-FREEZE.md`,
   `oracle/0004/`, `runtime/`, `Emitter.java`, `oracle/protected/`,
   `GOAL-0001-FREEZE.md`.
