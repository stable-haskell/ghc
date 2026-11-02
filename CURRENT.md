# CURRENT — agent/muse/scheduling-current-20261031 (2026-11-02)

## Phase 13 — Goal 0030 Step 9 Pure-Haskell fresh & changed-greeting source-to-JAR + Fable backlog polish + active goal ledger reconciliation

- `native-hs/classfile-writer/PureSourceToJar.hs` (new): `PureSourceToJarSpec`
  plus `compileSourceToJarPureBytes` / `compileSourceToJarPure`; verifies
  source/frontend/tools-dir, fresh `bracket` staging with unconditional
  cleanup, `PATH`-only child env (pinned tools dir first so the pinned
  `clang` wins, then caller shims), absolute-path frontend run inside
  `stageDir` as `cwd`
  (`--jstg-out stage -O1 -no-link -outputdir stage absSrcHs`, refusing
  `-`-leading source names), frontend-failure refusal, `Main.jstg.json`
  via strict `BS.readFile` plus strict UTF-8 validation then
  `parseJson >>= readAstDoc`, `helloPackagedEnvelope` under the carried
  hashes, and standalone assembly via `assembleExecutableJarBytes` /
  `assembleExecutableJar`.
  `ExecutableJarAssembler`/`EnvelopePackager`/`ClassFileWriter`/`JarWriter`
  stay free of `System.Process`; `Makefile` gains `-package process`.
- `ClassFileWriterCheck.hs`: new `testPureSourceToJar` (from
  `emitArithmetic`) compiles fresh `Main.hs` (`Hello JVM!`) twice
  (byte-identical), rewrites to `Hello Pure Haskell JVM!` (JAR changes,
  Criterion 3), pins missing-source/invalid-syntax refusals with staging
  cleanup, and writes `HelloFromSourcePure.jar` /
  `HelloChangedFromSourcePure.jar`; new overflowing-versioned-class
  negative. `NativeClassFileWriterJvmCheck.java` runs each new JAR
  isolated (`11B` / `24B` exact stdout, empty stderr, exit 0).
- Fable polish: `isVersionedClass` parses as `Integer` within the
  `Integer.parseInt` range (no wrap to `9`); `CafRegistry`
  documents the conflict-path transient-visibility note.
- Ledgers: Phase 11 closures appended to goals 0010 (`D-003`/`D-010`/`D-036`),
  0011 (`D-011`/`D-035`) and 0025 (`D-047`); goal 0030 completion record
  replaced plus Step 9 record; `goals/INDEX.md` 0030 status `active`.

Evidence (one job): `make native-classfile-writer-check-build`
`-Wall -Werror` clean; `make native-classfile-writer-check` exit 0 —
`ClassFileWriterCheck: focused checks passed`, both source-built legs
`ok` (`11B`/`24B`, empty stderr),
`JVM verify-and-execute passed (19735 checks)`.

## Phase 11 — DEFECTS.md 48/48 `[x]` complete

The final 7 items (`D-003`, `D-010`, `D-011`, `D-032`, `D-035`, `D-036`,
`D-047`) are closed with verification notes in `DEFECTS.md`; `grep`
shows 48 checked, 0 unchecked.

- `D-011`: cherry-picked the `Addr.java` hunks of `5f364c3e` onto the
  current tree (identical context) — STATIC `readCharOff` refuses on
  `token + offset` overflow, NATIVE `readInt8Off`/`writeInt8Off` route
  through checked `byteAddress` — restored `522fb459` byte-identically
  as `jvm/rts/test/ghcjvm/rts/AddrEffectiveOffsetCheck.java`, and added
  the `rts-addr-effective-offset-check` leaf to `Makefile`. `plus`
  wrapping is untouched. `make rts-addr-effective-offset-check`: 40
  checks, rc 0.
- `D-047`: thread-local link-stage registration in `CafRegistry`
  (`begin`/`commit`/`abortLinkStage`; `putIfAbsent`/`get` stage through
  the thread-local map with first-wins resident semantics; `register`/
  `lookup` entry points). `Linker.link`, `linkUnion`, `linkRoot` and
  `linkCafRoot` wrap `instance` + `fillCafs` in
  begin/commit/abort. New `SelfCheck.checkCafRegistryLinkStageIsolation`
  (10 checks). One adaptation: staged re-registration of a different
  object returns the first staged cell (mirroring `putIfAbsent`) instead
  of refusing, because the module constructor registers its thunk and
  `fillCafs` registers a fresh thunk for the same key as a matter of
  course. `SelfCheck` rc 0.
- `D-010`: the emitter is deliberately untouched
  (`tests/primops/s2b_golden.json` SHA256 pin intact). The multi-cap
  soundness is pinned on the RTS claim path instead: new
  `SelfCheck.checkNoDuplicateEagerBlackholeMultiCap` races 2
  capabilities (`Scheduler(2)` + deque-locked spark steal + shared
  sparked `Thunk`): spark claimed exactly once, body evaluates exactly
  once (`evalCount == 1`), thunk publishes. `SelfCheck` rc 0.
- `D-003`: the fix direction is already implemented in-branch
  (`613d0187d`, `9947c0ceb`, `227e27cd2`): the retry arm stores
  `() -> orElse(...)` directly with outcome propagation, and `orElse`
  re-arms on `RETRY`. `StmOrElseResumeCheck` 129 cases rc 0,
  `StmOrElseUpdateBoundaryCheck` 12/12 rc 0.
- `D-032` / `D-035`: closed as pinned target-defined behavior
  (`primops/target_defined.json` `D5-01`/`R8-05` and `R8-01..R8-03`,
  INV-TEST-001/003), no product change.
- `D-036`: closed as native-faithful target-defined behavior (the
  `INTERRUPTIBLE` fix direction stays NOT adopted per Goal 0008;
  `Thunk.interruptibility` stays `UNINTERRUPTIBLE`).
  `BlackholeInterruptCheck` re-run: 20/20 PASS, rc 0.

RTS evidence (all Temurin 25.0.3, this session): `SelfCheck` rc 0,
`StmOrElseResumeCheck` 129 cases rc 0, `make
rts-addr-effective-offset-check` 40 checks rc 0.

## Phase 12 — Goal 0030 Steps 7-8: `ExecutableJarAssembler.hs` + standalone `HelloStandalonePure.jar`

- `native-hs/classfile-writer/JarWriter.hs`: new raw-splice API
  (`ZipEntryRaw`, `writeJarRaw`, `writeJarWithManifestRaw`,
  `readZipEntriesRaw`). Existing `writeJar`/`crc32`/`encodeUtf8`
  unchanged.
- `native-hs/classfile-writer/ExecutableJarAssembler.hs` (new):
  pure-Haskell `JarAsm` + `AssembleExecutable` over pinned inputs
  (boot archive raw-spliced, user envelopes, RTS classes, `bcprov`,
  native, licenses). The emitted layout mirrors `JarAsm`
  (`entry.json`, `NATIVE/`, licenses prefix, `Main-Class:
  ghcjvm.rts.JarMain`); duplicate paths refuse (D-034 posture). No
  `Makefile` source-list change was needed (`NATIVE_CFW_SRCS` does not
  exist; GHC `--make` import-chasing compiles the new module).
- Envelope repair: `helloStaticKind` matched the wrong `AstExternal`
  field, hiding the arity-0 thunk external `FD.stdout` as a deferred
  `binding` static (link refused `not a static constructor`). One-line
  fix declares it a foreign `caf`; `True` still resolves through the
  boot `static_def`.
- Qualification: `make native-classfile-writer-check-build`
  `-Wall -Werror` clean; `make native-classfile-writer-check` PASS —
  `ClassFileWriterCheck: focused checks passed`, all prior legs green,
  `ok standalone pure executable jar runs Hello JVM! (11B, empty
  stderr)`, `JVM verify-and-execute passed (132 checks)`. Assembly runs
  under failing bare-name `python`/`python3`/`java`/`javac`/`jar`
  shims with an empty-invocation-log pin.

Adaptations vs the work order worth keeping: Part 2 follows the live
`JarMain`/`NativeAssets`/`Linker` contracts (`entry.json`,
`hs/...` naming, `NATIVE/` prefix) instead of the sketched
`boot-manifest.tsv`/`app-manifest.tsv`/`entry.properties`/`j_Main_M`
scheme, which the launcher would refuse; the check target is the
actual `native-classfile-writer-check`; duplicate assembly inputs
refuse rather than letting user envelopes win.

## Fable hardening on `207bfe121` (2026-11-02)

Senior-review MEDIUM 1/2 + LOW 1-7 applied in one slice (record in
`goals/0030-no-jdk-classfile-writer.md`): RUNTIME-scoped CAF staging
with commit-conflict rollback and `abortLinkStageIfActive` in the four
`Linker` catch blocks; `depRaws`/`checkClassPlacement` mirroring
`JarAsm`; `JarWriter` EOCD-comment, disk/ZIP64/extent, encryption-flag
and extras guards; `UNRUN` labels dropped. Evidence (one job each,
sequential): `SelfCheck` exit 0 (348 checks), `make
rts-addr-effective-offset-check` exit 0 (40 checks), `make
native-classfile-writer-check` exit 0 (Haskell `-Wall -Werror` clean,
JVM verify-and-execute passed).
