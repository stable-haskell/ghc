# CURRENT — agent/muse/scheduling-current-20261104 (2026-11-04)

## Unified Temurin normal and Phase 2 (2026-12-15)

- The last complete three-Mac run on `2ff6c0943` is in Cockpit via `f70bd3e0b`. The upstream totals were 7,335 expected passes, 762 unexpected failures, 10 framework failures and 3 unexpected passes. The Pixel ledger has no outcome for 754 of the 8,860 passing stock normal IDs at `4a4557d83`. Keep those open and separate from failures. Graal Pixel remains paused.
- Integrated Wave 299 follow-up `9a563c6f0` on `21e113f7f`. P03 adds response files, experimental stack annotations and UTC differences to the testsuite closure. Excluded Stats (`getRTSStatsEnabled`) and Environment.Blank (C `unsetenv` wrapper) after real archive refusals. Dropped P04 because the proposed representation evidence does not distinguish integer literals from static references and is incomplete for recursive calls and partial applications.
- The batch also handles allocator and object retention flags, reports missing size artifacts as measurement failures, and routes `debugBelch2` through the existing RTS implementation. Focused checks passed 23 adapter and closure tests and 7 sandboxed RTS tests. On darwin-5 the installed compiler passed 9 of 24 selected cases including T13896, T4442, UnliftedStablePtr and T2917a. Fourteen failed and ffi023 failed setup. T24265 now needs GHC.Settings.IO, ThreadDelay001 needs the Show UTCTime instance, and all four ann_frame programs reached execution but failed. Backpack bkp01, T13140 and T19244a failed on missing interfaces.
- The new `temurin-jar/normal` sweep is pinned to `9a563c6f0` on darwin-3, darwin-4 and darwin-5. Each shard has six threads and 3,591 of 10,773 registered tests. Before launch, darwin-4 passed arith001, T23002, T13896 and T4442. The local collector under `.build/pixel-temurin-normal-9a563c6f0/` records its heartbeat and log byte counts in `status.json`. It verifies receipts and stages the merge. Replaying the previous three reports reproduced all 8,860 stock ID classifications. Review `summary.txt`, `coverage.json` and `missing-stock.txt` before updating Cockpit. Do not count live progress as passes.
- Later master fixes are outside this sweep. `ebed1362a` restores Backpack typecheck interfaces by default. Installed bkp01 and T13140 emitted 7 and 11 interfaces respectively, T19244a reached its expected type error, and none emitted objects. Progress text still needs comparison with stock. The ann_frame decoder returned RET_SMALL (30) for ANN_FRAME (65). The local contract change awaits a decision. `b0dd50e08` repairs opt-in JVM inner timing across re-exec and exit. Pixel dry-run dispatch and epoch checks passed 48 tests after `316b81408`.
- Snapshot 68 at `839e2c15a` is recorded through `d710f0976`. Jobs 1939 and 1942 finished cold before timing out. Separate jobs 1944 and 1946 supplied complete warm runs. Target/native geometric means over 31 warm and 34 cold pairs were 23.26× and 38.93× for Temurin, 31.69× and 48.47× for Graal. Job 1943 yielded 79 of 118 byte-matching Temurin NoFib fast pairs at 31.51×, with 38 compile failures and one runtime failure. Receipts are under `.build/perf-839e2c15a/`. Pair evidence is recorded, but the renderer still marks snapshot-wide provenance as legacy.
- Cold startup profiles implicated Loader.check. Neither parallel verification experiment was consistent across both JVMs and both workloads. The second trial slowed Temurin Collatz by 12.4% over eight alternating pairs. Both experiments remain off master.

### NoFib fast, job-1943 on darwin-5

- The downloaded report at `.build/perf-839e2c15a/job-1943/839e2c15a-temurin-nofib.json` matches the remote SHA-256 `eabe34eee67019dd606f5dd7765dff159d6e885c62ecc1fdde635222fde1f27f`. Recovered the original compiler `bd4e0ef1f3bc` and boot JAR `b3433987c726` and checked both against its provenance.
- Of 118 native successes, 79 matched byte for byte. First diagnostics group the 38 compiler failures as follows. Fixing one diagnostic can expose others.

| Cases | First reported blocker | Programs |
| ---: | --- | --- |
| 10 | Missing Show workers | bspt, cacheprof, compress, fluid, hpg, linear, boyer2, circsim, fish, parser |
| 6 | Missing specialized splitAt | scs, pidigits, exact-reals, mate, para, primetest |
| 2 | Missing Lex.expect2 | anna, lambda |
| 8 | Missing base imports from Complex, Printf, Ratio or CPUTime | fft2, hartel/fft, mandel, binary-trees, n-body, spectral-norm, symalg, secretary |
| 6 | Missing transformers, bytestring or containers imports | eff/VSM, smallpt, fasta, k-nucleotide, dom-lt, last-piece |
| 4 | Higher-order FloatBits or DoubleBits | fem, gamteb, simple, sphere |
| 1 | Invalid static literal for int | hartel/sched |
| 1 | SamplerMonad.Unboxed instance error | ben-raytrace |

- The remaining program, `shootout/fannkuch-redux`, compiled. All three JVM forks failed at offset 10, length 1, on a 10-byte native segment. In upstream `Main.hs`, `unrank` allocates `n` bytes per Word8 array. The final permutation still calls `increment`. Its carry reaches `i = n - 1` and `pokeElemOff p (i + 1) first` writes outside the array. The trace does not identify a specific instruction. Per user decision, retain W294's refusal of padding writes. Keep the upstream source, failure and denominator unchanged.

## Pixel correctness after the cutover (2026-12-14)

- Temurin first. Keep all 8,860 passing IDs in the stock normal run at `4a4557d83` in the denominator. Skips and missing cases stay open. Graal parity follows Temurin conformance. See the December 15 update for Phase 2.
- `85d197944` fixes the staged recipe shim. It routed ordinary Haskell `-c` tests to the native companion, so the earlier 73 passes on this sample cannot establish JVM conformance. The production shim now executes the sandboxed compiler adapter for every test invocation.
- The corrected baseline on the same 96 IDs yielded 25 expected passes, 63 unexpected failures, eight IDs without a normal-way result and zero framework failures. For this sample sort stock-passing `dir:test` IDs by SHA-256 of UTF-8 `pixel-normal-stock-4a4557d83/<ID>` and take the first 96. The newline-terminated list hashes to `ac91a7e86b35716430589658dacac52821166216b01c1a4fc38517c7e04f9140`. Run `scripts/pixel.sh temurin-jar@<revision> normal` with `-- --threads 2` and one `--only <test>` per ID. An eight-thread run hit sustained swapping on the 32 GiB Mac and was stopped.
- A complete three-part Temurin rerun on darwin-5 at `3d6996392` (12, 42, 42 requested, one thread) reported 83 expected passes, five failures and eight absent normal-way IDs. Only **82 of 96** passes are supported. The array_dir package query exited 1. Upstream path_from_ghcPkg returned None and os.scandir(None) measured the working directory (813,537,477 bytes). Do not credit that measurement or the native host package database as a JVM result. No framework failures. The 422-module closure plus two vendored modules built without interface mismatches. The earlier interrupted run at `39b9281c5` has no complete JUnit result.
- Failures were T23034 (explicit C companion), ffi006 (Haskell adjustor), T23492 (missing GHC.Iface.Ext.Utils), tcrun044 and T19288 (tail-call result proof). The eight missing were T20214, T2182, T9405, RunMode, T10408, T19264, deepseq_so and hpc_report_003. They stay in the denominator.
- The installed Temurin rerun at `3553cdd57` completed all four batches (20, 26, 25, 25) of the same 96. JUnit and the upstream summaries agree on 88 expected passes, two failures and six absent, with zero framework failures. Exclude the invalid `array_dir` size measurement for 87 supported results, including one host-only HPC tool result. `981f04472` now refuses unrelated host and working-directory sizes. This was a sample, not a full sweep.
- `ffi006`, `T23034`, `tcrun044` and `T19288` passed through real application JARs. T2182 reached the driver but failed on a ghc-pkg query from test.mk. T23492 still needs the GHC library closure. RunMode, T10408, T20214, T9405, T19264 and deepseq_so had no normal-way result.
- `nix build --offline --no-write-lock-file --max-jobs 1 --cores 2 --no-link --print-out-paths .#pixel-c-companions` supplies only an explicitly declared C source and a matching foreign signature. The first pinned companion is T23034_c.c. No ambient process symbol lookup. Ordinary programs, shared GHC globals and registered Haskell callbacks use JVM code.
- The installed bound-callback checks passed with the combined 422+2 library closure and 207+Panic boot archive. The base boot archive alone lacks GHC.Internal.Conc.Bound. The direct bkpreex02 stdout matched pinned GHC and the entire upstream progress golden byte for byte. Both stderr files were empty.
- At `8b9f071e4` the installed shared CAF checks passed 3/3. The scheduler passed 17 focused checks for carrier ownership, target death and rethrow fuel. Recheck the later catch-mask change and unwrapped `Main --io` entry with the installed RTS. The next 28 normal requests at that revision built 422 library documents with zero interface mismatches and emitted the 424-module archive with zero refusals. The full command timed out after 3,600 seconds. The empty JUnit file supports no passes. Failures included Cmm inputs, `-xq300k`, primitive bounds flags and missing `GHC.Iface.Ext.Utils` bindings.
- `4b9e85b5a` is the next installed candidate for the direct IO, bounds, `--run`, CPP and compile-only checks. Later changes through `bb4d99c0b` add checked renaming and numeric flags and fix default `-O0` positioning and progress forwarding for Backpack typechecks. The invocation without an explicit optimization flag now survives both adapter stages. These changes still need live Pixel checks. `Text.Printf` needs the combined archive. `package10` also needs an actual `GHC.Types.Unique.FM` implementation.
- The installed `8b9f071e4` follow-up had 9 expected passes and four failures in 13 normal cases. T2182, T6054 and tc170 all picked up the same extraneous `ghc-pkg: cannot find package ghc-bignum` stderr. The fourth was the deliberate refusal to measure host files for array_dir. The split-oracle tool needs its own global database even when the adapter reports a nonempty libdir. `015da4a35` passed the seven focused package checks, including the real query. A separate writable-tree dry-run still expects a staged-top line absent before and after this change.
- `4b9e85b5a` linked and passed the stage-1 self-check. Next installed candidate `afd4b500b` also includes the checked zero-argument C prototype for the explicitly linked T22012_c.c, constructor charges, packaged allocation grace and stack settings across JVM re-exec, named main selection, and Backpack effective flag checks. Follow-up static review found the earlier CLI extension and re-exec defects resolved. Test both explicit C fixtures, the three package queries, four allocation-limit cases and all ten normal Backpack typechecks through the installed route. No claim of a live pass for these changes yet.
- The first `T23492` capture with module-local CPP reached 279 of 444 GHC library modules within the 600-second producer limit. Keep that result incomplete. The separate compiler-library capture branch is probing a smaller package root with exact visibility flags. Keep one heavy job, rerun the interrupted IDs against the verified stamped archive and reconcile T2182 with upstream JUnit.
- The next two Temurin samples at `8b9f071e4` cover 56 distinct normal IDs. JUnit has 38 expected passes, one unexpected pass (UnboxedTuples, interpreter requested), 16 failures and one absent ID (T22795a). Keep the interpreter and absent rows open. Do not add these counts to earlier samples.
- The installed `4b9e85b5a` passed 17 focused runtime checks. At `afd4b500b` all 16 installed Backpack typecheck checks passed. These counts are separate from Pixel. The direct JVM callback checks passed 14 cases including address reuse, aliases and release races. The explicit companion allowlist remains limited to T23034_c.c and T22012_c.c.
- ADR 0034 reports 70 exact JVM artifact expectations alongside unmodified upstream results. It grants no compiler, Haskell, RTS or CLI exceptions. Keep the raw stock denominator and report contract coverage separately. No interface or CAS exception has been declared.
- Link schema v3 was introduced in `def3d7d3a`. Check fresh installed compilation and stale reuse across lazy images, boot and closure JARs, metadata pruning, daemon and package store before promoting this batch. One integration owner serializes the installed builds. Muse authors are repairing the failed cache checks. Do not reuse v2 archives to qualify v3.
- The installed Temurin bounds run at `4b9e85b5a` reported 14 expected passes in 15 normal cases. `CheckBoundsOK` exited 4 with `REFUSED: readAddrOffAddr# unregistered pointer cell at 0`. Do not enable native pointers for this test. The other two local Pixel samples at `afd4b500b` and `eab30ca67` stopped at the 30 GiB disk preflight and produced no JUnit results.
- At `08d12a09b` the v3 compiler passed stage-1 self-check. A clean darwin-5 checkout installed that compiler (SHA-256 `73d8043cf29bb498f8642ad3d44a2ce15b5028950a04bf9a86284376161feb70`) and freshly produced 207+Panic boot JAR (`abee841a242a7080c4c9a4fb9ef49f5e7c74e483ee81f3c47c4b017bd9215af4`). Python shims were untouched during capture, emission and installation. The detached producer receipt survived installation byte for byte.
- Focused checks passed 119 archive, cache and harness cases, 38 Haskell and JVM cases, 16 callback cases and the strict native classfile build plus five daemon checks.
- The installed v3 Temurin sample at `08d12a09b` reported 17 expected passes, 11 failures and one framework failure for 29 requested normal IDs. It included the 423-module closure with zero interface mismatches. Both explicit C companion cases (`T23034`, `T22012`) passed with the hashed Nix library. The remaining issues include callbacks, weak references, GHC package coverage and progress diagnostics. No upstream goldens changed.
- The repeat of sample 02 stalled in the testsuite while processing binary JAR bytes as diagnostics for `T13727g`. It has no completed score. Implicit executable output still needs verification with the real main source, including roots whose filenames differ from their module names. Preserve binary pipes. The real final STG dump belongs to `-ddump-stg-final`, separately from MSTG dumps and serialized replay.
- The installed `d2b5433c4` run on darwin-5 passed 31 of 33 focused cases. All three inert-pointer checks passed, including upstream `CheckBoundsOK`, byte copies, and refusal of dereference. The two failing tests expected progress on stderr. The pinned oracle and installed compiler both used stdout. Recheck the corrected assertions and the subsequent inert-zero reboxing fix on the next installation. Six installed pruning and allocation checks passed separately.
- Temurin normal on `d2b5433c4` passed 23/24 including the 15 bounds cases and both C companions. The missing `GHC.findGlobalAnns` import in `annrun01` remains open. The installed daemon, pruning and artifact checks passed 19/19. These samples overlap.
- Candidate `f7772c250` passed the stage-1 build and self-checks, with compiler SHA-256 `cece30999287346ba776f0e9ff1b0139472df31cbbed1ca988af5b8a5ae37cb7`. The fresh boot JAR matched `abee841a242a7080c4c9a4fb9ef49f5e7c74e483ee81f3c47c4b017bd9215af4`. Nine direct JVM check programs passed, including the signed and unsigned 64-bit descriptors and the local-export child. The StablePtr synchronization probe passed three consecutive runs.
- The first installed checks passed 23/27 and 7/12. After correcting the replay entry points, installed prefix and combined archive fixtures through `eeeb10a5f`, all 17 STG and export checks passed against the same installation. This includes the exact pinned `T24124` dump, binary replay, `ffi016` on the JVM and invalid signature refusals.
- The `f7772c250` Temurin normal run passed 16/20. `T13727g` missed GHC-32850 and linked under the wrong name. `UnliftedWeakPtr` blocked waiting for its finalizer. `ffi008` lost the original exception context. `annrun01` needs the guest GHC API starting at `findGlobalAnns`. Another sample passed 20/28 with four failures and four missing IDs. The missing `layout007`, `T14815`, `DocsInHiFile0` and `different-db` were wrapped makefile skips. Count all four as open. These samples overlap earlier checks.
- `39166dda5` passed the stage-1 build and self-check with SHA-256 `0404c3db0ada82aecb7d57708aeb59c61c8c98ad3c801f289c587ca2b14a1202`. The fresh 207+Panic boot archive matched `f16ec27b0692788379337c5ddcefc1ee2a8e0f6a9bb46b8ee5c6798a19727de8`. The 423-module testsuite closure had zero interface mismatches. All 73 installed checks (33, 28, 12) passed, including canonical duplicate paths and the live weak-key control.
- On that candidate `scripts/pixel.sh temurin-jar@39166dda5 normal` selected 25 stock-passing IDs. 18 passed including `T13727g` and `UnliftedWeakPtr`. Four wrapped makefile cases still had no result. `annrun01`, `ffi008` and `T8431` failed. Serial `T8431` timed out at 15 seconds. A separate diagnostic run with the combined archive produced GHC-58481 in 17.284 seconds. Preserve the timeout. The later recipe gate `5de7704e4` passed 16 focused tests.
- Exception context candidate `b85448dae` includes the independent Python reference update `c4ce15e17` and installed Haskell pruner `01292b092`. Five reference tests, five Haskell root tests, four byte-level parity tests, 59 canonical fixtures and 12 Java-facing unit tests passed. Replay epoch 2 keeps the renderer and exception CAFs when user FFI is off.
- On `b85448dae` the fresh stage-1 build, boot archive and testsuite closure produced 23 expected passes in 28 Temurin normal cases. All 28 had results. Both `ffi008` (including the original call stack) and the pinned `layout007` make recipe passed. The failures were `T2469`, `T4442`, `T2917a`, `fptr02` and `T8431`. Keep the upstream time limit.
- The same build passed 24/25 installed exception checks. Only the secondary IOException during reporting differed from native GHC 9.14.1. `9f667aa98` implements that diagnostic and pins the native stderr in async183. All 11 renderer checks and 13 related tests passed locally. Repeat the installed checks on the next fresh build.
- Three further disjoint samples of the stock normal IDs on `b85448dae` yielded 194 passes, 11 failures and 19 absent results out of 224 requested. The three subsets were 73/84, 75/84 and 46/56. All three reported zero framework failures. Open areas include no-link progress, Backpack, home units and Cmm. The 4 GiB `fptr02` trace reached the 1,052,155-object mark limit before the 16,384-entry weak registry refused new entries.
- `736d50d00` accepts the inert C99 dialect flags on Haskell-only compilations. `e3154785e` leaves source validity to pinned GHC and keys the cache by raw bytes. `a65f9e2b3` encodes interface text as UTF-8. The fresh stage-1 build and 207-module boot plus Panic passed 12/12 selected Temurin normal tests including `T2469`, `haddockC011` and `ffi008`. The installed checks passed 30/31. The remaining fixture used a different executable basename from the oracle. After `5709a0f99`, all three async183 tests passed on that same installation, including the exact secondary failure diagnostic and silent ExitFailure.
- `de6c60a39` runs the original CorePrep count recipes with checked pipeline status. The Temurin normal selection passed 4/4 on the same verified compiler and runtime with a refreshed testsuite closure. These were `T13155`, `T5623`, `layout007` and `tc170`. The targeted reruns do not establish a whole-matrix count.
- The installed run on `1cd2bcfca` returned 17/21 normal passes and 42/43 installed checks. The latter failed on `T4442`. The later `e0ea1fcb0` runtime writes pointer bits, retains registered identity and rejects copied IDs on the pure path. Checked subtraction against null, shared no-link graphs, boot-input alias protection and double-colon compile recipes are integrated. The 13 JVM checks, six W277 tests and 12 source tests passed. The separate `Weak.addC` bytecode budget remains red at 390 B versus 325 B with an identical pre-fix class.
- On darwin-3/4/5 the unified stage-1 compiler built at `e0ea1fcb0` (SHA-256 `de64af90365d040e5c6876b68a6cd79fcb3dbc6e5769082a81e141ae2c467824`) produced matching boot archives from 207 modules plus Panic. All 17 focused installed checks passed across those hosts after specifying the fixture's `StablePtr Int` type. Temurin normal passed `T4442`, `T2917a`, `UnliftedStablePtr`, `CheckBoundsOK`, `Check07` and `T20030_test6`. The upstream `mod144` recipe now runs and fails on additional diagnostic location text. Keep it and the earlier `SafeLang12`, `overloadedrecfldsfail10` and `T8431` results open.
- The post-cutover Temurin normal sweep uses `/private/tmp/g37-normal-run.fLvCmh67` on darwin-3/4/5. The three pinned drivers independently registered the same 10,773 unique names. Pass all names explicitly to `scripts/pixel.sh temurin-jar@<revision> normal` with `-- --threads 2 --shard K/3`. Literal-only discovery misses 36 stock passes. Each shard selects 3,591 names including 2,929 / 2,959 / 2,972 of the 8,860 stock IDs respectively. Check `.build/pixel-temurin-normal-<short-revision>/status.json` locally. Only collect all three completed JUnits and summaries together. Review `runs.json`, `coverage.json` and `missing-stock.txt` before updating Cockpit. A launched run does not establish conformance.

## Goal 0037 production cutover on master (2026-12-13)

- Finish the unified compiler before the Temurin Pixel correctness sweep. Run Graal parity after Temurin reaches 100%. Defer performance work.
- The pinned 9.14 frontend captures source and re-enters serialized MSTG in process. Through `6c4265bc1`, direct and resumed JVM integer checks cover 64-bit boundaries. Two-module addition prints `42`. The bridge can return default values for unsupported operations, so passing its verifier does not establish runtime correctness.
- With external compiler shims blocked, `ghc --target=jvm --boot-archive -j2 -o boot.jar .build/demo-bootlib/docs/*.jstg.json` emitted all 207 modules. HotSpot verified 72,789 bridge classes. The RTS loader rejected every one. Keep the existing compiler until production code and link metadata cover whole modules and the real programs run.
- `7616e7745` includes unified source roots in bootstrap invalidation and removes process-name kills. All 80 focused bootstrap and preflight tests passed.
- Production `--boot-archive` and `--make -c` can emit entryless JVM libraries. Through `7927069a1`, 17 macOS tests verified production loading and execution, including selector oversaturation, nested cases, stateful arrays with byte allocation accounting, mutable variables, pointer identity, panic and absent-error faults, ABI preflight and wide constants. The prior independent link-table and loader comparison covered 13 data-only modules.
- Through `a4f7f6ee7`, real source tests cover boxed Int addition against linked boot dictionaries, signed and unsigned bit operations, blocking MVar transitions and catch/mask restoration. The five catch results matched native GHC (`41,99,2,0,2`). The boxed test supplies dependencies explicitly.
- The Linux-9 integration build of `exe:ghc` (pinned 9.14.1, production lowerer through `a06c7e65f`, including the precompiled-index changes under test) compiled all 207 pinned JSTG documents and vendored `GHC.Internal.Prim.Panic` together. The command used `ghc --target=jvm --rts-abi=production --boot-archive -j1 -o boot.jar .build/demo-bootlib/docs/*.jstg.json tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json` under a private Linux sandbox. SHA-256 `45ed3b84a938d3f46a6840774a7036dd6baf2282ff03629a12448db342522d99` matched on macOS. Temurin 25.0.3 `-Xverify:all` and `Loader.check` accepted all 208 classes. `Goal0037BootMethodRefs --self-test --boot-list=modules.txt boot.jar rts.jar bc.jar` checked all 208 class/manifest pairs against the 207 document stems plus Panic, resolved 415 distinct direct RTS references and passed 19 self-checks. No Java compiler subprocess is part of this emission path. The 207 inputs are pre-existing frontend captures.
- To rebuild with the caller's build lock and sandbox, use `GHC_JVM_EXE_GHC=/absolute/path/to/ghc scripts/production_boot_jar.sh --out /new/path/boot.jar` with JDK 25. The destination must be new. The script checks the inventory. Run the HotSpot and Loader verification separately. POSIX process fork reports ENOSYS on this JVM target.
- Through `af7e7239e`, live production tests cover recursive lexical joins, weak action delivery exactly once, timer delay and resumption, signed wide multiplication, STM retry, fork and shared-thunk contention. Native GHC agreed on the lexical join results. Targeted runtime checks passed 111 FD and 214 trace checks. The Darwin kevent binding now passes the count separately and checks each native span. The first broad Linux library run had 20 failures in 117 checks. Repaired cases passed focused reruns. Rerun the integrated suite after the next batch.
- The rebuilt production boot archive (SHA-256 `86d00d96d4e38814ab80123f9a885fcd9035b6d0b374de6e6c8ca6c41b27a677`) passed HotSpot verification and Loader checks for all 208 modules and 415 direct RTS references. The compact linker in `faca1fb04` removed the launch failure at 256 MiB. Real IO, Int64 boundaries and standalone `java -Xverify:all -Xmx256m --enable-native-access=ALL-UNNAMED -jar app.jar` now run. Direct and --make packaging share one verified snapshot of the boot, RTS, bcprov, native and license inputs.
- Through `e6c5196f4`, the production Suite, NoFib and upstream test adapters use the unified compiler. The macOS Cabal stage 1 compiled canonical Suite `fib` with seeds 42 and 43 and upstream NoFib `queens` with inputs 4 and 8. Sandboxed output matched pinned native GHC byte for byte. Upstream `arith001` through the adapter and wrapper matched its pinned stdout. These checks used explicit production assets. Full runner qualification remains open.
- Both STG exporters agreed on nine filepath modules. The live public/private separator regression and duplicate rejection passed. The clean testsuite capture retained 412 of 415 documents and withheld its stamp after three ghc-heap failures. The repaired recipe generated all 18 heap modules together with Cabal macros and the missing source dependencies. The resulting diagnostic set has 421 generated modules and two vendored modules. Rebuild the full set from scratch for the final stamp.
- The closure diagnostic set has 422 generated and two vendored documents, including GHC.Internal.Lexeme. It progressed from 385 to 420 emitted classes in the integration tree. Temurin 25 and Loader accepted all 420 and all 592 direct RTS references resolved. The remaining modules in that run used `forkOS_entry` or the unix exec family. The diagnostic checks classes individually using a per-module set of global names. It does not certify a linked or stamped archive.
- At `85b9991a4`, Linux-9 built the production boot jar from 207 pinned documents plus Panic. SHA-256 `f5dd152e13dd4e5f3b866cb80825436a6fced5a5ed064b00bc6fdf38d52889a8` matched on macOS. Temurin 25 with `-Xverify:all` and Loader accepted 208 classes. All 415 direct RTS references resolved, and the 19 verifier self-tests passed. The manifest now records `dead_end` for `GHC.Internal.Enum.$fEnumInt2`. The latest six focused Haskell checks passed on Linux-9, and six runtime checks including native SIGCHLD handling passed on both hosts.
- `1fc389aeb` prevents production jar lanes from delegating to the legacy Java worker. All 18 production routing tests passed. A 41-test comparison against `130985a2f` reproduced the same nine older failures and one error on both trees. `f422b5945` requires explicit native profile selection for guest POSIX operations even when the JVM permits native access.
- `5e4ab0700` selects the split Nix oracle's own package manager and passes its actual library database to Cabal. All three regression cases failed before the change. Five package-selection tests and the real macOS package preflight passed after it.
- The production candidate preserves the synchronous unsafe waitpid import. The original 424-document companion build exhausted 1,260 CPU seconds. Phase timing exposed repeated construction of the module global set. Sharing it within each immutable module context brought the reference build under the existing cap (323.4 CPU seconds on Linux-9). This is build evidence only.
- The shared frontend linked in a stock macOS 9.14.1 stage 1 and re-entered a captured module. Full closure capture uses the matching patched 9.14 compiler and library. The existing upstream patch budget is exceeded on master and the integration tree by the same amounts (28 files, 51 hunks, 415 added and 153 removed). Keep those limits intact.
- The pinned patched 9.14 macOS compiler captured 207 modules plus Panic twice with matching bytes. Against the older JSTG 2.2 documents, all interfaces agreed. The 2.3 producer also materialized 212 imported literal constants. Linux-9 compiled the fresh boot and all 422 generated plus two vendored closure documents. Temurin 25 verified all 632 classes in the merged jar (`eebf35acc7ecd0103181dffe910d95ce4b8b98767bb6f2bb5bb7629bc0e93404`), including Loader checks and 728 RTS references. The Linux compiler used for this run was a development build, not a clean self-host.
- `3d175fd38` binds the generated documents to a SHA-256 list on capture and packaging. `6b983608c` prevents staging an obsolete signal library missing `posi_install_with_nocldstop`. The installed pinned compiler built and ran single-file and --make applications outside the checkout with the freshly built library. Tampered assets were refused.
- Through `4171519e6`, the real 632 classes passed Temurin verification and Loader admission. The independent guest member scan checked 264,802 references. The fresh pinned producer emitted all 422 non-vendored closure documents, with zero interface disagreements. A warm repeat launched no processes and rewrote no outputs. `208f2c684` checks the STM primitive wrappers in GHC.Internal.Conc.Sync and the process wrappers in their defining modules.
- On macOS, the refreshed library passed 11 installed, entry-point and jar tests. Upstream arith001 ran via the installed adapter and wrapper with exact stdout. This covers one example outside the full Pixel runner. `da47a4331` preserves 346 fixtures under tests/fixtures/ghcjvm/compiler, with identical Git tree IDs.
- `4171519e6` passed clean Cabal/Make stage 1 → stage 2 on macOS and Linux-9 without a Java compiler source tree. Each host reproduced its own ghc and ghcd bytes. The ghc SHA-256 prefixes were `c539c2461d9f` on macOS and `86967f8f7cdb` on Linux. Both stages link the pinned GHC library. The Linux checkout had no .git, so stage2/provenance.txt reports unknown source HEAD. The clean-fresh driver recorded the full revision, and an independent comparison matched all 3,779 tracked files under its required stage paths on both hosts (sorted SHA-256 list digest `8cca63d63a546454f64645db69b75ec5149c9517efca93a83ceaea9fdd19dd92`).
- The installed compiler and Suite runner built fib from the canonical sources. Its output matched native for seeds 42 and 43. NoFib queens matched native for arguments 4 and 8 (2 and 92). Installed merged-archive validation passed and rejected absent or overlapping inputs. Through `8c40c1986`, 56 inventory, preflight and driver checks passed, along with 19 installation and prefix checks.
- At `4171519e6`, clean Hadrian-free Cabal stage 1 and stage 2 builds used the patched, pinned 9.14 library without a Java compiler tree. Within each host both stages reproduced the same `ghc` and `ghcd` bytes. The macOS ghc SHA-256 was `c539c2461d9f8011d7e1878f9f788f88b46d81fd240d71bd755c1e7056fef6a2`. Linux-9 produced `86967f8f7cdb1441c00ea324c5dd4c67a4c171b57c91912c50dcc72e803968d8`. The Linux copy lacked Git metadata. Independent SHA-256 manifests matched across 3,779 input files.
- On darwin-5 the unified Temurin route through `scripts/pixel.sh` at `61e59b2c6` passed upstream `arith001(normal)`. All 422 captured dependencies and two vendored modules compiled. The combined library passed Temurin verification, Loader checks for 632 classes, 265,321 member references and 31 refusal checks. This is one Pixel case. Native and production checks also matched on Suite fib and NoFib queens with varied inputs.
- Through `4cb923876`, the installed compiler passed six literate-source and executable-pipe checks. For a single module, reading binary MSTG from disk or stdin produced the same runnable JAR bytes as direct compilation. Three cold-install checks passed separately, including tampered assets.

- `e90ffcd44` fixes unlifted case bindings and single-entry tail returns. The Darwin development build emitted the 207 production modules plus Panic (SHA-256 `f31c65e58279071939a1e97c4c862b3d8113ad58ec5acbd3b57f444cca206544`). All 208 classes passed HotSpot and Loader checks. The independent member scan resolved 86,395 references. Eleven focused tests covered signed 64-bit boundaries, malformed inputs, shared strings, lazy IO and mutable state.
- `4125498f4` removes the split Java compiler tree from Git. Independent RTS clients and fixtures live under `jvm/rts/test`. `901b3091f` uses the unified compiler for repository setup, conformance, and remote Pixel staging. Use the retained boot capture described in USAGE.md. The new boot and testsuite paths passed 27 build, 16 bootstrap and 81 closure checks. The final bootstrap and ingestion tests passed 113/113, plus 16/16 focused tests.
- **Goal 0037 production cutover complete** under the 2026-12-12 Cabal/Make decision in AGENTS.md. `4125498f4` built from clean checkouts with the pinned GHC 9.14.1 library. Linux-9 reproduced both executables byte for byte. Its copy had no Git metadata, so the source check compared all 3,780 files by SHA-256. macOS resumed both stages after time limits, retaining their original build directories. Stage 2 used the stage 1 compiler. The two macOS ghc binaries match (SHA-256 `8725d17775efb0aed68c6bed729e209594cd5e69193f05527fa7fc31346265d7`). The development ghcd executables have different local symbol names, UUIDs and signature sizes. All 14 Mach-O sections and 379,681 external symbols match. Only ghc is installed, with a compatibility symlink. Installed probes reached all five backend selectors and daemon, LSP, DAP and MCP handlers.
- `901b3091f` uses those unchanged compiler inputs. Stage 2 regenerated the same 207+Panic boot archive without calling any Python shim during capture, emission or installation. Twenty installed tests passed, including executable IR round trips, tampered-asset refusal, and isolated compilation with poisoned PATH. Suite fib (seeds 42 and 43) and NoFib queens (4 and 8) matched native bytes. No timings claimed. Temurin 25 Pixel normal passed arith001–003, cgrun003 and cgrun007 via the installed driver. 422 interface-checked dependencies plus two vendored modules and 208 boot classes passed HotSpot and Loader checks, with zero failures across 265,264 member references. The upstream Python harness remains a test dependency. Continue with the stock-passing Pixel matrix, then Graal parity.
- The last stored `stock:normal` run `4a4557d83` has 8,860 passing test IDs. Against those IDs the earlier Temurin `d0ef3d9b5` matched 7,285, with 717 failures, 853 missing, three unexpected passes and two blocked. These are pre-cutover comparisons only. Count absent tests and keep all stock-passing IDs in the denominator on the unified path.

## WT-6 native Haskell codegen parity — fallthrough-goto elision, same_frame tables, zero-capture Thunk sharing (`perf/haskell-codegen-parity`, 2026-11-09)

- **Writer** (`native-hs/classfile-writer/ClassFileWriter.hs`): `emitMethodCode` elides `goto`-to-next (3 bytes/site; pure op-stream function, validation still runs on unelided methods) and `encodeFrames` emits one-byte `same_frame` for repeated locals with empty stack and `0..63` delta (first frames stay `full_frame`; deterministic).
- **Lowering** (`native-hs/plan-model/ModuleLexicalThunkMethods.hs` `thunkAllocation`): zero-capture thunks use `Thunk(Info)`, sharing the RTS canonical `EMPTY_WORDS`/`EMPTY_REFS` instead of `captureWords`/`captureRefs` plus fresh empty arrays. T7689: 47 strict + 89 captured (was 136 captured-array); Con direct-shape selection and closed-let/lazy-list-take strict inits already at parity.
- **Carrier** (`native-hs/plan-model/FinishedMethod.hs` lexical gate): admits the exact strict window (private zero-capture `Thunk` scope row after the current row); dangling/non-private/captured-geometry/undeclared targets still refuse. Captured-thunk and ordinary lanes untouched.
- **Checks:** `ClassFileWriterCheck` gains `checkGotoElision`/`checkSameFrame` (exact bytes, table lengths, decoded shapes) plus `RichSample.b14` shipping the elided worker; JVM leg runs under `-Xverify:all`; lexical check gains `strictThunkControls` plus updated 90/90/89/47 pins.
- **Evidence:** `native-classfile-writer-check-build` clean (`-Wall -Werror`), `runChecks` green, focused manual JVM leg green (`ClassFile.verify` + `-Xverify:all` load/execute incl. `run(14)`).
- **Blockers (pre-existing, reported):** `native-classfile-writer-check` standalone/JVM-harness legs need setup-only `.build/boot-archive/boot-archive.jar`, absent in this worktree; lexical-lane stale synthetics repaired in the continuation below (lane still self-declared source-only/uncompiled upstream).

## WT-6 continued — Thunk factories, sat ofFunction, lexical gate (2026-11-09, later)

- **Thunk factories** (`thunkAllocation`): `(0,1)`→`ofRef1` (refs staged via scratch), `(1,0)`→`ofWord1` (singleton word loads), `(1,1)`→`ofWord1Ref1` (staged ref + singleton word); all share the empty lane with zero env arrays and zero clones. T7689: 4/8/36 factory + 47 strict + 41 captured-array = 136 thunks. Carrier: `admittedStatics`/`allowedCall` + exact window matchers with target provenance; array-slot discipline exempts exactly the verified staging positions.
- **Sat** (`satCaptureOps`): fully-empty sats share the canonical empty env via admitted `Pap.ofFunction` (no arrays, no Pap alloc, no clones); capturing sats unchanged. `SchedSatCheck` + EntrySeq/Bypass/Forward pins updated; EntrySeq (non-empty site) untouched and green.
- **Con:** parity by shape selection, no code change (exactly one mixed-lane `ConN`, all else direct shapes — pinned).
- **Lexical gate:** `MethodsCheck` green (repaired stale capmap/mutual/branch synthetics with in-file-justified expectations; new strict/factory controls + updated pins); `RouteCheck` green (exit 0) but ~152s wall over 10 full assemblies exceeds the fixed 60s per-binary budget on this loaded host — correctness proven, timeout reported, not bumped; envelope step green.
- **Evidence:** lexical/sat/entryseq checks green; classfile build + `runChecks` re-greened on final sources; manual JVM leg re-greened on fresh emit.

## Phase 33 — 167-module closure, DEFAULT-only alg fix, T3731 source fix, prune refinement, Stage-2 parity, 844/37 campaign (2026-11-05)

- **Testsuite closure 70 -> 167 modules** (`scripts/build_testsuite_closure.py`, `tests/test_build_testsuite_closure.py` 10/10 green): `CLOSURE_SPECS` now emits 167 `.jstg.json` documents across `ghc-internal` (16), `base` (41), `deepseq`, `array` (12), `ghc-experimental`, `ghc-boot` (2, new in-tree batch unit), `containers` (9), `bytestring` (30), `binary` (9), `text` (37), `transformers` (3), `mtl` (5) — fixed-output out-of-tree Nix-store sources, `src/` subdir layout (`containers`/`binary`/`text`), per-unit extra frontend flags (`bytestring` default extensions, `text` nondecreasing indentation); `check_closure_agrees()` reports `0` interface mismatches (new `oot_src_subdir_resolution` layout test pins the contract without touching the frontend or store).
- **DEFAULT-only `alg` case `checkcast Con` skip** (`jvm/compiler/src/ghcjvm/compiler/Codegen.java`, fixing `T5913` and `T7126`): the `alg` emitter now guards the `Con` tag dispatch with `if (!alts.isEmpty())` — a DEFAULT-only case dispatches nothing since the scrutinee is WHNF-but-not-`Con` (single-method dictionary as bare function `Pap`). Mirrored in `native-hs/plan-model/ModuleRefCaseLower.hs` (`entryKind` exported; non-two-data-alt `AlgAlt` emits no dispatch) with a pointer comment in `ModuleAlgebraicCaseMethods.hs`; `CaseAlternativeAdmissionCheck` gains `defaultOnlyAlgSkipsConCheckcast` (83/83 green, zero `Con` checkcasts in emitted bytecode); `ClassFileWriterCheck.checkAlgDefaultOnlySkipsConCheckcast` runs production `lowerRefCaseMethods` (`consumeD` DEFAULT-only carries none, `consumeC` two-data-alt control carries it).
- **T3731 duplicate command-line warning at the source** (`frontend/app/Main.hs`): the preliminary `--discover-sources`/`depanal` probe now runs under `withSilencedDiagnostics` (`bracket_` push/pop log hook), so `G.load` re-runs dependency analysis and emits warnings exactly once. General stderr dedupe removed: `clean_frontend_stderr` (`scripts/ghc_testsuite_hc_wrapper.py`) and `cleanFrontendStderr` (`StockTestsuiteHc.hs`) strip only the internal hook line, preserving legitimate repeats (`T22743` doubled `GHC-52083` byte-for-byte); `-fhpc` refusal comments added to `PureCompilerMain`/`SelfHostedCompilerMain`, `-package exceptions` to `nix/ghc-jvm-frontend.nix` (`Control.Monad.Catch`); `tests/test_hc_wrapper_normalization.py` 4/4 green.
- **`.link.json` constructor-table pruning** (`jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java`, new `UpstreamPruneCheck.java` 16/16 green): `conModulesOf` collects constructor modules from `constructors`/`statics`/`static_defs`; `referencedConModules`/`flushConModules`/`neededConModules` keep a fully pruned manifest's constructor table only when a surviving program names it (`dropUnlessConNeeded`, `hasKeptBindingsOrDefs`, `collectTestConModules`), and empty manifests now also drop `clabels`/`exports`/`closures` — per-test `.link.json` manifests fall from ~350 to ~111 entries so the `Linker` no longer registers dead constructor tables at cold startup.
- **Native compiler & Stage-2 bootstrap parity:** new `native-hs/jstg-ast/Jstg/SrcLocRewrite.hs` (`normalizeNixStoreLibraryPath`, `rewriteSrcLocFileArgs`) wired into `ModuleEnvelope.produceEnvelope`/`produceEnvelopeNative`/`produceHelperEnvelope` and `EnvelopePackager.helloPackagedEnvelope` (hence all `PureSourceToJar` paths emit identical relative `libraries/...` bytes); `Makefile` check builds gain `-package containers`; `SelfHostedBootstrapDriver` closure is 19 modules (`+Jstg.SrcLocRewrite`, `test_self_hosted_jvm_ghc` manifests updated); `ClassFileWriterCheck` gains `checkSrcLocNormalize` + end-to-end `checkGeneralEnvelopeSrcLocParity` plus `checkStockHcFhpcRefused`/`checkStockHcStderrPassthrough`; `tests/foundation/test_self_hosted_jvm_ghc.py` 3/3 green.
- **Updated 34-suite campaign** (`docs/reports/GHC-STOCK-RUNTESTS.md`, `docs/reports/ghc-stock-runtests.json`, run Thu Nov 5 12:54:27 2026): `844` expected passes + `5` unexpected passes = `849` total passes, `37` unexpected failures, `0` framework failures / `0` framework warnings, `5` expected failures, `2` fragile, `458` harness-skipped, `0` missing libraries. Senior review verdict (reported): `APPROVED` from `codex exec -m gpt-6-astra`, `0` remaining blocking findings (no in-repo artifact).
- **DEFECTS.md:** new `JVM backend review (2026-11-05)` section (tree at `5faee9ee1`) files open defects `D-069`–`D-113` (45 rows, each with finder + fresh-context verifier subagent IDs); `D-001`–`D-068` unchanged. Committed separately from the batch commits below.

## Phase 32 — Senior-review items P1 #1, P1 #2, P2 #3, P2 #4 resolved & re-verified (2026-11-05)

- **P1 #2 (`-fhpc` refusal):** suppression removed from `scripts/ghc_testsuite_hc_wrapper.py`, `StockTestsuiteHc.hs`, `PureCompilerMain.hs`, `SelfHostedCompilerMain.hs`; `-fhpc` forwards to `ghc-jvm-frontend`, which refuses loudly (exit 2). `typecheck/should_run T19667` records `unexpected_failure` as the explicit per-ADR-0010 divergence.
- **P1 #1 (T3731 duplicate warning):** fixed at source in `frontend/app/Main.hs` — probe `depanal` now runs under silenced diagnostics, `G.load` re-emits once. General stderr dedupe removed from wrapper + `StockTestsuiteHc`; `T22743` doubled errors byte-preserved. `T3731`/`T5913`/`T7126` pass; campaign moved `T3731` `unexpected_failure -> expected_pass`.
- **P2 #3 (SrcLoc rewrite in general path):** new `Jstg.SrcLocRewrite` wired into `ModuleEnvelope.produceEnvelope`/`produceEnvelopeNative`/`produceHelperEnvelope` plus end-to-end `checkGeneralEnvelopeSrcLocParity`. Stage-2 closure is now 19 modules (`SelfHostedBootstrapDriver` + `test_self_hosted_jvm_ghc` manifests updated); hex helpers reworked to proven base calls only (`digitToInt`/`div`/`mod` have no self-hosted link) after a `REFUSED ... $wdigitToInt` bootstrap failure.
- **P2 #4 (production lowering test):** `checkAlgDefaultOnlySkipsConCheckcast` now lowers synthetic `consumeD` (DEFAULT-only, no `FCheckCast Con`) and `consumeC` (two data alts, `Con` checkcast present) through production `lowerRefCaseMethods`; `entryKind` exported from `ModuleRefCaseLower`.
- **Evidence:** `make native-classfile-writer-check-build` clean (`-Wall -Werror`), `make native-classfile-writer-check` green incl. JVM verify-and-execute (19827 checks); stage-2 `ghc-on-jvm.jar` rebuilt deterministically (`2ddd4ef88e84fe119ca6880ba76735d6755aa348aa20111144dab06e31be32d1`, MODULES 19 REFUSED 0), `test_self_hosted_jvm_ghc` 3/3 OK; campaign `844` expected passes / `37` unexpected failures / `5` unexpected passes, `--check` ok (`T3731` fixed; 3 timeout flakes `CarryOverflow`/`T8726`/`T23071` pass serially).

## Phase 31 — 34-Suite Stock Campaign, Closure Builder & D-049–D-068 Closure

- **Expanded 34-suite upstream stock `runtests.py --threads=8` campaign** (`docs/reports/GHC-STOCK-RUNTESTS.md`, `docs/reports/ghc-stock-runtests.json`, run started Thu Nov 5 01:50:10 2026 per `summary.txt`):
  - Expanded from 10 suites (`670` declarations) to the 34 suites in `SUITES` of `scripts/run_stock_ghc_testsuite.py` (`1,174` declarations, `1,181` total tests / `1,351` cases): `array/should_run`, `arityanal/should_run`, `arrows/should_run`, `callarity/should_run`, `codeGen/should_run`, `codeGen/should_compile`, `codeGen/should_fail`, `concurrent/should_run`, `cpranal/should_run`, `dependent/should_run`, `deSugar/should_run`, `deriving/should_run`, `dmdanal/should_run`, `ffi/should_run`, `indexed-types/should_run`, `linear/should_run`, `mdo/should_run`, `numeric/should_run`, `numeric/should_compile`, `overloadedlists/should_run`, `overloadedrecflds/should_run`, `overloadedstrings/should_run`, `parser/should_run`, `partial-sigs/should_run`, `patsyn/should_run`, `primops/should_run`, `primops/should_compile`, `qualifieddo/should_run`, `simd/should_run`, `simplCore/should_run`, `simplStg/should_run`, `type-data/should_run`, `typecheck/should_run`, `unlifted-datatypes/should_run`.
  - Campaign totals: `827` expected passes + `5` unexpected passes (`832` total passes), `54` unexpected failures, `0` framework failures / `0` framework warnings / `0` unexpected stat failures, `5` expected failures, `2` fragile, `458` harness-skipped (ways/conditions/foreign builds), `0` missing libraries. Expected passes grew `475 -> 827` (`+352`) on the 24 added suites; the 54 failures are the expanded-scope remainder (listed per-suite under `## Failure / skip breakdown` in the report).
- **Testsuite closure builder** (`scripts/build_testsuite_closure.py`, `tests/test_build_testsuite_closure.py` 9/9 green): all 70 `.build/testsuite-closure/*.jstg.json` closure documents rebuilt at `-O1` against matching interfaces; read-only `check_closure_agrees()` reports `0` mismatches (stale documents are rebuilt, never hash-edited).
- **DEFECTS.md DRY/YAGNI/CLEAN audit fully closed:** `68` closed `[x]`, `0` open `[ ]` — all 19 open defects `D-049`–`D-054`, `D-056`–`D-068` resolved and verified (dead `Driver`/`Pruner`/`Request`/`Resources`/`Validator` types removed per `D-060`, `install-demo` installs the Java launcher per `D-063`, pure-JAR file-writing wrappers removed per `D-068`, `ghcd_tcp_request` monotonic deadline per `D-067`), including new `SrcLocFileSharingCheck` (compiler) and `ErrnoCaptureCheck` (RTS, `Linker.Option.captureCallState("errno")`) wired into `CompilerAbiCheck` / RTS checks.
- **Senior review verdict (reported):** `APPROVED` from `codex exec -m gpt-6-astra`, `0` remaining blocking findings (no in-repo artifact; recorded here as reported).

## Phase 30 — Unified Native `$HC` Toolchain, FFI Adjustors & Exports, and Stock Testsuite Burndown (`475` Passes / `45` Failures)

- **Phase 1 (Ledger & Reproducible Boot Closure):**
  - Added reproducible `scripts/build_testsuite_closure.py` to compile the 20 extra `base` / `ghc-internal` modules (`Data.Fixed`, `Data.Complex`, `Control.Monad.ST`, `Data.STRef`, `System.Timeout`, `System.Console.GetOpt`, etc.) into `.build/testsuite-extra-closure/closure-extra.jar`, and updated `StockTestsuiteLauncher.java` to auto-extract embedded `native/<platform>/lib*` resources (`libposixsignal.dylib`/`.so`, `libgmp.dylib`/`.so`) so standalone CLI-built JARs run without external wrapper scripts.
- **Phase 2 (Unified Native Haskell Toolchain & Zero-Python `$HC`):**
  - Replaced Python `$HC` wrapper orchestration with native Haskell `StockTestsuiteHc.hs` (`ghc-jvm-testsuite-hc`), unifying `jvm-unknown-java25-ghc` (`PureCompilerMain.hs` / `PureSourceToJar.hs` / `ExecutableJarAssembler.hs`) and the testsuite driver with `--prune` BFS reachability pruning, companion `.c` compilation, and POSIX shell executable stubs (`INV-COMP-006`).
- **Phase 3 (ByteArray, Linker, & Scheduler Hot-Path Optimization):**
  - Vectorized `ByteArray.compare` via `MemorySegment.mismatch`, added fast-path word loops in `ByteArray.copy` / `setRange`, eliminated per-call `Boolean.getBoolean("ghcjvm.checkPrimBounds")` overhead in `ByteArrayOps`, optimized `Json.renderTo` / `Linker` key lookup and slot pruning in `UpstreamTestsuiteBatchDriver.pruneSlots`, and unthrottled `timers.fireDue()` in `Scheduler.stepCapability`.
- **Phase 4 (FFI `wrapper` Adjustors & `foreign export ccall`):**
  - Implemented `foreign import ccall "wrapper"` dynamic FFM upcall stub allocation (`MallocOps.createAdjustor`), `freeHaskellFunPtr` (`MallocOps.freeAdjustor`), and `foreign export ccall` C wrapper generation (`PureSourceToJar.hs` / `UpstreamTestsuiteBatchDriver.java` / `Admission.java` / `Codegen.java` / `Lowering.hs`), plus `hs_init` / `hs_exit` / `hs_set_argv` / `hs_perform_gc` / `hs_free_fun_ptr` RTS C shims.
- **Multi-Subagent DRY, YAGNI, and CLEAN Review (`DEFECTS.md`):**
  - Executed a multi-subagent concurrent `grok` CLI review across `jvm/compiler`, `jvm/rts`, `native-hs`, and `scripts`, filing 20 double-verified, source-located defects (`D-049` through `D-068`) in `DEFECTS.md`.
- **Full 10-Suite Upstream Stock `runtests.py --threads=8` Campaign:**
  - **Expected passes:** `274 -> 390 -> 448 -> 475` (**`+201` passes**, including `ffi005`..`ffi020`, `fed001`, `T4038`, `T4221`, `T1679`, `T24314`, `T2469`, `T2594`, `T493`, `cgrun058`, `cgrun066`, `conc004`, `conc021`, `conc039`, `conc040`, `conc065`, `throwto002`, `throwto003`)
  - **Unexpected failures:** `244 -> 130 -> 72 -> 45` (**`-199` failures / `-81.6%`**, `codeGen/should_fail` 14/14 100%, `primops/should_compile` 11/11 100%, `numeric/should_compile` 18/18 100%, `primops/should_run` 51/52 98.1%, `concurrent/should_run` 79/82 96.3%, `numeric/should_run` 61/66 92.4%, `codeGen/should_run` 147/163 90.2%, `ffi/should_run` 52/64 81.3%)
  - **Framework failures:** `0`

## Phase 29 — Goals 0032, 0033, 0034 Complete + Goal 0035 Slices 1, 2 & 3 Stock Testsuite Burn-Down

- **Goal 0032 (In-Memory & Round-Trip JSTG Pipeline, `6d40af1a1`):**
  - Added H1/H3 in-memory AST handoff (`compileAstDocToJarPureBytes` / `compileAstDocToJarPure`) and `PreloadedBootCache` (`loadPreloadedBootCache` / `assembleExecutableJarWithCache`) in `native-hs/classfile-writer/PureSourceToJar.hs` and `ExecutableJarAssembler.hs`.
  - Added `-ddump-jstg`, `-ddump-to-file`, `--jstg-out -`, and first-class `.jstg` / `.jstg.json` / `-` (stdin) input support in `bin/jvm-unknown-java25-ghc` and `native-hs/classfile-writer/PureCompilerMain.hs`.
  - Verified byte-for-byte deterministic equivalence across direct `.hs`, piped `--jstg-out - | jvm-unknown-java25-ghc -`, and `.jstg` file round-trips (`tests/foundation/test_jstg_roundtrip.py`, `ClassFileWriterCheck`).
- **Goal 0033 (Self-Hosted Stage 2 JVM GHC Bootstrap, `585ec1ce6`):**
  - Implemented `native-hs/self-hosted-shims/` (`Data.ByteString`, `Data.Text`, `System.Process`, `System.Environment`), `native-hs/self-hosted/SelfHostedCompilerMain.hs`, and `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java`.
  - Compiled all 18 Haskell compiler modules (`AstModel`, `JsonReader`, `Admission`, `Lowering`, `Codegen`, `ClassFileWriter`, `JarWriter`, `EnvelopePackager`, `ExecutableJarAssembler`, `PureSourceToJar`, `SelfHostedCompilerMain`, etc.) to JVM bytecode (`hs/main/**.class`) with **0 refused bindings** into `.build/deliverables/ghc-on-jvm.jar` (`5ee5d9266473f35b2f5bffe0793bc05716e4fc6059e3473395a07ee6cfaac5e0`).
  - Verified Stage 1 (`native-classfile-writer`) and Stage 2 (`java -jar ghc-on-jvm.jar`) produce **byte-for-byte identical** `Stage1.jar` & `Stage2.jar` (`506a912fd747bd2b85c99e4848a73f61cef01c022e8e2b330c921090b240aab7`) and `Stage1Pruned.jar` & `Stage2Pruned.jar` (`ffa553b2b95ce80f1169e1e159a1ecee35a1814f80e64ce88228ab572184b4c8`) under failing `python`/`python3` PATH shims (`tests/foundation/test_self_hosted_jvm_ghc.py`: 3/3 OK).
- **Goal 0034 (Persistent Compiler Daemon `ghcd` & Zero-Python Stage B, `6d40af1a1`):**
  - Implemented persistent `ghcd` daemon with warm boot-cache / JVM reuse and bounded `--jobs N` worker semaphore (`bin/ghcd`, `scripts/ghcd_protocol.py`, `tests/foundation/test_ghcd_daemon.py`: 5/5 OK).
  - Implemented Stage B native Haskell/C daemon (`native-hs/classfile-writer/PureCompilerDaemon.hs`, `native-hs/classfile-writer/ghcd_posix_ipc.c`, `PureCompilerMain.hs` `--daemon` / `--ping-daemon` / `--stop-daemon` / `--daemon-status`) with zero Python runtime dependency (`INV-COMP-006`), verified under `clang -std=c11 -Werror=vla -pedantic -Wall -Wextra -Werror` and failing `python`/`python3` PATH shims.
- **Goal 0035 Slices 1, 2 & 3 (Stock GHC Testsuite Failure Burn-Down, `9dd026d0e`, `2b0ee1bb9`, `d8cac6fbd`):**
  - Slice 1: Lowered `check_dynamic_int64_array` / `check_static_int64_array` bounds traps (`Codegen.java`, `Lowering.hs`), updated launcher/harness compatibility (`:Main.main`, `stderr` forwarding, `+RTS -t --machine-readable`, `wordsize='64'`), and repaired `conc067` `MVar` async-unwind resume (`MVar.hasGeneratedReturnFrame` recognizes `hs.*` frames).
  - Slice 2: Added `include/HsFFI.h`, companion `.c` compilation to `libuser_cbits.<ext>`, opt-in `--allow-user-c-ffi` downcalls/labels (`Admission.java`, `Codegen.java`), and fixed `fptr02` 1M-iteration `ForeignPtr` weak-trace budget exhaustion (`WeakTrace.java` `clabels` metadata recognition + skipping settled `hs.main.*` CAF `Pap` spines).
  - Slice 3: Added BFS module reachability pruning and $O(1)$ `Linker.firstVisit` static indexing (`UpstreamTestsuiteBatchDriver.java`, `Linker.java`, cutting full campaign runtime from `13m 12s` to `5m 10s`), synchronous self-`throwTo` and `CatchFrame` mask restoration (`Scheduler.java`, `CatchFrame.java`, `Fiber.java`), blackhole cycle detection (`Thunk.java`, `Scheduler.java`), general FFM dynamic downcall/upcall dispatch and `CApiFFI` fixed-arity wrapper handling (`MallocOps.java`), and expanded 20-module testsuite closure (`Data.Fixed`, `Data.Complex`, `Control.Monad.ST`, `Data.STRef`, `System.Timeout`, `System.Console.GetOpt`, etc.).
  - Re-ran the full 10-suite upstream stock `runtests.py --threads=8` campaign:
    - **Expected passes:** `274 -> 390 -> 448` (**`+174` passes**)
    - **Unexpected failures:** `244 -> 130 -> 72` (**`-172` failures / `-70.5%`**, `codeGen/should_fail` 14/14 100% pass, `primops/should_compile` 11/11 100% pass, `numeric/should_compile` 18/18 100% pass, `primops/should_run` 51/52 98.1% pass, `numeric/should_run` 61/66 92.4% pass, `codeGen/should_run` 146/163 89.6% pass, `concurrent/should_run` 72/82 87.8% pass, `ffi/should_run` 33/64 51.6% pass)
    - **Framework failures:** `0`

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
