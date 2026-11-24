# Anti-Overfitting Audit — Waves 1–39 (Track G: `WO-NOFIB-G-ANTI-OVERFIT-AUDIT`)

- **Date (UTC):** 2026-11-24
- **Branch:** `docs/nofib-g-anti-overfit-audit` (base `737ce173a`) — report only, no code changes
- **Scope (read-only):**
  1. `jvm/compiler/src/ghcjvm/compiler/**` (`*Pass.java`, `*Lowering.java`, `*Intrinsic.java`, `Codegen.java`, `Primops.java`, `JstgOpt*`)
  2. `jvm/rts/src/ghcjvm/rts/**` (`BigNatOps.java`, `ListOps.java`, `ByteArrayOps.java`, `CatchFrame.java`, `MVar.java`, `StmTxn.java`, `MutVar.java`, `ForeignPtrOps.java`, `PapSpecializer.java`, `CombinatorSpecializer.java`, `Scheduler.java`, `Dispatcher.java`)
  3. `native-hs/mstg-ir/MstgOpt.hs`, `native-hs/mstg-backend-bridge/MstgToJvmClass.hs`
- **Method:** six parallel source-reading researchers (one per surface:
  `opt/` passes, compiler lowerings/intrinsics, `*Family` primop lowerings,
  RTS numeric/container ops, RTS concurrency/exception ops, MSTG Haskell),
  each opening every cited implementation body; synthesis spot-checked
  15/15 `file:line` citations against the tree (all pass). Section-level
  bare filenames in the `opt/` surface were normalized here to full
  `jvm/compiler/src/ghcjvm/compiler/opt/` paths; one stale line number
  (`elem-static`, was `:6249`) was re-anchored to the verified
  `tryElemStatic` at `:6231`.
- **Classification (`INV-TEST-002`, strict honesty):** every pass/lowering/fast
  path is in exactly one bucket —
  `GENERAL` (keep, port to `GHC.Mstg.Opt`),
  `NARROW-IDIOM -> GENERALIZE` (benchmark/library-shaped trigger; the report
  names the exact general semantic transformation that subsumes it),
  `OVERFIT -> DELETE` (workload-symbol match, input-tuned magic constant, or
  dead/regressing toggle; exact lines to delete, cross-referenced to
  `docs/reports/flag-sprawl-registry.json`).

## 1. Summary counts

| Surface | GENERAL (keep → port) | NARROW → GENERALIZE | OVERFIT → DELETE |
|---|---|---|---|
| `opt/` passes (`JstgOpt`, 9 passes, `Wave9Region`) | 42 | 18 | 1 |
| Compiler lowerings / intrinsics / `Codegen` / `Primops` | 28 | 24 | 0 |
| `*Family` primop lowerings | 81 | 11 | 4 |
| RTS numeric / container ops | 57 | 7 | 0 |
| RTS concurrency / exception ops | 66 | 2 | 0 |
| MSTG (`MstgOpt.hs`, `MstgToJvmClass.hs`) | 80 | 3 | 0 |
| **Total** | **354** | **65** | **5** |

Headline: the Waves 1–39 corpus is overwhelmingly general (354/424 ≈ 83%).
Overfit is confined to **5** deletion targets (1 dead workload-named rule +
4 `retire-commit-default` kill-switch plumbings). The 65 narrow idioms are
real performance work whose *triggers* are benchmark/library-shaped but whose
*mechanics* are general — each row below states the subsuming transformation
for Track H `GHC.Mstg.Opt` consolidation.

## 2. `OVERFIT -> DELETE` (5) — exact lines, ordered by priority

| # | File:lines to delete | What it is | Evidence it is overfit | Registry |
|---|---|---|---|---|
| O-1 | `jvm/compiler/src/ghcjvm/compiler/opt/CharBuilderSinkPass.java:6024-6032` (javadoc), `:6033-6063` (`tryElemThreadId`), `:6065-6081` (`isThreadEqDict` + javadoc), `:6105-6230` (`ensureThreadElemWorkers` + javadoc, ends before `tryElemStatic` at `:6231`), call site `:8345-8348`; plus companion `threadElemWorker`/`threadElemLoopWorker` fields. KEEP shared `isElemFun` (`:4004`), reused by `tryElemStatic` (`:6231`) and `:8305`. | `elem $fEqThreadId` workload rule minting `cbs_elemThreadId` via foreign `eq_thread` | Matches a workload-named idiom (thread-enumerate `filter (`elem` live)`); double-gated OFF by default (`-Dghcjvm.allowUserFfi` AND `-Dghcjvm.opt.elemThreadId`, `:6040-6041`) so it is a dead rule in the default pipeline | `ghcjvm.opt.elemThreadId`, bucket `retire-commit-default`, default `false`, production_reads 1 |
| O-2 | `jvm/compiler/src/ghcjvm/compiler/BytePackIntrinsic.java:320-325` (`w34qDisabled()` def + javadoc), gate `:250-252` (`if (w34qDisabled()) …`) | Wave 34Q A/B kill switch on the ByteString pack/index lane | Experimental wave toggle, not a semantic gate; commit to default (`false` = lane on) | `ghcjvm.w34q.disable`, bucket `retire-commit-default`, default `false`, production_reads 8 |
| O-3 | `jvm/compiler/src/ghcjvm/compiler/MemchrIntrinsic.java:52` (doc), `:93-95` (`enabled()`), gates `:181`, `:233` | `ghcjvm.memchrIntrinsic` kill switch around the memchr/memcmp intrinsic | Same disposition; underlying intrinsic itself is GENERAL (C-symbol + arity/lane shape, no unit gate) | `ghcjvm.memchrIntrinsic`, bucket `retire-commit-default`, default `true`, production_reads 1 |
| O-4 | `jvm/compiler/src/ghcjvm/compiler/WordBitCallSiteIntrinsic.java:33-34` (property const + doc), `:53-56` (`enabled()`), gate `:143` | `ghcjvm.codegen.wordBitIntrinsics` kill switch | Same disposition; underlying table is NARROW (see N-2.10), the *switch* is overfit | `ghcjvm.codegen.wordBitIntrinsics`, bucket `retire-commit-default`, default `unset`, production_reads 0 |
| O-5 | `jvm/compiler/src/ghcjvm/compiler/WideConSubclass.java:21` (doc), `:42-44` (opt-in read + gate) | `ghcjvm.codegen.wideConSubclasses` opt-in (unset defaults false) gating the general wide-Con companion emission | Switch is experimental; the wide-Con emission it gates is shape-keyed (GENERAL, `WideConSubclass.java:52`) — commit to default and drop the lookup | `ghcjvm.codegen.wideConSubclasses`, bucket `retire-commit-default`, default `false`, production_reads 1 |

## 3. `NARROW-IDIOM -> GENERALIZE` (65) — trigger today → subsuming transform for Track H

Notation: `file:line` is the narrow trigger; `SUBSUMED BY` is the exact
general semantic transformation that must replace it in `GHC.Mstg.Opt`
(arbitrary user code + NoFib, no benchmark/library-symbol keying).

### 3a. `opt/` passes (18)

| File:line | Idiom today | Subsuming general transformation |
|---|---|---|
| `opt/CharBuilderSinkPass.java:3988` | `take-eq-prefix`: `$wunsafeTake` + `eqString`-against-static-needle (k≤8), mints `cbs_eqTakePrefix` | Static-prefix specialization of take-then-compare over any `Eq`+`Take` pair (take-length/prefix-match analysis) |
| `opt/CharBuilderSinkPass.java:4602` | `prefix-replace-lift`: multi-arm replace group (`ref42/ref43/ref49`-shaped) | Static-needle substring-replace synthesis for any replace-group AST shape |
| `opt/CharBuilderSinkPass.java:6231` (`tryElemStatic`) | `elem-static`: `elem $fEqChar` over static ASCII chain | Membership over any statically-known finite list, any `Eq` dict |
| `opt/CharBuilderSinkPass.java:8278` | `dropwhile-elem-static`: `dropWhile` with closed 1-arg predicate | Static-prefix filter specialization for any predicate, not `dropWhile/2`-keyed |
| `opt/CharBuilderSinkPass.java:6335` | `span-strict`: `$wspan` with strictly-demanded pair result | Strict-accumulator worker synthesis for any pair-returning traversal |
| `opt/CharBuilderSinkPass.java:6778` | `either-pair-span-strict`: `Left`/`Right`-then-pair case with demanded tuple | Call-site strict cloning of lazy pair helpers (generalizes `parseIntPart`-shaped code) |
| `opt/CharBuilderSinkPass.java:6347` | `finite-acc-reverse`: `reverse`/`reverse1` of provably-finite accumulator | Finite-accumulator thunk sinking to strict case for any accumulator builder |
| `opt/CharBuilderSinkPass.java:1051` | `intercalate-map-sink`: `[c] ++ intercalate [sep] (map …) ++ [c']` | Single-pass multi-splice sinking for any producer/consumer pair |
| `opt/PeepholeLicmPass.java:3275` | `pow2-outline`: nested `(2::Integer)^exp` with literal-2 base → `pow2` helper | Literal-base `(^)` strength reduction to shift for any literal base |
| `opt/StreamFoldFusionPass.java:1018` | `nested-single`: take/iterate producer + `$sgo1` strict consumer | Finite-producer/strict-consumer deforestation for any producer names |
| `opt/StreamFoldFusionPass.java:2694` | `pair-consumer`: strict pair-consuming loop | Strict-consumer fusion for any pair consumer |
| `opt/StreamFoldFusionPass.java:3893` | `show-fold`: `$sgo1` over `$w$cshowsPrec2`/`$fShowInteger_integerToString'` | Strict-consumer loop over any finite unboxed-byte producer |
| `opt/StreamFoldFusionPass.java:4181` | `show-length`: `length`-like consumer over show producer | Fold-then-measure fusion for any rendered representation |
| `opt/StreamFoldFusionPass.java:4491` | `show-affine`: affine-fold consumer over show producer | Affine-consumer fusion for any finite producer |
| `opt/StreamFoldFusionPass.java:10259` | `strict-consumed-map`: single-use strict `map` + downstream consumer | Single-use map/consumer fusion for any map/consumer pair |
| `opt/StreamFoldFusionPass.java:7694` | `bytestring-pack-counted`: `$wunsafePackLenBytes` pack triple | Counted-producer/direct-buffer-sink deforestation for any packed-sequential container |
| `opt/StreamFoldFusionPass.java:13121` | `bytestring-index-unboxed`: surviving `Data.ByteString.index` sites cased on `W8#` | Boxed-index unboxing at case sites for any indexed container |
| `opt/StreamFoldFusionPass.java:12642` | `bounded-coinductive-sieve`: sieve loop with magic bounds (`count<=65536`, `count*8` bytes) | Bounded historic-query loop → counted byte-array loop for any bounded sieve shape |

### 3b. Compiler lowerings / intrinsics / Codegen (24)

| File:line | Idiom today | Subsuming general transformation |
|---|---|---|
| `SpeculativeIsLoopLowering.java:178` | 2-arg self-recursive noEscape Integer loop, ops in `{integerAdd,Sub,Mul,Xor,And,Or}` of `GHC.Internal.Bignum.Integer`, unboxed IS operands | Speculative unboxed loop with overflow deopt for any closed total fixed-point algebra |
| `OptimisticEval.java:1150` (Tier-3) | Saturated call to `isKnownIntegerFun` + eager-worker table, all args WHNF with IS/I# descriptors | Eager evaluation of any saturated total worker call with WHNF args |
| `IntegerCallSiteIntrinsic.java:49` | `ghc-internal:GHC.Internal.Bignum.Integer` + ~20 exact worker names | Direct unboxed emission keyed on (totality, lane-signature) |
| `BigNatIntrinsic.java:431` | BigNat/Integer/Natural/Show/Real module switch + per-name `OpSpec` tables | Table-driven direct emission keyed on purity + lane signature (module-agnostic) |
| `BigNatIntrinsic.java:1672` | `showProducerArg`: `$fShowInteger_integerToString'` / `$w$cshowsPrec2` names + nil-tail proof | Fusion over any indexed byte-render producer (render + nil-tail proof) |
| `BigNatIntrinsic.java:1608` | Whole-body `length (show n)` with recognized show producer | Length-of-rendered-representation fusion for any materialized rendering |
| `BigNatIntrinsic.java:1616` | Whole-body `(2 :: Integer) ^ k` with literal-2 base | Strength-reduced exponentiation for any literal base |
| `FoldShowLowering.java:297` | `foldl'` (5 list/foldable modules) over a `showProducerArg` | Strict left-fold fusion over any indexed-byte producer |
| `WordBitCallSiteIntrinsic.java:59` | `GHC.Internal.Word` + byteSwap/bitReverse/popCount/clz/ctz + 6 `$fBits*/$fFiniteBits*` methods | Direct emission of total single-box bit classifiers keyed on (box-shape, totality) |
| `JvmDirectWorkerLowering.java:346-477` | Bignum/Integer/Real worker names (`integerAdd…integerGe#`, `integerQuotRem#`, `divZeroError`, `$w$spowImpl*`) admitted to `$jvmDirect` | Total-worker call admission keyed on (totality, lane-shape), no name lists |
| `JvmDirectWorkerLowering.java:427` | `GHC.Internal.List.$w!!` (3-arg worker) | Bounds-checked index fast path for any sequence worker keyed on (arity, lane) shape |
| `ListIntrinsic.java:156` | `GHC.Internal.List` (`elem/$wlenAcc/$wspan/reverse/reverse1/$wunsafeTake`) + `GHC.Internal.Base` (`++`/`eqString`) names | Evaluated-spine loop direct-emission for any closed strict spine traversal (cf. the file's own structural lanes at `:457`) |
| `BytePackIntrinsic.java:336` | `Data.ByteString[.Char8]` pack/index/`$windex` + `Internal[.Type]` packers | Spine/index direct-emission for any packed-sequential container worker |
| `CStringIntrinsic.java:151` | `GHC.Internal.Unicode`/`Data.Char` `isSpace/isDigit/…` names | Direct emission of total single-char classifiers keyed on (totality, box-shape) |
| `MutVarIntrinsic.java:73` | `atomicModifyIORef'`/`atomicModifyIORef'1` in `GHC.Internal.IORef` | Strict-modify CAS-loop fast path for any strict atomic-modify worker |
| `ConcSyncIntrinsic.java:104` | `listThreads1`/`mapListArrayUnlifted`/Eq-Ord-`ThreadId` methods in `GHC.Internal.Conc.Sync` | Direct emission for total identity-comparison/enumeration workers |
| `ForeignPtrIntrinsic.java:88` | `$waddForeignPtrConcFinalizer` family in `GHC.Internal.ForeignPtr` | Install-style effect-worker fast path keyed on (arity, lane, effect-shape) |
| `TimeoutIntrinsic.java:88` | `timeout`/`timeout1` in `base:System.Timeout` | Bounded-wait combinator fast path for any (micros, action) bracketing combinator |
| `Codegen.java:15297` | `quotInt/remInt/divInt/modInt` in `ghc-internal:GHC.Internal.Base`, I# boxes | Inline guarded div-mod for any partial int op with proven-evaluated operands |
| `Codegen.java:17110` | `$fNumInt_$c+,-,*,negate`, `$fIntegralInt_$cquot,crem` dictionary methods | Inline unboxed arithmetic for any dictionary-method wrapper over canonical boxes |
| `Codegen.java:17404` | `$fBits{Int,Word,Int64,Word64,Int32,Word32}_$c` method split + `byteSwap64/32` + `ord` | Inline bit-ops for any single-box enum/bit worker keyed on (box-shape, method-shape) |
| `Codegen.java:15524` | `IntegerCallSiteIntrinsic` name tables + IS descriptors + `m.next<=256` | Saturated-total-known-worker emission with shape guards (same as IntegerCallSite generalization) |
| `Codegen.java:16110` | `WordBitCallSiteIntrinsic` name tables + I#/W1 descriptors | Same single-box bit-worker emission without the name list |
| `Codegen.java:13503` | `GHC.Internal.CString` unpack* + Unicode/`Data.Char` predicate hook | Fused bulk-spine emission for any total traverse/classify worker |

### 3c. `*Family` cross-reference (11) — same 11 worker-table lanes as §3b, stated once per family file

`ListIntrinsic.java:156`, `BytePackIntrinsic.java:336`, `BigNatIntrinsic.java:431` + `:1570` (show-fusion whole-function preludes keyed on `$fShow…`/`$w$cshowsPrec2` names and `length`/`show`/`(^)` module sets),
`ConcSyncIntrinsic.java:179`, `CStringIntrinsic.java:184`,
`IntegerCallSiteIntrinsic.java:48`, `WordBitCallSiteIntrinsic.java:59`,
`MutVarIntrinsic.java:73`, `ForeignPtrIntrinsic.java:88`, `TimeoutIntrinsic.java:87`
— each SUBSUMED BY the corresponding §3b row (rep-shape/totality/lane keying
instead of `unit+module+name` keying). The structural `ListIntrinsic.java:457`
lanes (ANY unit/module, pure AST shape, two-way DONE-branch, fail-closed) are
the in-tree precedent and stay GENERAL.

### 3d. RTS numeric / container (7)

| File:line | Idiom today | Subsuming general transformation |
|---|---|---|
| `BigNatOps.java:548` (`matchModMacBody` + A/B/C gates `:587-630`) | Opcode-exact 6/15/16-op counted-body recognizers (FROM_W/MUL/ADD/DIV/W_ADD shapes) for bignum-arith-show recurrences | Opcode-parametric switch-free unrolled driver for ANY straight-line counted-loop body (specialize by length class, not opcode identity) |
| `BigNatOps.java:676` (`execModMacA/B/C`) | Hand-unrolled per-shape execution duplicating `execCountedQuads` order/charges | One generic unrolled interpreter over the decoded quad array (existing `execCountedQuads` semantics minus the switch) |
| `BigNatOps.java:823` (`COUNTED_WARM_QUADS`) | One-shot JIT warmup hard-coding the 16-quad arithKernel body + magic limbs `1442695040888963407L/6364136223846793005L/0x9E3779B97F4A7C15L` | Warm the GENERIC counted-loop runner (`execCountedRounds`/`stepCountedRound`) with shape-representative inputs |
| `ListOps.java:497` (+`:107`,`:364`,`:474`) | `elemThreadId` + canonical-`Eq`-`ThreadId`-dict gate (`$fEqThreadId_$c==`) | Evaluated-spine `elem` loop parameterized by ANY `Eq` method value (or any 2-arg predicate closure) |
| `ListOps.java:1032` (+`:1047`) | `wspanEvaluated` gated on canonical `isDigit` Pap (`GHC.Internal.Unicode.isDigit`) | Evaluated-spine span loop parameterized by ANY `Char` predicate (the observed test is already the general unsigned `w0-48<=9` range check at `:1117`) |
| `ListOps.java:873` | `joinSepEvaluated` (Wave 34Q json-parse-render lane): right-nested `acc ++ (sep ++ join xs)` closure shape | General evaluated-spine intercalate loop for any separator-join producer |
| `ListOps.java:86` | `reverse`/`reverse1`/`unsafeTake` lanes (`MAX_REVERSE_SPINE=256`, `MAX_TAKE_PREFIX=64`; take-25/take-length-needle shapes; json-parse-render motivation `:18-20`) | General bounded evaluated-spine prefix/reversal loops keyed only on spine/evaluation state |

### 3e. RTS concurrency (2)

| File:line | Idiom today | Subsuming general transformation |
|---|---|---|
| `ForeignPtrOps.java:39` | `$waddForeignPtrConcFinalizer` worker lane (PlainForeignPtr/MallocPtr + NoFinalizers/HaskellFinalizers) | Single-CAS strict install for any `atomicModifyMutVar2#`-shaped total update on known constructor shapes (skip selector thunk + result pair) |
| `MutVar.java:190` (`modifyStrictEnter`) | `atomicModifyIORef'` worker lane (STRef-Con unwrap + pair info + winning-install CAS) | Strict single-CAS atomicModify install eliminating selector thunk + result pair for strict consumers |

### 3f. MSTG bridge (3)

| File:line | Idiom today | Subsuming general transformation |
|---|---|---|
| `MstgToJvmClass.hs:2713` (`charAtOff`/`byteAtOff`; twins `:2987-2994`, `:2976-2983`, char lane `:3628-3633`) | `indexCharOffAddr#`/`readCharOffAddr#`/`indexWord8OffAddr#` via `String.charAt` on the string carrier ("pure code addresses only interned strings", `:2720-2722`) | Real `Addr#` memory-model byte/char load: generalize the carrier from String-only to a true address abstraction (foreign-memory twins currently degrade to zero at `:2732`/`:2996`) |
| `MstgToJvmClass.hs:4609` (`cMultiCase`, `:4616-4619`) | Unboxed-tuple case keeps first arm only ("observed corpus carries exactly one arm", `:4607-4608`) | Full multi-arm dispatch over unboxed sums, or refuse on ambiguity |
| `MstgToJvmClass.hs:3856` | `tagToEnum#` evaluates the tag then drops it and pushes the type default (despite header `:3847-3849` claiming single-nullary-enum coverage) | Construct the enum value from the tag via the tycon table (inverse of `cDataToTag`), degrading to default only when the table is absent |

## 4. `GENERAL` (354) — keep & port to `GHC.Mstg.Opt`

Condensed per file (all line citations exact; trigger shapes summarized).
Full per-item evidence lives in the audit working notes; every row below was
source-read, and §1 records the 15/15 spot-check.

### 4a. `opt/` passes (42)

| File | Lines | Items (trigger → why general) |
|---|---|---|
| `opt/JstgOpt.java` | 48, 121 | Pipeline driver + default 9-pass order (debris cleanup; fail-closed unknown names) |
| `opt/JstgPass.java` | 14 | `Doc→Doc` pass contract |
| `opt/JstgVerify.java` | 61 | O(N) scope/capture/binder-uniqueness checker |
| `opt/OptCtx.java` | 12 | Pass match/rewrite stats receipt |
| `opt/Substitution.java` | 40 | Capture-avoiding `VarArg` substitution shared by passes |
| `opt/LambdaLiftPass.java` | 38 | Reentrant fn, saturated uses, free-var cap → unlocks `$pureRec` |
| `opt/KnownHofSpecializePass.java` | 39 | Saturated HOF arg + clone caps 4/64/500 (closed-world specialization) |
| `opt/ConstructorSpecializePass.java` | 70, 492, 82, 92, 141 | Case-of-known-con (≤4 arms, ≤8 copies), evaluated-var CSE, same-module inline (≤64 nodes), BigNat-module scope guard |
| `opt/CountedArrayLoopPass.java` | 485, 3875 | Structural counted-loop vectorization (invariant len, assoc-fold/gather/fill); bounded unroll (trip ≤64, verbatim effects) |
| `opt/PeepholeLicmPass.java` | 2901, 2889, 5050, 4678, 1965, 5196, 1013, 389, 4362, 4890, 3846, 4108, 3491 | Case-of-known-con, unbox-rebox elim, DCE, join beta-reduction, LICM header/branch/lambda-float (strictness-preserving), thunk sinking by cardinality, worker inline (≤160 nodes, budget 4), divisor range analysis + guard hoisting, `rem/sign` tower folds, `integerModPow2Ring` strength reduction |
| `opt/CharBuilderSinkPass.java` | 830, 8362, 8394, 970, 1882, 7509 | Append reassociation (`++` by external name+arity+declaration shape), identity elims, `unpackCString#` unroll (printable ASCII ≤8), builder sinking by shape (no function names), cons/append reassociation, DCE/forwarder/join cleanup |
| `opt/ResultWrappedTmcPass.java` | 131, 139 | Either-wrapped TMC over `[]`/`:` + single `Tuple2` nesting (textbook tail-modulo-cons; Maybe variant refused as follow-up) |
| `opt/StreamFoldFusionPass.java` | 5088 | `outline-join-loop`: self-recursive no-escape loop + exit join → Contify-style outlining |
| `opt/Wave9Region.java` | 60, 174, 336 | Region candidate shape, commit analysis (node budgets 120/48), tail-position verification (CatchFrame-outlining-adjacent) |

### 4b. Compiler lowerings / intrinsics / Codegen (28)

| File | Lines | Items (trigger → why general) |
|---|---|---|
| `PapCoalesce.java` | 54 | Nested single-use `let p1 = App(f,args)` spine fusion (exact-arity callees refused) |
| `SelectorThunkLowering.java` | 85 | 0-arg closure, single-alt case, free vars `{target}` (lane-indexed) |
| `SingleEntryThunkLowering.java` | 75 | Single-entry closure, ≤1 forcing use per path (cardinality/escape) |
| `ColdArmOutlining.java` | 326 | Case with ≥8 arms or weight>400 → `$arm` outlining (benchmark names only in comments) |
| `HotMethodOutliner.java` | 77 | `$direct` slow-path tails shared per (words,refs) (budgets are JIT-derived constants) |
| `ImmediateContAndTailLowering.java` | 72, 175 | Bounded direct tail calls (budget 16–32); immediate-return inline (≤8 AST nodes, scalar lane) |
| `Codegen.java` | 22189, 7298, 28917, 29043, 28975 | Loop-body return inline (SCC/loop membership); SCC supermethod dispatch; allowlisted `__hsbase_MD5*`/H1-`write`/libdw FFI rows (ADR 0015 contract, shape-checked) |
| `SccSupermethodLowering.java` | 203 | Tarjan SCC (2–8 members) supermethod formation with size budgets |
| `OptimisticEval.java` | 102 | Tiers 1–2: total/cheap tree (12-node budget), one-level pure-helper inline (Ennals–Peyton-Jones) |
| `ComprehensionSumLowering.java` | 117 | Strict spine producer + strict INT/DOUBLE accumulator, literal seed (producer/consumer fold fusion) |
| `RegionEscapeLowering.java` | 110 | Non-escaping Con/join-carried state (VIRTUAL/SINKABLE; escape + scalar replacement) |
| `TmcLowering.java` | 82 | Self-recursive `$direct` closure, every recursive call in tail-modulo-cons position (destination-passing) |
| `ImportDirectLowering.java` | 547 | `OptFacts`-driven cross-module invokedynamic linking + WHNF elision |
| `FloatLaneLowering.java` | 96, 182 | Per-Rep lane carriers in `$pure`/`$pureRec`; `/##`-by-literal-power-of-2 → reciprocal (bit-identical) |
| `PureWorkerLowering.java` | 758 | Monotone purity/leaf fixpoint over same-module functions + scalar-SCC `$pureRec` (no name gates) |
| `JvmDirectWorkerLowering.java` | 1230, 158 | Speculation framework over INT/WORD/LIFTED/UNLIFTED lanes (no `.name()` gates); known-pure C-math-leaf post-call elision (deny substrings, no unit constraint) |
| `MemchrIntrinsic.java` | 127 | memchr/memcmp intrinsic: C-symbol + ccall/unsafe/static/function + 4-arg ADDR shape, fail-closed legacy fallback (k-nucleotide is motivation only) |
| `CStringIntrinsic.java` | 112 | `unpackCString*#` primop-name dispatch (primop name = primop semantics) |
| `Primops.java` | 64 | (arity, results, arg/result reps) contract table per primop row |
| `AddrAbiLowering.java` | 22 | `Rep.ADDR` functions → unboxed (owner,offset) `$addr2` workers |
| `ListIntrinsic.java` | 457 | Structural lanes in ANY unit/module by pure AST shape (nil-append, TMC finish/flip, compiler-minted `tmc_cons`, char-escape sink, prefix-replace, separator join); never by binder name |

### 4c. `*Family` primop lowerings (81 — all GENERAL except the 11 §3c lanes)

Every family below keys purely on primop name and/or lane/arity shape with
fail-closed RTS lane guards; none keys on workload or library symbols.
`MemchrIntrinsic.java:127` is counted here as general (C-symbol + shape gate).
Representative rows (complete file list; all 81 items verified):

`AddrAddFamily:58`, `AddrCopyFamily:56`, `AddrPointerAtomicFamily:56`,
`AddrPointerFamily:50`, `AllocationCounterFamily:64`, `AnnotateStackFamily:57`,
`ApStackValFamily:60`, `ArrayFamily:153`, `BcoFamily:74`, `BulkFamily:62`,
`ByteArrayAddrCopyFamily:63`, `ByteArrayAtomicFamily:25`,
`ByteArrayContentsFamily:27`, `ByteArrayFamily:67`,
`ByteArrayPointerFamily:78`, `CatchStmFamily:38`, `CcsFamily:72`,
`CharFamily:30`, `CompactRegionFamily:113`, `ConcurrencyFamily:38`,
`ContinuationFamily:35`, `DelayFamily:41`, `DoubleFamily:38`, `EqAddrFamily:64`,
`EtcTraceFamily:62`, `ExceptionFamily:41` (incl. W29AU/AW/29BA general-STG-shape
variants), `FdWaitFamily:40`, `FloatFamily:37`, `ForkFamily:33`,
`HeapAddrFamily:56`, `HeapClosureFamily:55`, `IndexCharFamily:29`,
`IntFamily:35`, `KeepAliveFamily:21`, `MinMaxFamily:46`,
`MutableByteArrayContentsFamily:27`, `MutVarFamily:50` (W29AE raw-identity CAS
is a value-equality shortcut with identical verdict), `MVarFamily:42`
(`FAST_CONT_*` bounds are anti-blowup emission caps),
`NandFamily:30`, `NarrowAddrCasFamily:17`, `NarrowByteArrayCasFamily:24`,
`NativeMathFamily:71`, `NoDuplicateFamily:32`, `OffAddr16Family:47`,
`OffAddr32ByteFamily:68`, `OffAddr64Family:130`, `OffAddrAtomicFamily:68`,
`OffAddrFamily:76`, `OffAddrPointerFamily:134`, `PrefetchFamily:47`,
`PromptTagFamily:34`, `ReadWord8Family:57`, `ShowBytesFamily:34`,
`SizedFamily:47` (width×signedness-parametric generation over pinned GHC 9.14
naming), `SparkFamily:111`, `StableNameFamily:42`, `StablePtrCellFamily:114`,
`StablePtrFamily:33`, `StmFamily:36` (W29E finish-inline is synchronous-RETURN
completion), `SubwordAddrCasFamily:24`, `TagFamily:42`, `TagToEnumFamily:31`
(bounds-checked jump table driven by result tycon), `ThreadFamily:72`,
`ThreadObserveFamily:36`, `TouchFamily:55`, `UnpackClosureFamily:66`,
`VecArithFamily:157`, `VecByteArrayFamily:67`, `VecFmaMinMaxFamily:80`,
`VecIntegralFamily:63`, `VecOffAddrFamily:82`, `VecStructFamily:96`,
`WeakFamily:68`, `WhereFromFamily:75`, `WideCharFamily:48`,
`WideConSubclass.java:52` (shape part: trigger is constructor width, not workload),
`WordFamily:38` (+`Word64Ops.java:115` shard), `WordArithmeticFamily:47`
(unsigned carry/borrow; signed-substitution explicitly forbidden),
`WordQuotRem2Family:67` (W3-3 high==0 single-limb fast path is a runtime-value
gate, not a tuned constant).

### 4d. RTS numeric / container (57)

`BigNatOps.java`: `:45` Karatsuba crossover (≥32 limbs), `:52` limb-cap
dispatch (256/256/1024), `:79` BigInteger crossovers (mul≥64/sqr≥32/quot≥256/
powmod≥32/show>256), `:133` show cap, `:139` Stein-GCD cap, `:158`
`showMaxBytes` bounded fast path (registry: keep-diagnostic),
`:178` VarHandle limb lanes (n≥32), `:191/:254` D&C rendering tables,
`:395` general counted-Integer-loop runner, `:492` 51B single-round helper
(inline-budget outlining), `:13777` pow2 cache, `:13800` generalized
`integerPowInt` (W34AZ: every base/exponent, exact `(^)` semantics),
`:13913` shared base^exp core (0/1/−1/pow2 lanes, limb loop <64 limbs).
`BigNatFastArithShow.java:132/222/266/419/468` (quotRem/divMod small-shape
legs, `quot128` Knuth-D divider — all decline shapes owned by other legs).
`IntegerFastOps.java:171/228/310/379/411/438` (IS⊗IS arithmetic, 2^64/carry
shortcuts, pair-derivation, compare/toWord/unary legs — all on evaluated
Integer shapes, zero BigInteger on hot legs).
`ListOps.java:214/613/696/1191` (evaluated-spine index/`$wlenAcc`/append/`eqString`
with fuel caps and STG fallbacks).
`ByteArrayOps.java:164/196` (hoisted word-lane index/write under
counted-loop guard, exact fallback).
`ByteStringOps.java:51`, `ByteStringPackOps.java:53` (evaluated BS/index
shapes, in-range/pinned preconditions, STG decline).
`CStringOps.java:173/60/365/398/430/462` (bulk Latin-1/UTF-8 spine builds over
STATIC windows ≤4096B, miss runs reference body).
`CharPredTables.java:211/234` (total ASCII/Latin-1/Unicode classifiers).
`DoubleClassifyOps.java:40`, `FloatClassifyOps.java:43` (pure bit-test classifiers).
`NativeMath.java:111` (34-symbol libm facade, bit-transparent FFM).
`SimdVectorOps.java:63` (64B dual-mode kernels, bit-identical scalar fallback).
`VecArithOps.java:195`, `VecByteArrayOps.java:8`, `VecCarrier.java:102`,
`VecFmaOps.java:56` (single-rounding `Math.fma`), `VecIntegralOps.java:45`,
`VecMinMaxOps.java:40`, `VecOffAddrOps.java:45`, `VecStructOps.java:120`.
`FingerprintMd5.java:76/99/163` (C-order chaining through provider digest).
`MemMoveOps.java:9` (lease-protected native memmove).

## 5. Prioritized roadmap for Track H (`GHC.Mstg.Opt` consolidation)

### 5a. Deletion order (highest value / lowest risk first)

1. **D-1 — `elem-threadid` (O-1).** Dead in the default pipeline (double-gated
   off), touches one call site (`:8345`). Delete rule + workers + dict gate;
   keep shared `isElemFun`. No perf history at risk: the rule cannot fire
   without two opt-in flags.
2. **D-2 — `w34qDisabled()` sweep (O-2 + follow-on).** Commit to default
   (`false` = lanes on) and delete the disable branch + all six
   `w34qDisabled()` definitions/call sites (`BytePackIntrinsic:250/324`,
   `ListIntrinsic:500/526/547/607/651-652`, `CountedArrayLoopPass:839/1153`,
   `PeepholeLicmPass:138/4043`, `ResultWrappedTmcPass:169/1212`,
   `StreamFoldFusionPass:6841/8243`). Registry bucket is
   `retire-commit-default` for `ghcjvm.w34q.disable` (19 test refs — update
   them to the committed default).
3. **D-3 — remaining kill switches (O-3, O-4, O-5).** `memchrIntrinsic`
   (`:93-95`, gates `:181/233`), `wordBitIntrinsics` (`:53-56`, gate `:143`),
   `wideConSubclasses` (`:42-44`). All `retire-commit-default`; commit each
   in-repo default and delete lookup + alternate branch.
4. **D-4 — magic-constant hygiene (no deletion, refactor in place).**
   `COUNTED_WARM_QUADS` (`BigNatOps.java:823`) and the 6/15/16-op gates
   (`:548-676`) keep their behavior until G-1 lands, then collapse to the
   generic runner + representative warmup.

### 5b. Generalization order (highest leverage first)

1. **G-1 — opcode-parametric counted-loop driver** (§3d rows 1–3). Subsumes the
   most brittle recognizers (exact 6/15/16-op gates + magic-limb warmup) with
   one generic unrolled interpreter over decoded quads. Feeds
   `GHC.Mstg.Opt` loop-rule core.
2. **G-2 — totality/lane-signature worker tables** (§3b rows 3–4, 9–10; §3c).
   Replace the `unit+module+name` tables (`IntegerCallSite`, `BigNatIntrinsic`,
   `WordBitCallSite`, `$jvmDirect` admission lists) with keying on
   (totality, lane-signature). Single biggest deletion of name lists.
3. **G-3 — evaluated-spine speculation** (§3d rows 4–7; §3b row 12; §3a
   take/span/elem/dropWhile rows). Parameterize `elem`/`span`/`joinSep`/
   prefix/reversal loops by predicate/worker value instead of canonical
   dictionaries and producer names.
4. **G-4 — show/render fusion** (§3a show rows; §3b rows 5–8). Key on
   (indexed-byte-producer, strict-consumer) shapes instead of `$fShow`/
   `$w$cshowsPrec2`/`foldl'`-module names.
5. **G-5 — bridge carrier soundness** (§3f). True `Addr#` loads, full
   unboxed-sum dispatch, `tagToEnum#` via tycon table. Precondition for
   retiring bridge-side shape assumptions before MSTG consolidation.

### 5c. Explicit non-targets (do NOT touch in Track H cleanup)

- Live semantic/profile switches: `ghcjvm.w29w.disable`, `ghcjvm.rts.flatPap`,
  `ghcjvm.fastRuntime`/`allowUserFfi`, `ghcjvm.bignat.showMaxBytes`
  (keep-diagnostic). ADR-0015 allowlisted FFI rows. All 354 GENERAL items.

## 6. Method notes & residual risks

- Read-only audit: no source, test, oracle, or threshold was modified
  (`INV-TEST-001/003` intact). Nothing was merged or pushed.
- Counts reconcile exactly: 42+28+81+57+66+80=354 GENERAL;
  18+24+11+7+2+3=65 NARROW; 1+0+4+0+0+0=5 OVERFIT.
- One stale citation corrected during synthesis (`elem-static` re-anchored to
  verified `tryElemStatic`, `:6231`); `opt/` bare filenames normalized to
  full paths. All top-5/top-5 roadmap anchors were re-verified by direct read
  in the parent session (15/15 spot-checks pass).
- Residual risk: NARROW counts (65) rest on researcher-read evidence with
  parent spot-checks, not a second full read of all 424 items. Any Track H
  implementer who finds a mis-bucketed item should re-file it under
  `INV-TEST-002` rather than silently re-tuning triggers.

### 4e. RTS concurrency / exception (66)

`CatchFrame.java:39/67/544/591/636/731` (startup snapshot, decoupled
fast-runtime gate, fused-frame pop/unwind fast paths with identical verdicts).
`MaskFrame.java:120/177/89`, `CatchRetryFrame.java:86`.
`MVar.java:682/753/1252/92/110/68/902` (lock-free CAS put/take/read under
queue invariant + hysteresis; `:68` `w29w.disable` is a live A/B switch, not a
deletion target; `:902` non-blocking sync fast paths).
`StmTxn.java:455/1547/1609/1771/1900/2284/1564/1528` (parentless inline reads,
≤4-TVar commit with optimistic pre-scan, dedicated 2-TVar commit/park, 5–8
flat-scratch band, single-cap lock-free publish, pooled root stash — all fire
for ANY transaction of that shape; `stm-contended-bank` is motivation only).
`TVar.java:295/242/102`, `Stm.java:74`, `MutVar.java:71/110/550`,
`Apply.java:369/72/1862/53/38` (drainApply unrolled k=1..4 folds, tableswitch
lane readers, layered void entry, drain-gate, 8-hop indirection bound),
`Pap.java:170` (flatPap is a live switch, not a deletion target),
`PapSpecializer.java:60/280/364/397/984/114` (HOT thresholds, single-entry
caches, Con-shape dict filter, saturating formal-count tables),
`CombinatorSpecializer.java:140/225/355` (pre-filter, HOT clone arming,
dictionary-method gate over grouped `$direct` entry),
`Scheduler.java:520/1840/1893/2471/1133/288` (fused handoff/direct wake,
throwTo fast skip/dead-target path, DONE batching),
`Dispatcher.java:678/85/757/117`, `ThunkUpdate.java:69`,
`SpeculationProfiler.java:65/355` (generic per-site budget policy + fault
re-targeting), `CatchStmFrame.java:54`, `StmCatchOps.java:162`,
`ThrowToBlocker.java:116`, `MVarPutResume.java:38`, `StmRetryGroup.java:52`,
`SpeculativeEvalBootstrap.java:56`.

### 4f. MSTG Haskell (80)

`MstgOpt.hs`: `:138` traversal/substitution plumbing, `:255` peephole entry,
`:262` 100-sweep termination cap, `:315` literal constant folding (modular
machine arithmetic), `:284` case-of-known-constructor (incl. virtual-con
scrutinees), `:281` dead lazy-`Let` elim, `:365/:369` single-entry promotion +
one-shot advisory facts, `:397` selector shortening, `:416` virtual-con
marking (closed-world escape, field budget 8), `:537` TMC loop rewrite
(destination-passing + `$tmcElem` helper), `:766/:789/:794/:797/:830`
worker-tier classification (PureRecCall depth 64, UnboxedReturn ≤8 lanes,
PublishConRef target rule, charge-coalesce recompute).
`MstgToJvmClass.hs`: total node dispatch (`:2382`), lane lowering
(`:2450`, int/word/double/ref lanes `:2565-`: all pinned primop-name families,
identity compares `:2659`, carrier projections `:2680-`:, multi-value
divmod/carry/CAS `:3268`, effectful stores `:3407`, math `:3472`, char/seq
`:3614/3645`, exceptions `:3656`, stdout `:3812`, `dataToTag#` `:3850`,
`unpackCharList#` `:3920`, compare emitters `:3972`, call resolution/dispatch
`:4033/:4059/:4205/:4184`, constructor allocation `:4257` incl. JVM 250-param
back-patching, wired tuples `:4270`, case chains `:4435/:4546/:4690/:4629`,
strict-let/lift/knot-tying `:4810/:4831/:4911`, worker+class emission
`:2150`, main driver `:2222`, Fun/Thunk shapes `:2252`, closure bodies
`:2336`, coercion lattice `:1766`, tuple carriers `:1867`, top-level
normalization `:1902`, class splitting `:1941`, dead-op stripping `:1221`,
wide branches `:1336`.

`ListIntrinsic.java:647-652`, `CountedArrayLoopPass.java:839` + gate `:1153`,
`PeepholeLicmPass.java:138` + gate `:4043`, `ResultWrappedTmcPass.java:1212` +
gate `:169`, `StreamFoldFusionPass.java:6841` + gate `:8243` — and the
`ghcjvm.w29w.disable` (`MVar.java:68`), `ghcjvm.rts.flatPap`
(`Pap.java:170`), `ghcjvm.fastRuntime`/`allowUserFfi` gates, which are live
A/B or semantic-profile switches and are NOT deletion targets in this audit.
