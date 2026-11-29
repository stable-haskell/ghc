Legacy GHC treats `.hs` files as the atomic unit of dependency scheduling, interface fingerprinting, and recompilation — causing `.hs-boot` boilerplate, god-module serial bottlenecks under `-jN`, and whole-module `.hi` invalidation cascades. `ghc-ng` dissolves file boundaries into **minimal Tarjan Declaration-Level Strongly Connected Components (`DeclSCC`)** backed by a **two-tier content-addressed store (CAS)** and **bit-for-bit `-j1 == -j8` determinism**.

### 3.1 Four Disjoint Identifiers: `SymId`, `H_sig`, `H_sem`, and `H_mstg`

Symbol identity and content hashes serve strictly disjoint roles[^1]:

1. **`SymId = (UnitIdHash, ModSymIdx, NameSpaceTag, OccStrIdx)` — Stable Symbol Identity:** Key for IDE inverted indices (`DefKey` in `SymbolSidecar`). Independent of content hashes so go-to-definition and reference graphs survive edits to a declaration's body or signature.
2. **`H_sig` — Interface Early-Cutoff Firewall:** Hashes a declaration's exported signature, elaborated kind and `forall` binder visibilities (`Specified` vs. `Inferred` — load-bearing for `TypeApplications`), `FixityEnv`, and `TyCon`/`Class` headers.[^2] When a callee's RHS body changes but its `H_sig` is unchanged, callers are not re-typechecked.
3. **`H_sem` — Transitive Pre-Inlining Core Merkle Hash:** Computed over α-normalized De Bruijn `Core` SCCs with `SourceNote` ticks stripped into a sidecar `SymbolDictionary`. External references embed callees' `H_sem` transitively (`encVarRef`), keying `CoreSemCache` entries (`OptFacts`, unfoldings, `PropertyReceipt`s) and `PureTH` splice results.[^3]
4. **`H_mstg` — Post-`MstgOpt` Backend Codegen Hash:** Computed over post-optimization minimal Tarjan SCCs with scoped De Bruijn local binders, `ExtRef(H_dep, projIdx)` cross-SCC edges, and **1D Weisfeiler-Lehman (WL) partition-refinement tie-breaking** (`SelfEdge` sentinel + canonical `MutualRef(0..k-1)` ordering) for symmetric mutual recursion (`evenN`/`oddN`). ADTs hash structurally with opt-in `NominalTag` salts so distinct domain `newtype`s (`Usd` vs. `Eur`) never alias.[^4]

### 3.2 `.hs-Boot`-Free Mutual Recursion & Signature Cut-Point Parallelism

`DeclSccGraph` and `WorkStealingDriver` lift SCC granularity to top-level surface declarations across an entire unit[^5]:

- **Wave 1 (Unit-Wide Header Checking & Sealed `InstanceEnv`):** All `data`/`newtype`/`type`/`class`/type-family headers and `instance` heads across every file form `TypeDeclSCC`s (`typeSccGraph`). They are checked once per epoch and sealed into an immutable, deterministic `InstanceEnv` so typeclass coherence never depends on worker scheduling order.
- **Wave 1b (Iterative `PureTH` Splice Staging):** Top-level splices evaluate their minimal `spliceCone` in-process via `PureTH` (Chapter 4), materialize synthesized declarations, and re-seal Wave 1 before value checking begins.
- **Wave 2 (Value `DeclSCC` Work-Stealing with Signature Cut-Points):** Value checking runs over `valueGraphCut`, dropping the `caller -> callee` edge whenever the callee carries a valid top-level signature cut-point (zero `PartialTypeSignatures` wildcards and fully elaborated `Specified`/`Inferred` `forall` visibilities). Callers typecheck concurrently with callees' RHS bodies across all cores, joining on `H_sem` unfolding summaries at `Core2Core` inlining time. Unannotated bindings retain inferred-type DAG edges (`valueGraphFull`).
- **Eliminating `.hs-boot`:** Cross-file type cycles (`A.T <-> B.U`) and cross-file value cycles (`A.f <-> B.g`) form ordinary multi-file Tarjan `DeclSCC`s. Legacy `.hs-boot` files and `{-# SOURCE #-}` pragmas degrade to optional signature assertions for unmodified upstream packages.

On the 207-module `native-hs` qualification corpus[^6], `DeclSccGraph` proves acyclic module layering and hashing invariance (`scc_count == module_count == 207`, `cyclic_sccs == []`, max DAG depth 7, 550 intra-slice edges, `0` `.hs-boot` files), passing `207/207` comment-invariance, `207/207` whitespace-invariance, `4/4` α-equivalence invariance, and `4/4` semantic-change sensitivity checks with exact two-pass `H_sem`/`H_mstg` determinism. Cross-file mutual-recursion cycle resolution without `.hs-boot` is verified separately by the `DeclSCC` topological frontend suite (`998/998` checks green across 6 targets).[^6]

### 3.3 CAS Lookup & Dependency Flow

{{SVG:cas-declscc}}

### 3.4 Bit-for-Bit `-j1 == -j8` Determinism & Four-Layer `ArtifactAbi`

Parallel compilation in stock GHC can perturb `Unique` allocation order across worker threads. `ghc-ng` enforces strict `-j1 == -j8` bit-for-bit determinism[^7] via three mechanisms:

1. **Scoped De Bruijn numbering** replaces ambient `UniqSupply` counters inside canonicalized `H_sem` and `H_mstg` representations.
2. **Deterministic canonical SCC ordering** (UTF-8 binder keys + 1D WL refinement) guarantees identical emission order regardless of which thread completes a `DeclSCC` first.
3. **Four-layer `ArtifactAbi` stamps:** Separates `abiWireSchemaHash`, `abiCallingAndClosureHash`, `abiRtsAndPrimopHash`, and `abiExportedInterfaceHash` plus `TargetProfileId` and a non-invalidating `BackendPassEpoch`. Rebuilding the compiler binary without changing the four ABI layers reuses cached artifacts (`--reuse-abi`), while bumping only `BackendPassEpoch` regenerates backend `CodeAtom`s directly from cached `H_mstg` (`--regen-codegen`) without re-running the frontend.[^8]

### 3.5 `.pkg-cas` v2: Distributed CAS, Merkle Sync, SLSA Provenance & Quorum Trust

`.pkg-cas` v2 extends local `mmap` packs across teams, CI farms, and offline replicas through four layers[^9]:

- **Bloom batch delta negotiation & signed GC:** Local caches send a compact Bloom pre-screen (`buildLocalFilter`) so remote CAS indexes return the exact missing-object batch delta in one round trip (`negotiateMissingBatch`) with zero false negatives, paired with signed epoch-stamped mark-sweep GC and tombstone compaction.
- **Self-healing mirrors & SLSA/in-toto provenance:** Corrupt or missing blobs detected by SHA-256 mismatch heal automatically from ordered mirrors (`healCasStoreFromMirrors`), streaming-verifying each object and its Merkle closure inclusion against the pinned epoch root before atomic commit, with canonical SLSA/in-toto attestations.
- **Trained-dictionary framed compression:** Deterministically trains a shared token dictionary over Boot-207 binary snapshots (`trainCanonicalDict`, pinned by `dict_sha256`), applying LZ77 + canonical Huffman framing (`encodeCompressedCas` / `decodeCompressedCas`) while preserving pre-compression MSTG SHA-256 addressing and anti-zip-bomb fuzz hardening.
- **`K`-of-`N` quorum release trust & rollback gate:** Verifies release trust roots over sorted unique signer IDs (failing closed on unsorted order `s18-order`, duplicate replay `s18-dup`, unknown member `s18-member`, bad signature `s18-sig`, or insufficient quorum `s18-quorum`), propagating signed CRLs across offline replicas with a zero-downgrade rollback gate.

[^1]: Content-addressed compilation & identity separation design: `src:docs/architecture/CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md` and `src:docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md`.
[^2]: `H_sig` implementation: `src:native-hs/ghcd/IncrementalChecker.hs` and `src:native-hs/mstg/PkgCasWriter.hs`.
[^3]: Pre-inlining Core `H_sem` hasher & summary cache: `src:native-hs/mstg/CoreSemHasher.hs` and `src:native-hs/mstg/CoreSemCache.hs`.
[^4]: Post-`MstgOpt` `H_mstg` & structural ADT hashing: `src:jvm/compiler/src/ghcjvm/compiler/cas/MstgSccHasher.java` and `src:jvm/compiler/src/ghcjvm/compiler/cas/TyConHasher.java`.
[^5]: Unit-wide `DeclSCC` graph & work-stealing driver: `src:native-hs/declscc/DeclSccGraph.hs` and `src:native-hs/declscc/WorkStealingDriver.hs`.
[^6]: Boot-207 qualification receipt & `DeclSCC 998/998` evidence: `src:docs/reports/cas-boot207-qualification.json` and `src:docs/reports/project-tracks.json`.
[^7]: `-j1 == -j8` reproducibility & multi-target CAS store: `src:native-hs/declscc/DeclSccReproWaves.hs`, `src:native-hs/declscc/DeclSccAbiCasStore.hs`, `src:native-hs/declscc/DeclSccTargets.hs`.
[^8]: Four-layer `ArtifactAbi` & reuse planner: `src:native-hs/mstg/ArtifactAbi.hs` and `src:native-hs/mstg/AbiReusePlanner.hs`.
[^9]: `.pkg-cas` v2 distributed CAS slices: `src:native-hs/mstg/PkgCasSlice15.hs`, `src:native-hs/mstg/PkgCasSlice16.hs`, `src:native-hs/mstg/PkgCasSlice17.hs`, `src:native-hs/mstg/PkgCasSlice18.hs`.
