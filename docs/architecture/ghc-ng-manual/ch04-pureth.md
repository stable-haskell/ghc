In stock GHC, Template Haskell (`-XTemplateHaskell`) requires either linking dynamic host libraries (`-dynamic-too`) or spawning an external `iserv` subprocess over a binary pipe tied to exact GHC and `.so`/`.dylib` ABI layouts. Cross-compilation breaks when the target cannot run host `iserv`, incremental builds suffer from opaque `qRunIO` side effects, and sandboxing untrusted packages is impractical.

`ghc-ng` replaces `iserv` on all pure splices and deriving macros with **`PureTH`** — a hermetic, IO-free, in-process Template Haskell evaluator running on the deterministic `BCOv2` bytecode engine.

### 4.1 In-Process Evaluation on `BCOv2` (Zero `iserv`)

Instead of compiling splice dependencies to native `.dyn_o` for an external `iserv` process, `PureTH` evaluates splices directly inside the compiler or `ghcd` daemon[^1]:

- **Minimal splice cone extraction:** `spliceCone` computes the exact transitive `DeclSCC` cone required by a top-level `$(...)` or typed `$$(...)` splice — never forcing whole-module compilation of unrelated siblings.
- **Target-independent `BCOv2` execution:** `PureThAst` and `PureThBcoV2Eval` lower the splice cone onto the fuel-bounded (`ecFuel`) deterministic bytecode interpreter `BCOv2`. Because `BCOv2` runs in-process over canonical IR values, the exact same splice executes identically whether targeting `temurin-jar`, `graal-jar`, `ghc-ng-ncg`, `ghc-ng-llvm`, CoreCLR 10, or WasmGC.
- **Wave 1b staging in `ghcd`:** During incremental compilation and LSP editing, top-level splices evaluate against Wave-1-sealed headers, materialize synthesized `TyCon`/`Instance`/value declarations, and re-seal Wave 1 within a bounded fixpoint limit (`[Design Spec: default 3 rounds]`) before Wave 2 value typechecking begins.[^2]

### 4.2 Fail-Closed Hermetic Impurity Gate

Reproducibility and speculative IDE/agent evaluation require a strict boundary between pure metaprogramming and arbitrary host I/O. `PureThImpurityGate`[^3] enforces purity both **statically** (AST walk over `Exp`/`Dec`/`Pat`/`Type` and quote bodies) and **dynamically** (`checkEvalTrace` over primops and services observed on `BCOv2`):

- **Allowed pure `Q` operations:** AST construction (`Exp`, `Dec`, `Type`, `Pat`), deterministic fresh name generation (`newName` seeded from the splice's `DeclSCC` address), pure reification (`reify`, `reifyInstances`, `reifyFixity`, `reifyConStrictness`) against sealed Wave-1 headers, and deterministic deriving macros (`deriveJSONWith`, `makeLenses`, `makePrisms`, `makeClassy`).[^4]
- **Refused impure categories (15 explicit `ImpurityCategory` constructors, fail-closed):** `CatRunIO`, `CatFileIO`, `CatDirIO`, `CatEnvIO`, `CatClockIO`, `CatNetworkIO`, `CatProcessIO`, `CatForeignPtr`, `CatStorable`, `CatWordSizeProbe`, `CatEndiannessProbe`, `CatSystemInfo`, `CatForeignImport`, `CatIservRpc`, and `CatUnsafePerform`. Any violation fails closed with a structured `ImpurityDiagnosis` carrying `(line, col, category, symbol, remediation)`.
- **Explicit IO-TH boundary:** Legacy packages requiring `runIO` (such as `file-embed` or git-rev probes) are isolated behind an explicit, auditable IO-TH fallback rather than weakening hermetic caching for purely syntactic splices (`[Design Estimate: 95%+ of ecosystem TH splices, e.g. aeson/lens deriving]`).

### 4.3 Content-Addressed Splice Caching

Because `PureTH` splices are pure functions of their AST and reified environment, `PureThCasCache`[^5] keys `SpliceCache` by a pair of hex SHA-256 digests (`CasKey`, computed via `MstgCasHasher.hashRaw`):

```haskell
data CasKey = CasKey
  { ckExprHash :: String  -- hex SHA-256 of canonical renderExp e
  , ckEnvHash  :: String  -- hex SHA-256 of canonical renderEnv (sliceEnv e env)
  }
```

- **Scoped environment slicing (`sliceEnv`):** Restricts `ReifyEnv` strictly to `TyCon`s, classes, variables, and data constructors mentioned in the splice expression. Editing comments, formatting, or unrelated declarations outside `spliceCone` leaves both `ckExprHash` and `ckEnvHash` unchanged (`[Design Target: sub-millisecond cache hit]`).
- **Cross-target sharing:** Because `CasKey` is independent of target ABI, a splice expanded during a `ghc-ng-ncg` build hits the same cache entry when cross-compiling to `temurin-jar`, CoreCLR 10, or WasmGC.
- **IDE & Agent safety:** In `ghcd --lsp` and `ghcd --mcp`, speculative agent patches run through `PureThImpurityGate` with zero disk writes (`0 B` overlay policy), preventing unreviewed splices from mutating the workspace.

[^1]: PureTH AST, `BCOv2` evaluator, cross-target driver, and splice cone: `src:native-hs/mstg/PureThAst.hs`, `src:native-hs/mstg/PureThBcoV2Eval.hs`, `src:native-hs/mstg/PureThCrossTarget.hs`, `src:native-hs/codegen/BcoV2Interp.hs`, `src:native-hs/declscc/DeclSccGraph.hs`.
[^2]: Wave 1b staging design specification: `src:docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md`.
[^3]: Static + dynamic fail-closed impurity gate: `src:native-hs/mstg/PureThImpurityGate.hs`.
[^4]: PureTH corpus qualification receipt: `src:docs/reports/pureth-corpus-qualification.json`.
[^5]: Content-addressed splice cache: `src:native-hs/mstg/PureThCasCache.hs`.
