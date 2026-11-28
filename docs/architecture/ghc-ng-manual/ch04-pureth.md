In stock GHC, Template Haskell (`-XTemplateHaskell`) requires either linking the compiler against dynamic host libraries (`-dynamic-too`) or spawning an external interpreter subprocess (`iserv` / `ghc-iserv`) over a fragile binary serialization pipe tied to exact GHC and `.so`/`.dylib` ABI layouts. Cross-compilation breaks whenever the target cannot execute host `iserv` binaries, incremental builds suffer from opaque `qRunIO` side effects, and sandboxing untrusted packages is nearly impossible.

`ghc-ng` solves this with **`PureTH`** — a hermetic, IO-free, in-process Template Haskell evaluator running on the deterministic `BCOv2` bytecode engine, eliminating `iserv` on all pure splices and deriving macros across every target backend.

### 4.1 In-Process Evaluation on `BCOv2` (Zero `iserv`)

Rather than compiling splice dependencies to native `.dyn_o` and executing them in an external `iserv` process, `PureTH` evaluates splices directly inside the compiler/daemon process:

- **Minimal splice cone extraction:** `src:native-hs/declscc/DeclSccGraph.hs` (`spliceCone`) computes the exact transitive `DeclSCC` cone required by a top-level `$(...)` or typed `$$(...)` splice — never forcing whole-module compilation of unrelated siblings.
- **Target-independent `BCOv2` execution:** `src:native-hs/mstg/PureThAst.hs` and `src:native-hs/mstg/PureThBcoV2Eval.hs` lower the splice cone onto the deterministic bytecode interpreter `src:native-hs/codegen/BcoV2Interp.hs`. Because `BCOv2` runs in-process over canonical `MSTG`/Core values, the exact same splice executes identically whether the target backend is `temurin-jar`, `graal-jar`, `ghc-ng-ncg`, `ghc-ng-llvm`, CoreCLR 10, or WasmGC (`src:native-hs/mstg/PureThCrossTarget.hs`).
- **Wave 1b staging in `ghcd`:** During incremental compilation and LSP editing (`src:docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md` §3.2), top-level splices evaluate against Wave-1-sealed headers, materialize synthesized `TyCon`/`Instance`/value declarations, and re-seal Wave 1 within a bounded fuel limit (default 3 rounds) before Wave 2 value typechecking starts.

### 4.2 Fail-Closed Hermetic Impurity Gate (`PureThImpurityGate`)

Reproducibility (`I-063`) and speculative agent/IDE evaluation require a strict mathematical boundary between pure metaprogramming and arbitrary host I/O. `src:native-hs/mstg/PureThImpurityGate.hs` enforces a fail-closed purity contract before any splice executes on the `PureTH` fast path:

- **Allowed pure `Q` operations:** AST construction (`Exp`, `Dec`, `Type`, `Pat`), fresh name generation (`newName`, deterministically seeded from the splice's `DeclSCC` address), pure reification (`reify`, `reifyInstances`, `reifyFixity`, `reifyConStrictness`) against the sealed Wave-1 environment, and deterministic deriving helpers (`deriveJSONWith`, `makeLenses`, `makePrisms`, `makeClassy`, verified in `src:docs/reports/pureth-corpus-qualification.json`).
- **Refused impure operations (fail-closed):** `runIO`, `qAddDependentFile` reading arbitrary host paths, `unsafePerformIO` escapes, unapproved `foreign import` calls, environment variable probes, and wall-clock/randomness reads. Any splice touching these primitives is rejected deterministically with a structured diagnostic naming the offending splice span and capability.
- **Explicit IO-TH boundary:** Legacy packages that genuinely require `runIO` (e.g., `file-embed` reading build assets or git-rev probes) are isolated behind an explicit, auditable IO-TH fallback boundary rather than silently weakening hermetic caching for the 95%+ of splices (such as `aeson`, `lens`, `singletons`-style deriving) that are purely syntactic.

### 4.3 Content-Addressed Splice Caching (`PureThCasCache`)

Because `PureTH` splices are pure functions of their AST and reified type environment, `src:native-hs/mstg/PureThCasCache.hs` caches expanded declarations in the CAS keyed strictly by:

```text
PureThKey = SHA-256("PURETH-v1" || spliceExpr_H_sem || reifiedEnv_H_sem)
```

- **Zero redundant re-expansion:** Editing comments, formatting, or unrelated declarations outside `spliceCone` leaves both `spliceExpr_H_sem` and `reifiedEnv_H_sem` unchanged, serving cached splice output in sub-millisecond time.
- **Cross-target sharing:** Because `PureThKey` is independent of target ABI, a splice expanded during a `ghc-ng-ncg` build hits the exact same cache entry when cross-compiling to `temurin-jar`, CoreCLR 10, or WasmGC.
- **IDE & Agent safety:** In `ghcd --lsp` and `ghcd --mcp`, speculative agent patches automatically run through `PureThImpurityGate` with zero disk writes (`0 B` overlay policy), guaranteeing an unreviewed splice can never mutate the workspace or exfiltrate credentials.
