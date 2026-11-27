# Pixel timeout stage profile (jvm-temurin/O2)

Sampled 10 `PASS -> FAIL:COMPILE_TIMEOUT` tests from facet run `matrix:f57e700085:jvm-temurin:O2` against baseline `runtests:stock-ghc-9.14.1:normal`.

Cluster sizes: codeGen=161, typecheck=135, numeric=66, rts=8

## Sample

- `codeGen/should_run:CCallConv`
- `typecheck/should_compile:T17343`
- `numeric/should_run:CarryOverflow`
- `rts/T13287:T13287`
- `codeGen/should_run:CallConv`
- `typecheck/should_compile:tc159`
- `numeric/should_run:FloatFnInverses`
- `rts/continuations:T23513`
- `codeGen/should_run:CgStaticPointers`
- `typecheck/should_fail:tcfail149`

## Attribution: mixed

- per-test deadline: 30s
- median stage A (frontend): 3.06
- median stage B (lowering/emission/verify): 9.343
- single-module pipeline total: 12.403
- cold-start share: 0.138
- in-JVM phase totals (s): admission=0.058, agree=0.000, binding-admission=16.623, codegen-compile=7.097, codegen-construct=0.914, compile=42.165, entry-merge=0.040, entry-record=0.000, manifest=0.534, module=26.058, opt-jstg=11.555, parse=3.675, read=0.317, total=45.537, write-jar=2.130
- multi-module frontend: ok (n=6, 4.847s)
- stage C toolchain: javac 2.426s, java-run 0.194s

- median single-module frontend 3.06s + lowering/emission/verify 9.34s = 12.40s wall
- stage-A scaling fit over real-corpus sizes: constant (linear R^2=0.098, quad R^2=0.258)
- cold java spawn 0.85s; every compile pays >=2 JVM/process starts (validator + lowering)
- stage-B scaling fit over real-corpus sizes: constant (linear R^2=0.017, quad R^2=0.171)
- one frontend invocation over 6 modules: 4.85s vs 19.89s summed singles (marginal 0.81s/module)
- single-module total 12.40s is 2.4x under the 30s per-test deadline: multi-module builds multiply cold starts; individual slow tests need per-test traces

## Stage timings per fixture

| test | kind | hs bytes | stage A s | stage B s | stage B status |
|---|---|---|---|---|---|
| `corpus:frontend/test/scope/ControlSameBA.hs` | corpus-standin | 548 | 3.06 | 5.572 | ok |
| `corpus:frontend/test/scope/ReproAlias.hs` | corpus-standin | 754 | 2.604 | 10.37 | ok |
| `corpus:conformance/stable/StableEval/StabEval.hs` | corpus-standin | 1274 | 5.0 | 9.343 | ok |
| `corpus:conformance/stable/StableCycle/D.hs` | corpus-standin | 691 | 4.377 | 6.828 | ok |
| `corpus:conformance/stable/StableSelf/StableSelf.hs` | corpus-standin | 1731 | 2.147 | 11.005 | ok |
| `corpus:frontend/src/GhcJvm/Frontend/Json.hs` | corpus-standin | 2130 | 2.705 | 8.905 | ok |

## Scaling fits (real-corpus sizes)

- stage_a_frontend: constant (n=6, linear R^2=0.098, quad R^2=0.258)
- stage_b_lowering: constant (n=6, linear R^2=0.017, quad R^2=0.171)

Timings are wall-clock medians of cold single-shot process spawns, matching the matrix's cold per-test compile route; reruns vary with machine load.
