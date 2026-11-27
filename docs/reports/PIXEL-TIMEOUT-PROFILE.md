# Pixel timeout stage profile (jvm-temurin/O2)

Sampled 8 `PASS -> FAIL:COMPILE_TIMEOUT` tests from facet run `matrix:f57e700085:jvm-temurin:O2` against baseline `runtests:stock-ghc-9.14.1:normal`.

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

## Attribution: multi-module-suspect

- per-test deadline: 30s
- median stage A (frontend): 1.143
- median stage B (lowering/emission/verify): 4.074
- single-module pipeline total: 5.217
- cold-start share: 0.067
- in-JVM phase totals (s): admission=0.019, agree=0.000, binding-admission=7.334, codegen-compile=2.650, codegen-construct=0.305, compile=19.502, entry-merge=0.000, entry-record=0.000, manifest=0.087, module=10.729, opt-jstg=6.727, parse=1.782, read=0.086, total=21.737, write-jar=1.518
- multi-module frontend: ok (n=6, 2.454s)
- stage C toolchain: javac 3.792s, java-run 0.329s

- median single-module frontend 1.14s + lowering/emission/verify 4.07s = 5.22s wall
- stage-A scaling fit over real-corpus sizes: quadratic (linear R^2=0.135, quad R^2=0.925)
- cold java spawn 0.18s; every compile pays >=2 JVM/process starts (validator + lowering)
- stage-B scaling fit over real-corpus sizes: linear (linear R^2=0.692, quad R^2=0.731)
- one frontend invocation over 6 modules: 2.45s vs 6.41s summed singles (marginal 0.41s/module)
- single-module total 5.22s is 5.8x under the 30s per-test deadline: multi-module builds multiply cold starts; individual slow tests need per-test traces

## Stage timings per fixture

| test | kind | hs bytes | stage A s | stage B s | stage B status |
|---|---|---|---|---|---|
| `corpus:frontend/test/scope/ControlSameBA.hs` | corpus-standin | 548 | 1.212 | 0.931 | ok |
| `corpus:frontend/test/scope/ReproAlias.hs` | corpus-standin | 754 | 0.802 | 4.074 | ok |
| `corpus:conformance/stable/StableEval/StabEval.hs` | corpus-standin | 1274 | 0.676 | 3.603 | ok |
| `corpus:conformance/stable/StableCycle/D.hs` | corpus-standin | 691 | 1.143 | 2.052 | ok |
| `corpus:conformance/stable/StableSelf/StableSelf.hs` | corpus-standin | 1731 | 0.798 | 5.336 | ok |
| `corpus:frontend/src/GhcJvm/Frontend/Json.hs` | corpus-standin | 2130 | 1.783 | 7.946 | ok |

## Scaling fits (real-corpus sizes)

- stage_a_frontend: quadratic (n=6, linear R^2=0.135, quad R^2=0.925)
- stage_b_lowering: linear (n=6, linear R^2=0.692, quad R^2=0.731)

Timings are wall-clock medians of cold single-shot process spawns, matching the matrix's cold per-test compile route; reruns vary with machine load.
