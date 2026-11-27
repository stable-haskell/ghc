# Pixel timeout stage profile (jvm-temurin/O2)

Sampled 8 `PASS -> FAIL:COMPILE_TIMEOUT` tests from facet run `matrix:f57e700085:jvm-temurin:O2` against baseline `runtests:stock-ghc-9.14.1:normal`.

Cluster sizes: codeGen=161, numeric=66

## Sample

- `codeGen/should_run:CCallConv`
- `numeric/should_run:CarryOverflow`
- `codeGen/should_run:CallConv`
- `numeric/should_run:FloatFnInverses`
- `codeGen/should_run:CgStaticPointers`
- `numeric/should_run:IntegerToFloat`
- `codeGen/should_run:CgStaticPointersNoFullLazyness`
- `numeric/should_run:NumDecimals`

## Attribution: multi-module-suspect

- per-test deadline: 30s
- median stage A (frontend): 0.465
- median stage B (lowering/emission/verify): 1.052
- single-module pipeline total: 1.517
- cold-start share: 0.107
- in-JVM phase totals (s): admission=0.014, agree=0.000, binding-admission=1.636, codegen-compile=1.189, codegen-construct=0.165, compile=4.600, entry-merge=0.000, entry-record=0.001, manifest=0.024, module=3.058, opt-jstg=1.118, parse=0.325, read=0.016, total=5.630, write-jar=0.901
- multi-module frontend: ok (n=6, 0.993s)
- stage C toolchain: javac 0.934s, java-run 0.06s

- median single-module frontend 0.47s + lowering/emission/verify 1.05s = 1.52s wall
- stage-A scaling fit over real-corpus sizes: constant (linear R^2=0.145, quad R^2=0.456)
- cold java spawn 0.08s; every compile pays >=2 JVM/process starts (validator + lowering)
- stage-B scaling fit over real-corpus sizes: linear (linear R^2=0.538, quad R^2=0.786)
- one frontend invocation over 6 modules: 0.99s vs 3.62s summed singles (marginal 0.17s/module)
- single-module total 1.52s is 19.8x under the 30s per-test deadline: multi-module builds multiply cold starts; individual slow tests need per-test traces

## Stage timings per fixture

| test | kind | hs bytes | stage A s | stage B s | stage B status |
|---|---|---|---|---|---|
| `corpus:frontend/test/scope/ControlSameBA.hs` | corpus-standin | 548 | 1.724 | 0.743 | ok |
| `corpus:frontend/test/scope/ReproAlias.hs` | corpus-standin | 754 | 0.465 | 1.035 | ok |
| `corpus:conformance/stable/StableEval/StabEval.hs` | corpus-standin | 1274 | 0.214 | 1.052 | ok |
| `corpus:conformance/stable/StableCycle/D.hs` | corpus-standin | 691 | 0.246 | 0.974 | ok |
| `corpus:conformance/stable/StableSelf/StableSelf.hs` | corpus-standin | 1731 | 0.463 | 1.395 | ok |
| `corpus:frontend/src/GhcJvm/Frontend/Json.hs` | corpus-standin | 2130 | 0.504 | 1.457 | ok |

## Scaling fits (real-corpus sizes)

- stage_a_frontend: constant (n=6, linear R^2=0.145, quad R^2=0.456)
- stage_b_lowering: linear (n=6, linear R^2=0.538, quad R^2=0.786)

Timings are wall-clock medians of cold single-shot process spawns, matching the matrix's cold per-test compile route; reruns vary with machine load.
