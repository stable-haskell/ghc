# Pixel timeout stage profile (jvm-temurin/O2)

Sampled 12 `PASS -> FAIL:COMPILE_TIMEOUT` tests from facet run `matrix:18550f0b55:jvm-temurin:normal` against baseline `runtests:stock-ghc-9.14.1:normal`.

Cluster sizes: typecheck=135, codeGen=164

## Sample

- `typecheck/should_compile:T17343`
- `codeGen/should_compile:T23002`
- `typecheck/should_compile:tc159`
- `codeGen/should_compile:massive_array`
- `typecheck/should_fail:tcfail149`
- `codeGen/should_run:CCallConv`
- `typecheck/should_run:DefaultExceptionContext`
- `codeGen/should_run:CallConv`
- `typecheck/should_run:Defer01`
- `codeGen/should_run:CgStaticPointers`
- `typecheck/should_run:EtaExpandLevPoly`
- `codeGen/should_run:CgStaticPointersNoFullLazyness`

## Attribution: multi-module-suspect

- per-test deadline: 30s
- median stage A (frontend): 0.344
- median stage B (lowering/emission/verify): 0.984
- single-module pipeline total: 1.328
- cold-start share: 0.099
- in-JVM phase totals (s): admission=0.007, agree=0.000, binding-admission=1.242, codegen-compile=0.701, codegen-construct=0.113, compile=3.232, entry-merge=0.000, entry-record=0.000, manifest=0.031, module=2.124, opt-jstg=0.775, parse=0.290, read=0.016, total=4.004, write-jar=0.563
- multi-module frontend: ok (n=6, 0.485s)
- stage C toolchain: javac 0.588s, java-run 0.073s

- median single-module frontend 0.34s + lowering/emission/verify 0.98s = 1.33s wall
- stage-A scaling fit over real-corpus sizes: constant (linear R^2=0.292, quad R^2=0.654)
- cold java spawn 0.07s; every compile pays >=2 JVM/process starts (validator + lowering)
- stage-B scaling fit over real-corpus sizes: constant (linear R^2=0.078, quad R^2=0.082)
- one frontend invocation over 6 modules: 0.48s vs 2.30s summed singles (marginal 0.08s/module)
- single-module total 1.33s is 22.6x under the 30s per-test deadline: multi-module builds multiply cold starts; individual slow tests need per-test traces

## Stage timings per fixture

| test | kind | hs bytes | stage A s | stage B s | stage B status |
|---|---|---|---|---|---|
| `corpus:frontend/test/scope/ControlSameBA.hs` | corpus-standin | 548 | 0.768 | 0.419 | ok |
| `corpus:frontend/test/scope/ReproAlias.hs` | corpus-standin | 754 | 0.339 | 1.029 | ok |
| `corpus:conformance/stable/StableEval/StabEval.hs` | corpus-standin | 1274 | 0.307 | 1.16 | ok |
| `corpus:conformance/stable/StableCycle/D.hs` | corpus-standin | 691 | 0.344 | 0.584 | ok |
| `corpus:conformance/stable/StableSelf/StableSelf.hs` | corpus-standin | 1731 | 0.183 | 0.703 | ok |
| `corpus:frontend/src/GhcJvm/Frontend/Json.hs` | corpus-standin | 2130 | 0.362 | 0.984 | ok |

## Scaling fits (real-corpus sizes)

- stage_a_frontend: constant (n=6, linear R^2=0.292, quad R^2=0.654)
- stage_b_lowering: constant (n=6, linear R^2=0.078, quad R^2=0.082)

Timings are wall-clock medians of cold single-shot process spawns, matching the matrix's cold per-test compile route; reruns vary with machine load.
