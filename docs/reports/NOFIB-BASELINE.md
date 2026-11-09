# nofib Baseline: native GHC vs ghc-jvm

_Campaign: 2026-11-09T15:41:48Z UTC; speed=fast, forks=2, run-timeout=120.0s, compile-timeout=600.0s._

## Toolchain pins and provenance (INV-COMP-003)

| Property | Value |
| --- | --- |
| GHC source profile | The Glorious Glasgow Haskell Compilation System, version 9.8.4 (native_ghc_version=9.8.4) |
| nofib source | /nix/store/3d1h9cb34gh0l4cyw8mjs0yhvcs56das-ghc-9.10.3-raw-src/nofib |
| ghc-jvm frontend | /Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/frontend/bin/ghc-jvm-frontend (no --version surface; binary pinned) |
| Frontend GHC profile | stable-ghc-9.14 (ghc-9.14) |
| JSTG ABI | jstg-2.2-draft (Abi.java: jstg-2.2-draft) |
| RTS ABI | ghc-jvm-rts-0.4-draft, entry `ghcjvm.rts.JarMain`, native profile |
| JVM version | openjdk version "25.0.3" 2026-04-21 LTS |
| 64-bit machine model | jvm64 (host darwin-arm64; macOS-26.5.2-arm64-arm-64bit) |
| Pure/native platform profile | native (pure+ffm-darwin-aarch64; jdk-25) |
| SHA-256 `ghc_jvm_frontend` | `sha256:9d97cba96461b116b07f1d03f228f36ef6e57b27452dd63731b3c2e88787ec5a` |
| SHA-256 `ghc_jvm_compiler_jar` | `sha256:8e5666bb73c92ba281056062c4ebe17bb01c9dba53b8a165cd3bac50ee8fc0a3` |
| SHA-256 `ghc_jvm_rts_jar` | `sha256:173abc7e8f8b5d15565c7db4b0e410b2b8f39756f422d3a795bf10160fd301d3` |
| SHA-256 `compiler_classes_sha256` | `sha256:9d6780bb60af038b1167ff6cfc881219f7c9babb23e94367a9ed4f63ed59fd61` |
| SHA-256 `rts_classes_sha256` | `sha256:0d9f0f76b98283a7fbfc17bb76e03ff6ae5443d5304e1e23b1734970f84ef31b` |

Method: each benchmark compiles with native GHC `-O1` and with the warm `FullBackendDriver` pipeline (`ghc-jvm-frontend` `--jstg-out` + batch JSTG compile + `package_self_contained_jar`); both artifacts run inside `jvm_sandbox.launch` with `agent_env.sanitize_env()` (`-Xrs -Dghcjvm.reexec.granted=1 `--enable-native-access=ALL-UNNAMED -Xmx1g`), program args from `FAST_OPTS`/`NORM_OPTS` (+ non-RTS `PROG_ARGS` to both sides), `+RTS ... -RTS` segments to the native binary only (no GHC RTS flag surface exists on the JVM; the split is recorded per benchmark), and stdin fed from the speed-appropriate stdin file when the benchmark ships one. Each run executes with its cwd in the staged benchmark directory through a fork-free `cd && exec` wrapper, so benchmark-relative data paths resolve exactly as under nofib. Verdict `ok (byte-identical)` requires `status == 0 and ended is None` on both sides, `jvm_stdout == native_stdout`, and golden agreement when a speed-appropriate golden ships. Failures are recorded with exact blockers and never averaged in (INV-TEST-002).

## Summary by category

| Category | Discovered | Native compiled | JVM compiled | Admitted (both) | Passed `ok (byte-identical)` | Refused/failed (root cause) |
| --- | --- | --- | --- | --- | --- | --- |
| imaginary | 15 | 15 | 15 | 15 | 15 | 0: — |
| spectral | 60 | 59 | 58 | 58 | 57 | 3: jvm-compile-failed x1, jvm-run-failed x1, native-compile-failed x1 |
| shootout | 8 | 8 | 8 | 8 | 5 | 3: jvm-run-failed x3 |
| real | 35 | 28 | 28 | 28 | 24 | 11: jvm-run-failed x4, native-compile-failed x7 |

Total: 101/118 benchmarks `ok (byte-identical)`.

## Per-benchmark results

| Benchmark | Category | Args/mode | Native compile (s) | JVM compile (s) | Native runtime (ms) | JVM runtime (ms) | JVM/Native | Stdout bytes | Status |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| bernouilli | imaginary | fast_opts: 60 | 0.98 | 1.88 | 279.0 | 4101.4 | 14.70x | 10000 | ok (byte-identical) |
| digits-of-e1 | imaginary | fast_opts: 50 | 0.71 | 1.51 | 277.8 | 3771.8 | 13.58x | 2000 | ok (byte-identical) |
| digits-of-e2 | imaginary | fast_opts: 90 | 0.72 | 1.16 | 268.3 | 3757.0 | 14.00x | 2000 | ok (byte-identical) |
| exp3_8 | imaginary | fast_opts: 8 | 0.53 | 0.76 | 290.4 | 2315.9 | 7.97x | 5 | ok (byte-identical) |
| gen_regexps | imaginary | fast_opts: [a-j][a-j][a-j][0-9] | 0.61 | 0.99 | 315.3 | 4793.7 | 15.20x | 10500 | ok (byte-identical) |
| integrate | imaginary | fast_opts: False 100000 | 0.49 | 1.15 | 423.8 | 5231.4 | 12.34x | 152 | ok (byte-identical) |
| kahan | imaginary | fast_opts: 150000 | 0.43 | 0.91 | 291.4 | 2713.2 | 9.31x | 0 | ok (byte-identical) |
| paraffins | imaginary | fast_opts: 11 | 0.71 | 0.97 | 267.0 | 3840.3 | 14.38x | 119000 | ok (byte-identical) |
| primes | imaginary | fast_opts: 400 | 0.51 | 0.86 | 283.6 | 4455.0 | 15.71x | 500 | ok (byte-identical) |
| queens | imaginary | fast_opts: 12 | 0.51 | 0.90 | 546.4 | 7400.3 | 13.54x | 6 | ok (byte-identical) |
| rfib | imaginary | fast_opts: 35 | 0.47 | 0.85 | 280.5 | 2359.2 | 8.41x | 12 | ok (byte-identical) |
| tak | imaginary | fast_opts: 31 16 8 | 0.41 | 0.71 | 272.7 | 2385.3 | 8.75x | 3 | ok (byte-identical) |
| wheel-sieve1 | imaginary | fast_opts: 3000 | 0.45 | 0.73 | 286.3 | 2967.8 | 10.37x | 600 | ok (byte-identical) |
| wheel-sieve2 | imaginary | fast_opts: 700 [+RTS -M300m -RTS (native only)] | 0.50 | 0.77 | 336.8 | 3250.0 | 9.65x | 500 | ok (byte-identical) |
| x2n1 | imaginary | fast_opts: 1000000 | 0.42 | 0.70 | 304.2 | 1618.5 | 5.32x | 8 | ok (byte-identical) |
| anna | real | none:  <anna.faststdin | 5.57 | 8.25 | 307.2 | 4469.2 | 14.55x | 2000 | ok (byte-identical) |
| ben-raytrace | real | fast_opts: 48 | 1.81 | — | — | — | — | None | blocked: compile-failed |
| bspt | real | fast_opts: 2500 <bspt.stdin | 2.76 | 4.99 | 425.5 | 5424.8 | 12.75x | 50000 | ok (byte-identical) |
| cacheprof | real | none:  <cacheprof.faststdin | 1.78 | 2.87 | 249.2 | 5001.2 | 20.07x | 0 | ok (byte-identical) |
| compress | real | none:  <compress.faststdin | 0.80 | 1.18 | 280.7 | 4682.9 | 16.68x | 4038 | ok (byte-identical) |
| compress2 | real | none:  <compress2.faststdin | 1.09 | 1.64 | 272.4 | 3326.0 | 12.21x | 10126 | ok (byte-identical) |
| eff/CS | real | none: | 0.64 | 1.04 | 631.0 | 23458.9 | 37.18x | 3 | blocked: jvm-run-failed |
| eff/CSD | real | none: | 0.67 | 1.59 | 567.2 | 27230.9 | 48.01x | 4 | blocked: jvm-run-failed |
| eff/FS | real | none: | 0.70 | 1.37 | 480.3 | 23114.9 | 48.13x | 3 | blocked: jvm-run-failed |
| eff/S | real | none: | 0.47 | 0.75 | 561.0 | 2384.2 | 4.25x | 2 | ok (byte-identical) |
| eff/VS | real | none: | 0.59 | 0.89 | 641.3 | 27126.3 | 42.30x | 3 | ok (byte-identical) |
| eff/VSD | real | none: | 3.53 | 2.14 | 272.6 | 4055.2 | 14.88x | 4 | ok (byte-identical) |
| eff/VSM | real | none: | 1.11 | 2.13 | 1082.3 | 864.5 | 0.80x | 4 | blocked: jvm-run-failed |
| fem | real | fast_opts: 20 <fem.stdin | 8.84 | 8.77 | 571.7 | 6293.4 | 11.01x | 0 | ok (byte-identical) |
| fluid | real | fast_opts: 35 <fluid.stdin | 3.68 | 4.95 | 258.1 | 5213.8 | 20.20x | 0 | ok (byte-identical) |
| fulsom | real | fast_opts: 4 | 2.14 | 3.13 | 268.3 | 3796.6 | 14.15x | 20000 | ok (byte-identical) |
| gamteb | real | fast_opts: 100 | 1.76 | 2.91 | 282.2 | 5481.9 | 19.42x | 4200 | ok (byte-identical) |
| gg | real | fast_opts: 150 <gg.faststdin | 1.94 | 2.91 | 253.0 | 4281.4 | 16.92x | 3000 | ok (byte-identical) |
| grep | real | fast_opts: 100 .*:..* <grep.faststdin | 1.02 | 2.19 | 479.6 | 5434.0 | 11.33x | 2000 | ok (byte-identical) |
| hidden | real | fast_opts: runtime_files/houses.plate [+RTS -K1m -RTS (native only)] <hidden.stdin | 3.26 | 4.39 | 360.0 | 5699.9 | 15.83x | 0 | ok (byte-identical) |
| hpg | real | fast_opts: -nt 8 -dt 4 -nv 10 -dv 6 -de 6 | 1.61 | — | — | — | — | None | blocked: compile-failed |
| infer | real | none:  <infer.faststdin | 1.86 | 3.07 | 282.5 | 4114.1 | 14.56x | 4200 | ok (byte-identical) |
| lift | real | fast_opts: 400 | 2.04 | 2.73 | 589.7 | 4602.8 | 7.81x | 8400 | ok (byte-identical) |
| linear | real | fast_opts: 2 | 2.85 | 4.05 | 456.8 | 5899.9 | 12.92x | 4200 | ok (byte-identical) |
| maillist | real | fast_opts: runtime_files/fast | 0.11 | — | — | — | — | None | blocked: compile-failed |
| mkhprog | real | fast_opts: 350 <mkhprog.stdin | 0.25 | — | — | — | — | None | blocked: compile-failed |
| parser | real | none:  <parser.faststdin | 1.28 | 1.82 | 559.7 | 3596.8 | 6.43x | 10000 | ok (byte-identical) |
| pic | real | fast_opts: 200 18 | 1.27 | 1.94 | 394.4 | 3077.9 | 7.80x | 0 | ok (byte-identical) |
| prolog | real | none:  <prolog.faststdin | 1.09 | 1.82 | 417.6 | 4487.5 | 10.75x | 4080 | ok (byte-identical) |
| reptile | real | none:  <reptile.faststdin | 2.75 | 3.66 | 386.9 | 3313.4 | 8.56x | 10500 | ok (byte-identical) |
| rsa | real | fast_opts: 100 <rsa.faststdin | 0.73 | 1.17 | 415.5 | 15449.1 | 37.18x | 1800 | ok (byte-identical) |
| scs | real | fast_opts: runtime_files/inverter 345 10n 2u 1 | 1.46 | 2.12 | 393.0 | 5533.6 | 14.08x | 7 | ok (byte-identical) |
| smallpt | real | fast_opts: hash 1 | 0.10 | — | — | — | — | None | blocked: compile-failed |
| symalg | real | none:  <symalg.faststdin | 0.87 | — | — | — | — | None | blocked: compile-failed |
| veritas | real | fast_opts: 400 <veritas.stdin | 5.38 | — | — | — | — | None | blocked: compile-failed |
| binary-trees | shootout | fast_opts: 15 11 | 0.50 | 0.76 | 743.7 | 3840.9 | 5.16x | 3270 | ok (byte-identical) |
| fannkuch-redux | shootout | fast_opts: 10 | 0.71 | 1.27 | 489.1 | 8616.3 | 17.62x | 27 | blocked: jvm-run-failed |
| fasta | shootout | fast_opts: 750000 | 0.90 | 1.46 | 377.9 | 861.3 | 2.28x | 7625077 | blocked: jvm-run-failed |
| k-nucleotide | shootout | fast_opts: 60000 <k-nucleotide.faststdin | 1.30 | 1.81 | 550.8 | 19435.7 | 35.29x | 248 | ok (byte-identical) |
| n-body | shootout | fast_opts: 500000 | 0.48 | 1.20 | 383.0 | 3125.2 | 8.16x | 26 | ok (byte-identical) |
| pidigits | shootout | fast_opts: 3500 | 0.56 | 0.93 | 394.3 | 7604.1 | 19.28x | 5842 | ok (byte-identical) |
| reverse-complement | shootout | fast_opts: 5000000 <reverse-complement.faststdin | 0.71 | 1.35 | 435.7 | — | — | 50833411 | blocked: jvm-run-failed |
| spectral-norm | shootout | fast_opts: 1500 | 0.57 | 1.01 | 427.8 | 4150.4 | 9.70x | 12 | ok (byte-identical) |
| ansi | spectral | fast_opts: 150 | 0.82 | 1.56 | 516.5 | 4053.8 | 7.85x | 54284 | ok (byte-identical) |
| atom | spectral | fast_opts: 1000 | 0.51 | 0.80 | 498.2 | 3923.4 | 7.87x | 11895 | ok (byte-identical) |
| awards | spectral | fast_opts: 2000 | 0.81 | 0.94 | 399.5 | 5357.3 | 13.41x | 604360 | ok (byte-identical) |
| banner | spectral | none:  <banner.stdin | 0.97 | 2.05 | 323.3 | 7045.7 | 21.79x | 4014500 | ok (byte-identical) |
| boyer | spectral | fast_opts: 2 | 0.93 | 1.85 | 479.6 | 5591.2 | 11.66x | 500 | ok (byte-identical) |
| boyer2 | spectral | fast_opts: 60 | 0.84 | 1.28 | 417.6 | 6174.7 | 14.79x | 1440 | ok (byte-identical) |
| calendar | spectral | fast_opts: 1993 1000 | 0.72 | 0.98 | 544.2 | 3698.3 | 6.80x | 5000 | ok (byte-identical) |
| cichelli | spectral | fast_opts: 6 | 1.01 | 1.62 | 480.0 | 7072.2 | 14.73x | 507 | ok (byte-identical) |
| circsim | spectral | fast_opts: 8 4 [+RTS -H30m -RTS (native only)] | 1.21 | 2.02 | 481.9 | 5654.0 | 11.73x | 7178 | ok (byte-identical) |
| clausify | spectral | fast_opts: 1 | 0.49 | 0.78 | 416.7 | 3889.1 | 9.33x | 402 | ok (byte-identical) |
| constraints | spectral | fast_opts: 6 | 0.55 | 0.88 | 733.9 | 7402.5 | 10.09x | 2400 | ok (byte-identical) |
| cryptarithm1 | spectral | fast_opts: 1 | 0.78 | 1.42 | 529.3 | 17132.0 | 32.36x | 24 | ok (byte-identical) |
| cryptarithm2 | spectral | fast_opts: 30 | 0.58 | 0.95 | 413.9 | 6104.4 | 14.75x | 2100 | ok (byte-identical) |
| cse | spectral | fast_opts: 30000 | 0.59 | 0.95 | 392.3 | 4172.4 | 10.63x | 0 | ok (byte-identical) |
| dom-lt | spectral | fast_opts: ghc-examples.in 50 | 1.34 | — | 1357.0 | — | — | 7 | blocked: compile-failed |
| eliza | spectral | fast_opts: 1300 <eliza.stdin | 0.61 | 1.05 | 619.2 | 6507.2 | 10.51x | 4810 | ok (byte-identical) |
| exact-reals | spectral | fast_opts: 60 | 0.95 | 1.48 | 671.5 | 8976.2 | 13.37x | 43 | ok (byte-identical) |
| expert | spectral | fast_opts: 1000 <expert.stdin | 1.04 | 1.70 | 307.9 | 5468.6 | 17.76x | 4000 | ok (byte-identical) |
| fft2 | spectral | fast_opts: 70 | 1.02 | 1.70 | 499.2 | 5590.0 | 11.20x | 0 | ok (byte-identical) |
| fibheaps | spectral | fast_opts: 500 | 1.01 | 1.42 | 491.3 | 6430.0 | 13.09x | 0 | ok (byte-identical) |
| fish | spectral | fast_opts: 30 | 0.73 | 1.24 | 308.1 | 4199.9 | 13.63x | 0 | ok (byte-identical) |
| gcd | spectral | fast_opts: 400 | 0.72 | 0.97 | 302.9 | 3602.0 | 11.89x | 5 | ok (byte-identical) |
| hartel/comp_lab_zift | spectral | fast_opts: 2 | 0.91 | 1.48 | 376.6 | 4537.7 | 12.05x | 1200 | ok (byte-identical) |
| hartel/event | spectral | fast_opts: 10000 | 0.72 | 1.24 | 313.6 | 3931.9 | 12.54x | 1400 | ok (byte-identical) |
| hartel/fft | spectral | fast_opts: 1 | 0.79 | 1.73 | 297.4 | 3751.2 | 12.61x | 3600 | ok (byte-identical) |
| hartel/genfft | spectral | fast_opts: 3 | 0.86 | 1.21 | 307.0 | 4264.6 | 13.89x | 3600 | ok (byte-identical) |
| hartel/ida | spectral | fast_opts: 1500 2 | 0.89 | 1.36 | 311.1 | 4542.5 | 14.60x | 154500 | ok (byte-identical) |
| hartel/listcompr | spectral | fast_opts: 2000 | 0.77 | 1.24 | 307.0 | 4106.9 | 13.38x | 8 | ok (byte-identical) |
| hartel/listcopy | spectral | fast_opts: 2000 | 0.80 | 1.24 | 314.3 | 4253.6 | 13.53x | 8 | ok (byte-identical) |
| hartel/nucleic2 | spectral | fast_opts: 3 | 1.92 | 3.07 | 310.1 | 4205.5 | 13.56x | 0 | ok (byte-identical) |
| hartel/parstof | spectral | fast_opts: 1 | 1.91 | 2.70 | 436.0 | 6222.8 | 14.27x | 900 | ok (byte-identical) |
| hartel/sched | spectral | fast_opts: 200 10 | 0.80 | 1.35 | 311.5 | 3810.3 | 12.23x | 1200 | ok (byte-identical) |
| hartel/solid | spectral | fast_opts: 5 | 1.46 | 1.62 | 395.4 | 7087.0 | 17.93x | 7800 | ok (byte-identical) |
| hartel/transform | spectral | fast_opts: 300 | 1.62 | 2.40 | 328.7 | 5561.8 | 16.92x | 8 | ok (byte-identical) |
| hartel/typecheck | spectral | fast_opts: 500 | 0.92 | 1.46 | 316.1 | 4915.4 | 15.55x | 15 | ok (byte-identical) |
| hartel/wang | spectral | fast_opts: 25 | 0.67 | 1.17 | 284.2 | 3622.4 | 12.75x | 5500 | ok (byte-identical) |
| hartel/wave4main | spectral | fast_opts: 8 | 0.73 | 1.19 | 289.0 | 4346.1 | 15.04x | 5500 | ok (byte-identical) |
| integer | spectral | fast_opts: -2100000000 14000001 2100000000 | 0.65 | 1.03 | 304.6 | 4835.6 | 15.88x | 0 | ok (byte-identical) |
| knights | spectral | fast_opts: 8 1 | 1.26 | 2.29 | 482.7 | 12947.5 | 26.82x | 400 | ok (byte-identical) |
| lambda | spectral | fast_opts: 80 | 0.85 | 1.26 | 319.8 | 5425.7 | 16.96x | 1800 | ok (byte-identical) |
| last-piece | spectral | none: | 0.96 | 0.88 | 433.7 | 595.6 | 1.37x | 300 | blocked: jvm-run-failed |
| lcss | spectral | fast_opts: 1 2 60 30 31 90 | 0.52 | 0.90 | 286.5 | 4369.0 | 15.25x | 47500 | ok (byte-identical) |
| life | spectral | fast_opts: 15 | 0.62 | 1.04 | 274.1 | 3244.0 | 11.84x | 1000 | ok (byte-identical) |
| mandel | spectral | fast_opts: -2.0 -2.0 2.0 2.0 25 25 75 | 1.47 | 1.25 | 568.5 | 3751.9 | 6.60x | 0 | ok (byte-identical) |
| mandel2 | spectral | fast_opts: 2 | 0.75 | 1.26 | 260.8 | 2283.0 | 8.76x | 0 | ok (byte-identical) |
| mate | spectral | fast_opts: runtime_files/heathcote3.prob | 1.25 | 1.81 | 277.4 | 3405.8 | 12.28x | 435 | ok (byte-identical) |
| minimax | spectral | fast_opts: 180000 | 0.91 | 1.33 | 353.7 | 5714.1 | 16.16x | 0 | ok (byte-identical) |
| multiplier | spectral | fast_opts: 32 | 0.90 | 1.39 | 320.4 | 4384.8 | 13.69x | 132037 | ok (byte-identical) |
| para | spectral | fast_opts: 1 runtime_files/input-data | 0.78 | 1.57 | 662.1 | 3953.5 | 5.97x | 0 | ok (byte-identical) |
| power | spectral | fast_opts: 14 | 0.90 | 1.23 | 298.6 | 4245.1 | 14.22x | 0 | ok (byte-identical) |
| pretty | spectral | none: | 0.74 | 1.19 | 279.0 | 2046.7 | 7.33x | 343 | ok (byte-identical) |
| primetest | spectral | none:  <primetest.faststdin | 0.60 | 1.24 | 712.8 | 8587.8 | 12.05x | 65 | ok (byte-identical) |
| puzzle | spectral | fast_opts: 2 | 0.78 | 1.27 | 338.6 | 5513.3 | 16.28x | 0 | ok (byte-identical) |
| rewrite | spectral | fast_opts: 20000 | 0.83 | 1.20 | 380.5 | 5048.2 | 13.27x | 5 | ok (byte-identical) |
| scc | spectral | none: | 0.68 | 0.95 | 260.6 | 2078.5 | 7.98x | 24 | ok (byte-identical) |
| secretary | spectral | none: | 0.08 | — | — | — | — | None | blocked: compile-failed |
| simple | spectral | fast_opts: 1 | 3.48 | 4.86 | 357.0 | 7461.9 | 20.90x | 0 | ok (byte-identical) |
| sorting | spectral | fast_opts: 600 Main.hs | 0.91 | 2.39 | 318.4 | 6429.8 | 20.19x | 12600 | ok (byte-identical) |
| sphere | spectral | fast_opts: 30 | 0.77 | 1.67 | 392.7 | 4184.8 | 10.66x | 2000 | ok (byte-identical) |
| treejoin | spectral | fast_opts: runtime_files/1500.1 runtime_files/1500.2 | 0.62 | 1.02 | 369.8 | 4778.6 | 12.92x | 300 | ok (byte-identical) |

## Blocker detail (refused/failed benchmarks)

(First line only; full compiler/runtime notes live in `nofib-baseline.json` next to this report.)

- `ben-raytrace` (`blocked: compile-failed`): `native-compile-failed:`
- `eff/CS` (`blocked: jvm-run-failed`): `jvm-run-failed:status=1:ended=None`
- `eff/CSD` (`blocked: jvm-run-failed`): `jvm-run-failed:status=1:ended=None`
- `eff/FS` (`blocked: jvm-run-failed`): `jvm-run-failed:status=1:ended=None`
- `eff/VSM` (`blocked: jvm-run-failed`): `jvm-run-failed:status=3:ended=None`
- `hpg` (`blocked: compile-failed`): `native-compile-failed:`
- `maillist` (`blocked: compile-failed`): `native-compile-failed:`
- `mkhprog` (`blocked: compile-failed`): `native-compile-failed:`
- `smallpt` (`blocked: compile-failed`): `native-compile-failed:`
- `symalg` (`blocked: compile-failed`): `native-compile-failed:`
- `veritas` (`blocked: compile-failed`): `native-compile-failed:    Suggested fix: Please use spaces instead.`
- `fannkuch-redux` (`blocked: jvm-run-failed`): `jvm-run-failed:status=4:ended=None`
- `fasta` (`blocked: jvm-run-failed`): `jvm-run-failed:status=3:ended=None`
- `reverse-complement` (`blocked: jvm-run-failed`): `jvm-run-failed:fork=0:status=4:ended=None`
- `dom-lt` (`blocked: compile-failed`): `jvm-compile-failed:batch driver refused: io-error: prune: reachable binding is missing: {"entity":"binding","module":"Main","name":"$lit6120646f2073746174656d656e74","ns":"v","unit":"main"}`
- `last-piece` (`blocked: jvm-run-failed`): `jvm-run-failed:status=3:ended=None`
- `secretary` (`blocked: compile-failed`): `native-compile-failed:`

## Reproduce

```
nix develop -c python3 scripts/run_nofib.py --speed fast --forks 2
```
