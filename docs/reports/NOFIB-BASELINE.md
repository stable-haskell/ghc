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
| bernouilli | imaginary | fast_opts: 60 | 1.01 | 1.70 | 288.8 | 6031.0 | 20.88x | 10000 | ok (byte-identical) |
| digits-of-e1 | imaginary | fast_opts: 50 | 0.71 | 1.51 | 277.8 | 3771.8 | 13.58x | 2000 | ok (byte-identical) |
| digits-of-e2 | imaginary | fast_opts: 90 | 0.72 | 1.16 | 268.3 | 3757.0 | 14.00x | 2000 | ok (byte-identical) |
| exp3_8 | imaginary | fast_opts: 8 | 0.80 | 1.35 | 342.5 | 3625.3 | 10.59x | 5 | ok (byte-identical) |
| gen_regexps | imaginary | fast_opts: [a-j][a-j][a-j][0-9] | 1.01 | 2.06 | 391.0 | 7093.5 | 18.14x | 10500 | ok (byte-identical) |
| integrate | imaginary | fast_opts: False 100000 | 0.77 | 2.02 | 288.4 | 8015.6 | 27.79x | 152 | ok (byte-identical) |
| kahan | imaginary | fast_opts: 150000 | 0.63 | 1.20 | 341.4 | 3798.5 | 11.13x | 0 | ok (byte-identical) |
| paraffins | imaginary | fast_opts: 11 | 0.87 | 1.46 | 253.5 | 4470.2 | 17.64x | 119000 | ok (byte-identical) |
| primes | imaginary | fast_opts: 400 | 0.66 | 1.87 | 467.1 | 7216.8 | 15.45x | 500 | ok (byte-identical) |
| queens | imaginary | fast_opts: 12 | 0.73 | 1.84 | 630.7 | 10496.8 | 16.64x | 6 | ok (byte-identical) |
| rfib | imaginary | fast_opts: 35 | 0.57 | 0.98 | 422.5 | 4965.1 | 11.75x | 12 | ok (byte-identical) |
| tak | imaginary | fast_opts: 31 16 8 | 0.98 | 1.95 | 493.0 | 5005.0 | 10.15x | 3 | ok (byte-identical) |
| wheel-sieve1 | imaginary | fast_opts: 3000 | 0.87 | 2.47 | 458.0 | 5620.3 | 12.27x | 600 | ok (byte-identical) |
| wheel-sieve2 | imaginary | fast_opts: 700 [+RTS -M300m -RTS (native only)] | 0.96 | 1.40 | 442.6 | 4924.8 | 11.13x | 500 | ok (byte-identical) |
| x2n1 | imaginary | fast_opts: 1000000 | 0.58 | 0.92 | 416.0 | 2746.9 | 6.60x | 8 | ok (byte-identical) |
| anna | real | none:  <anna.faststdin | 11.45 | 15.07 | 525.3 | 8262.9 | 15.73x | 2000 | ok (byte-identical) |
| ben-raytrace | real | fast_opts: 48 | 1.81 | — | — | — | — | None | blocked: compile-failed |
| bspt | real | fast_opts: 2500 <bspt.stdin | 2.76 | 4.99 | 425.5 | 5424.8 | 12.75x | 50000 | ok (byte-identical) |
| cacheprof | real | none:  <cacheprof.faststdin | 2.85 | 4.30 | 420.0 | 7156.9 | 17.04x | 0 | ok (byte-identical) |
| compress | real | none:  <compress.faststdin | 1.85 | 2.87 | 461.6 | 6285.4 | 13.62x | 4038 | ok (byte-identical) |
| compress2 | real | none:  <compress2.faststdin | 1.36 | 2.54 | 423.9 | 4545.5 | 10.72x | 10126 | ok (byte-identical) |
| eff/CS | real | none: | 0.64 | 1.04 | 631.0 | 23458.9 | 37.18x | 3 | blocked: jvm-run-failed |
| eff/CSD | real | none: | 0.67 | 1.59 | 567.2 | 27230.9 | 48.01x | 4 | blocked: jvm-run-failed |
| eff/FS | real | none: | 0.70 | 1.37 | 480.3 | 23114.9 | 48.13x | 3 | blocked: jvm-run-failed |
| eff/S | real | none: | 0.69 | 1.20 | 541.4 | 3016.8 | 5.57x | 2 | ok (byte-identical) |
| eff/VS | real | none: | 0.60 | 1.56 | 847.0 | 25341.4 | 29.92x | 3 | ok (byte-identical) |
| eff/VSD | real | none: | 0.87 | 1.78 | 318.9 | 3418.8 | 10.72x | 4 | ok (byte-identical) |
| eff/VSM | real | none: | 1.11 | 2.13 | 1082.3 | 864.5 | 0.80x | 4 | blocked: jvm-run-failed |
| fem | real | fast_opts: 20 <fem.stdin | 3.67 | 6.25 | 477.8 | 8825.4 | 18.47x | 0 | ok (byte-identical) |
| fluid | real | fast_opts: 35 <fluid.stdin | 4.82 | 7.51 | 315.4 | 6448.1 | 20.45x | 0 | ok (byte-identical) |
| fulsom | real | fast_opts: 4 | 3.58 | 4.79 | 337.3 | 4937.3 | 14.64x | 20000 | ok (byte-identical) |
| gamteb | real | fast_opts: 100 | 3.07 | 5.35 | 429.4 | 8142.2 | 18.96x | 4200 | ok (byte-identical) |
| gg | real | fast_opts: 150 <gg.faststdin | 3.49 | 5.17 | 355.7 | 6420.4 | 18.05x | 3000 | ok (byte-identical) |
| grep | real | fast_opts: 100 .*:..* <grep.faststdin | 1.02 | 2.19 | 479.6 | 5434.0 | 11.33x | 2000 | ok (byte-identical) |
| hidden | real | fast_opts: runtime_files/houses.plate [+RTS -K1m -RTS (native only)] <hidden.stdin | 3.26 | 4.39 | 360.0 | 5699.9 | 15.83x | 0 | ok (byte-identical) |
| hpg | real | fast_opts: -nt 8 -dt 4 -nv 10 -dv 6 -de 6 | 1.61 | — | — | — | — | None | blocked: compile-failed |
| infer | real | none:  <infer.faststdin | 2.84 | 4.94 | 320.4 | 5380.8 | 16.80x | 4200 | ok (byte-identical) |
| lift | real | fast_opts: 400 | 2.04 | 2.73 | 589.7 | 4602.8 | 7.81x | 8400 | ok (byte-identical) |
| linear | real | fast_opts: 2 | 2.85 | 4.05 | 456.8 | 5899.9 | 12.92x | 4200 | ok (byte-identical) |
| maillist | real | fast_opts: runtime_files/fast | 0.11 | — | — | — | — | None | blocked: compile-failed |
| mkhprog | real | fast_opts: 350 <mkhprog.stdin | 0.25 | — | — | — | — | None | blocked: compile-failed |
| parser | real | none:  <parser.faststdin | 1.71 | 2.48 | 264.3 | 4385.4 | 16.59x | 10000 | ok (byte-identical) |
| pic | real | fast_opts: 200 18 | 1.75 | 2.65 | 309.2 | 3491.6 | 11.29x | 0 | ok (byte-identical) |
| prolog | real | none:  <prolog.faststdin | 1.48 | 2.63 | 276.9 | 4821.6 | 17.41x | 4080 | ok (byte-identical) |
| reptile | real | none:  <reptile.faststdin | 2.93 | 4.87 | 305.2 | 3720.4 | 12.19x | 10500 | ok (byte-identical) |
| rsa | real | fast_opts: 100 <rsa.faststdin | 1.10 | 1.62 | 377.3 | 22718.9 | 60.21x | 1800 | ok (byte-identical) |
| scs | real | fast_opts: runtime_files/inverter 345 10n 2u 1 | 2.24 | 3.60 | 367.4 | 6630.3 | 18.05x | 7 | ok (byte-identical) |
| smallpt | real | fast_opts: hash 1 | 0.10 | — | — | — | — | None | blocked: compile-failed |
| symalg | real | none:  <symalg.faststdin | 0.87 | — | — | — | — | None | blocked: compile-failed |
| veritas | real | fast_opts: 400 <veritas.stdin | 5.38 | — | — | — | — | None | blocked: compile-failed |
| binary-trees | shootout | fast_opts: 15 11 | 0.70 | 1.43 | 303.4 | 4801.8 | 15.83x | 3270 | ok (byte-identical) |
| fannkuch-redux | shootout | fast_opts: 10 | 0.71 | 1.27 | 489.1 | 8616.3 | 17.62x | 27 | blocked: jvm-run-failed |
| fasta | shootout | fast_opts: 750000 | 0.90 | 1.46 | 377.9 | 861.3 | 2.28x | 7625077 | blocked: jvm-run-failed |
| k-nucleotide | shootout | fast_opts: 60000 <k-nucleotide.faststdin | 1.30 | 1.81 | 550.8 | 19435.7 | 35.29x | 248 | ok (byte-identical) |
| n-body | shootout | fast_opts: 500000 | 1.31 | 1.63 | 319.3 | 3331.6 | 10.43x | 26 | ok (byte-identical) |
| pidigits | shootout | fast_opts: 3500 | 0.52 | 0.89 | 289.2 | 7208.1 | 24.92x | 5842 | ok (byte-identical) |
| reverse-complement | shootout | fast_opts: 5000000 <reverse-complement.faststdin | 0.59 | 1.17 | 377.8 | — | — | 2541745 | blocked: jvm-run-failed |
| spectral-norm | shootout | fast_opts: 1500 | 0.51 | 1.63 | 294.3 | 3188.2 | 10.83x | 12 | ok (byte-identical) |
| ansi | spectral | fast_opts: 150 | 1.44 | 1.70 | 615.0 | 4852.0 | 7.89x | 54284 | ok (byte-identical) |
| atom | spectral | fast_opts: 1000 | 0.62 | 1.12 | 453.6 | 4413.1 | 9.73x | 11895 | ok (byte-identical) |
| awards | spectral | fast_opts: 2000 | 0.66 | 1.15 | 470.4 | 8214.9 | 17.46x | 604360 | ok (byte-identical) |
| banner | spectral | none:  <banner.stdin | 0.97 | 2.05 | 323.3 | 7045.7 | 21.79x | 4014500 | ok (byte-identical) |
| boyer | spectral | fast_opts: 2 | 0.93 | 1.85 | 479.6 | 5591.2 | 11.66x | 500 | ok (byte-identical) |
| boyer2 | spectral | fast_opts: 60 | 1.22 | 1.79 | 489.9 | 8160.3 | 16.66x | 1440 | ok (byte-identical) |
| calendar | spectral | fast_opts: 1993 1000 | 1.35 | 1.81 | 747.2 | 6007.8 | 8.04x | 5000 | ok (byte-identical) |
| cichelli | spectral | fast_opts: 6 | 1.01 | 1.62 | 480.0 | 7072.2 | 14.73x | 507 | ok (byte-identical) |
| circsim | spectral | fast_opts: 8 4 [+RTS -H30m -RTS (native only)] | 1.21 | 2.02 | 481.9 | 5654.0 | 11.73x | 7178 | ok (byte-identical) |
| clausify | spectral | fast_opts: 1 | 0.73 | 1.63 | 774.1 | 5421.7 | 7.00x | 402 | ok (byte-identical) |
| constraints | spectral | fast_opts: 6 | 0.75 | 1.66 | 905.2 | 10275.5 | 11.35x | 2400 | ok (byte-identical) |
| cryptarithm1 | spectral | fast_opts: 1 | 0.78 | 1.42 | 529.3 | 17132.0 | 32.36x | 24 | ok (byte-identical) |
| cryptarithm2 | spectral | fast_opts: 30 | 0.73 | 1.47 | 451.6 | 8368.8 | 18.53x | 2100 | ok (byte-identical) |
| cse | spectral | fast_opts: 30000 | 0.84 | 1.43 | 482.9 | 5026.9 | 10.41x | 0 | ok (byte-identical) |
| dom-lt | spectral | fast_opts: ghc-examples.in 50 | 1.34 | — | 1357.0 | — | — | 7 | blocked: compile-failed |
| eliza | spectral | fast_opts: 1300 <eliza.stdin | 0.63 | 1.62 | 533.7 | 8394.9 | 15.73x | 4810 | ok (byte-identical) |
| exact-reals | spectral | fast_opts: 60 | 1.33 | 2.02 | 433.1 | 10028.4 | 23.15x | 43 | ok (byte-identical) |
| expert | spectral | fast_opts: 1000 <expert.stdin | 1.06 | 1.86 | 544.9 | 5990.5 | 10.99x | 4000 | ok (byte-identical) |
| fft2 | spectral | fast_opts: 70 | 1.02 | 1.70 | 499.2 | 5590.0 | 11.20x | 0 | ok (byte-identical) |
| fibheaps | spectral | fast_opts: 500 | 1.01 | 1.42 | 491.3 | 6430.0 | 13.09x | 0 | ok (byte-identical) |
| fish | spectral | fast_opts: 30 | 1.20 | 1.82 | 361.3 | 5427.6 | 15.02x | 0 | ok (byte-identical) |
| gcd | spectral | fast_opts: 400 | 0.63 | 1.14 | 317.8 | 4276.3 | 13.46x | 5 | ok (byte-identical) |
| hartel/comp_lab_zift | spectral | fast_opts: 2 | 1.15 | 2.11 | 351.7 | 5017.0 | 14.26x | 1200 | ok (byte-identical) |
| hartel/event | spectral | fast_opts: 10000 | 0.67 | 1.07 | 286.8 | 3813.9 | 13.30x | 1400 | ok (byte-identical) |
| hartel/fft | spectral | fast_opts: 1 | 0.79 | 1.33 | 300.2 | 3926.5 | 13.08x | 3600 | ok (byte-identical) |
| hartel/genfft | spectral | fast_opts: 3 | 0.91 | 1.48 | 314.2 | 5263.3 | 16.75x | 3600 | ok (byte-identical) |
| hartel/ida | spectral | fast_opts: 1500 2 | 0.81 | 1.58 | 416.1 | 6264.7 | 15.06x | 154500 | ok (byte-identical) |
| hartel/listcompr | spectral | fast_opts: 2000 | 1.00 | 1.67 | 324.3 | 5666.1 | 17.47x | 8 | ok (byte-identical) |
| hartel/listcopy | spectral | fast_opts: 2000 | 0.99 | 1.76 | 359.1 | 6426.1 | 17.89x | 8 | ok (byte-identical) |
| hartel/nucleic2 | spectral | fast_opts: 3 | 5.61 | 10.66 | 478.7 | 11980.6 | 25.02x | 0 | ok (byte-identical) |
| hartel/parstof | spectral | fast_opts: 1 | 1.91 | 2.70 | 436.0 | 6222.8 | 14.27x | 900 | ok (byte-identical) |
| hartel/sched | spectral | fast_opts: 200 10 | 0.81 | 1.05 | 294.5 | 3906.3 | 13.27x | 1200 | ok (byte-identical) |
| hartel/solid | spectral | fast_opts: 5 | 0.86 | 1.42 | 369.6 | 6640.7 | 17.97x | 7800 | ok (byte-identical) |
| hartel/transform | spectral | fast_opts: 300 | 1.40 | 2.12 | 306.6 | 4899.9 | 15.98x | 8 | ok (byte-identical) |
| hartel/typecheck | spectral | fast_opts: 500 | 0.88 | 1.51 | 328.7 | 5551.2 | 16.89x | 15 | ok (byte-identical) |
| hartel/wang | spectral | fast_opts: 25 | 1.37 | 1.90 | 345.9 | 4503.7 | 13.02x | 5500 | ok (byte-identical) |
| hartel/wave4main | spectral | fast_opts: 8 | 1.31 | 1.98 | 353.6 | 5972.1 | 16.89x | 5500 | ok (byte-identical) |
| integer | spectral | fast_opts: -2100000000 14000001 2100000000 | 0.80 | 1.27 | 304.9 | 5022.7 | 16.47x | 0 | ok (byte-identical) |
| knights | spectral | fast_opts: 8 1 | 1.26 | 2.29 | 482.7 | 12947.5 | 26.82x | 400 | ok (byte-identical) |
| lambda | spectral | fast_opts: 80 | 0.86 | 1.15 | 460.6 | 5356.5 | 11.63x | 1800 | ok (byte-identical) |
| last-piece | spectral | none: | 0.96 | 0.88 | 433.7 | 595.6 | 1.37x | 300 | blocked: jvm-run-failed |
| lcss | spectral | fast_opts: 1 2 60 30 31 90 | 0.53 | 0.90 | 354.8 | 4639.8 | 13.08x | 47500 | ok (byte-identical) |
| life | spectral | fast_opts: 15 | 0.58 | 0.90 | 262.6 | 2916.3 | 11.10x | 1000 | ok (byte-identical) |
| mandel | spectral | fast_opts: -2.0 -2.0 2.0 2.0 25 25 75 | 1.47 | 1.25 | 568.5 | 3751.9 | 6.60x | 0 | ok (byte-identical) |
| mandel2 | spectral | fast_opts: 2 | 1.08 | 2.12 | 373.1 | 2235.2 | 5.99x | 0 | ok (byte-identical) |
| mate | spectral | fast_opts: runtime_files/heathcote3.prob | 1.47 | 2.26 | 270.8 | 3416.0 | 12.61x | 435 | ok (byte-identical) |
| minimax | spectral | fast_opts: 180000 | 0.84 | 1.22 | 346.1 | 5439.2 | 15.72x | 0 | ok (byte-identical) |
| multiplier | spectral | fast_opts: 32 | 0.81 | 1.21 | 290.6 | 3870.2 | 13.32x | 132037 | ok (byte-identical) |
| para | spectral | fast_opts: 1 runtime_files/input-data | 0.78 | 1.57 | 662.1 | 3953.5 | 5.97x | 0 | ok (byte-identical) |
| power | spectral | fast_opts: 14 | 0.74 | 1.07 | 272.9 | 3771.0 | 13.82x | 0 | ok (byte-identical) |
| pretty | spectral | none: | 0.80 | 0.97 | 247.2 | 2116.9 | 8.57x | 343 | ok (byte-identical) |
| primetest | spectral | none:  <primetest.faststdin | 0.60 | 1.24 | 712.8 | 8587.8 | 12.05x | 65 | ok (byte-identical) |
| puzzle | spectral | fast_opts: 2 | 0.62 | 1.07 | 316.8 | 5516.8 | 17.41x | 0 | ok (byte-identical) |
| rewrite | spectral | fast_opts: 20000 | 0.83 | 1.20 | 380.5 | 5048.2 | 13.27x | 5 | ok (byte-identical) |
| scc | spectral | none: | 0.69 | 0.96 | 476.5 | 2025.2 | 4.25x | 24 | ok (byte-identical) |
| secretary | spectral | none: | 0.08 | — | — | — | — | None | blocked: compile-failed |
| simple | spectral | fast_opts: 1 | 3.48 | 4.86 | 357.0 | 7461.9 | 20.90x | 0 | ok (byte-identical) |
| sorting | spectral | fast_opts: 600 Main.hs | 0.76 | 1.19 | 292.9 | 4888.1 | 16.69x | 12600 | ok (byte-identical) |
| sphere | spectral | fast_opts: 30 | 0.77 | 1.67 | 392.7 | 4184.8 | 10.66x | 2000 | ok (byte-identical) |
| treejoin | spectral | fast_opts: runtime_files/1500.1 runtime_files/1500.2 | 0.48 | 0.82 | 327.8 | 3820.7 | 11.66x | 300 | ok (byte-identical) |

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
