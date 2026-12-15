# nofib Baseline: native GHC vs ghc-jvm

_Campaign: 2026-12-15T04:18:17Z UTC; speed=fast, forks=3, warmup_forks=0, run-timeout=120.0s, compile-timeout=600.0s._

## Toolchain pins and provenance (INV-COMP-003)

| Property | Value |
| --- | --- |
| GHC source profile | The Glorious Glasgow Haskell Compilation System, version 9.14.1 (native_ghc_version=9.14.1) |
| nofib source | /nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/nofib |
| ghc-jvm frontend | None |
| Frontend GHC profile | stable-ghc-9.14 (ghc-9.14) |
| JSTG ABI | jstg-2.3-draft (Abi.java: jstg-2.2-draft) |
| RTS ABI | ghc-jvm-rts-0.4-draft, entry `ghcjvm.rts.JarMain`, native profile |
| JVM version | openjdk version "25.0.3" 2026-04-21 LTS |
| 64-bit machine model | jvm64 (host darwin-arm64; macOS-26.6.2-arm64-arm-64bit) |
| Pure/native platform profile | native (pure+ffm-darwin-aarch64; jdk-25) |
| SHA-256 `ghc_jvm_compiler_jar` | `sha256:4df3c757f2a1393909598311287d572c6716fb39598df05bae52430e9ebae4be` |
| SHA-256 `ghc_jvm_rts_jar` | `sha256:3ad5b8283ee1fccce052c939f2f4241e4de532b4865296c884d3df15ae2adf50` |
| SHA-256 `compiler_classes_sha256` | `sha256:bdf607816630664557ce69611c6903df77e8e24713c753830b911d81de1b2d4b` |
| SHA-256 `rts_classes_sha256` | `sha256:6a08c02b23285f8b016334c8bf8ae65ed1df82f61170fd9432c538157cd2d421` |

Method: each benchmark compiles with native GHC `-O1` and with the warm `FullBackendDriver` pipeline (`ghc-jvm-frontend` `--jstg-out` at `-O1` unless the `_FRONTEND_OPT_OVERRIDES` entry recorded per benchmark applies + batch JSTG compile + `package_self_contained_jar`); both artifacts run inside `jvm_sandbox.launch` with `agent_env.sanitize_env()` (`-Xrs -Dghcjvm.reexec.xrs=true `-Djava.io.tmpdir={work} `--enable-native-access=ALL-UNNAMED`, heap `-Xmx1g` unless the `_JVM_HEAP_OVERRIDES` entry recorded per benchmark applies), program args from `FAST_OPTS`/`NORM_OPTS` (+ non-RTS `PROG_ARGS` to both sides), `+RTS ... -RTS` segments to the native binary only (no GHC RTS flag surface exists on the JVM; the split is recorded per benchmark), and stdin fed from the speed-appropriate stdin file when the benchmark ships one. Each run executes with its cwd in the staged benchmark directory through a fork-free `cd && exec` wrapper, so benchmark-relative data paths resolve exactly as under nofib. Forks interleave ABBA (even forks native-then-JVM, odd forks JVM-then-native) with a per-fork host load reading stamped on each run row (`loadavg_1m`, `max_loadavg_1m`/`noisy_host` per benchmark and in the campaign `environment`). Verdict `ok (byte-identical)` requires `status == 0 and ended is None` on both sides, `jvm_stdout == native_stdout`, and golden agreement when a speed-appropriate golden ships. Failures are recorded with exact blockers and never averaged in (INV-TEST-002). Each timed row also carries `inner_ms`, measured inside the sandbox after `sandbox-exec` + `bash` + AMFI startup: native forks add `+RTS -s` (RTS elapsed trailer on stderr) and JVM forks splice `-Dghcjvm.innerTimer=true` (`NOFIB_INNER_NS` on stderr, zero-javaagent). Both markers ride stderr only, so program stdout stays byte-identical; the external wall medians above remain the longitudinal history, while the inner columns isolate the true JIT-warmup curve (`fast` to `norm` to `slow`).

## Summary by category

| Category | Discovered | Native compiled | JVM compiled | Admitted (both) | Passed `ok (byte-identical)` | Refused/failed (root cause) |
| --- | --- | --- | --- | --- | --- | --- |
| imaginary | 15 | 15 | 15 | 15 | 15 | 0: — |
| spectral | 60 | 60 | 43 | 43 | 43 | 17: jvm-compile-failed x17 |
| shootout | 8 | 8 | 2 | 2 | 1 | 7: jvm-compile-failed x6, jvm-run-failed x1 |
| real | 35 | 35 | 20 | 20 | 20 | 15: jvm-compile-failed x15 |

Total: 79/118 benchmarks `ok (byte-identical)`.

## Per-benchmark results

| Benchmark | Category | Args/mode | Native compile (s) | JVM compile (s) | Native runtime (ms) | JVM runtime (ms) | JVM/Native | Native inner (ms) | JVM inner (ms) | Inner J/N | Stdout bytes | Status |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| bernouilli | imaginary | fast_opts: 60 | 0.95 | 12.91 | 59.9 | 4137.7 | 69.06x | 45.0 | — | — | 10000 | ok (byte-identical) |
| digits-of-e1 | imaginary | fast_opts: 50 | 1.14 | 12.77 | 59.9 | 2898.9 | 48.38x | 45.0 | — | — | 2000 | ok (byte-identical) |
| digits-of-e2 | imaginary | fast_opts: 90 | 0.75 | 12.82 | 75.2 | 2894.0 | 38.50x | 60.0 | — | — | 2000 | ok (byte-identical) |
| exp3_8 | imaginary | fast_opts: 8 | 0.62 | 12.82 | 105.1 | 1957.7 | 18.63x | 90.0 | — | — | 5 | ok (byte-identical) |
| gen_regexps | imaginary | fast_opts: [a-j][a-j][a-j][0-9] | 0.77 | 12.75 | 135.1 | 3477.1 | 25.75x | 120.0 | — | — | 10500 | ok (byte-identical) |
| integrate | imaginary | fast_opts: False 100000 | 0.64 | 12.79 | 75.0 | 2862.5 | 38.18x | 60.0 | — | — | 152 | ok (byte-identical) |
| kahan | imaginary | fast_opts: 150000 | 0.62 | 12.80 | 105.0 | 1902.9 | 18.12x | 90.0 | — | — | 0 | ok (byte-identical) |
| paraffins | imaginary | fast_opts: 11 | 0.73 | 12.81 | 68.2 | 3041.4 | 44.62x | 53.0 | — | — | 119000 | ok (byte-identical) |
| primes | imaginary | fast_opts: 400 | 0.61 | 12.87 | 90.1 | 2919.2 | 32.40x | 75.0 | — | — | 500 | ok (byte-identical) |
| queens | imaginary | fast_opts: 12 | 0.60 | 12.77 | 241.2 | 4456.0 | 18.47x | 225.0 | — | — | 6 | ok (byte-identical) |
| rfib | imaginary | fast_opts: 35 | 0.62 | 12.82 | 75.0 | 1871.3 | 24.95x | 60.0 | — | — | 12 | ok (byte-identical) |
| tak | imaginary | fast_opts: 31 16 8 | 0.60 | 12.73 | 89.9 | 1971.8 | 21.94x | 75.0 | — | — | 3 | ok (byte-identical) |
| wheel-sieve1 | imaginary | fast_opts: 3000 | 0.65 | 12.84 | 105.0 | 2783.3 | 26.51x | 90.0 | — | — | 600 | ok (byte-identical) |
| wheel-sieve2 | imaginary | fast_opts: 700 [+RTS -M300m -RTS (native only)] | 0.66 | 12.83 | 75.0 | 2687.3 | 35.85x | 60.0 | — | — | 500 | ok (byte-identical) |
| x2n1 | imaginary | fast_opts: 1000000 | 0.62 | 12.75 | 89.9 | 1671.7 | 18.60x | 75.0 | — | — | 8 | ok (byte-identical) |
| anna | real | none:  <anna.faststdin | 6.05 | — | 93.3 | — | — | 75.0 | — | — | 2000 | blocked: compile-failed |
| ben-raytrace | real | fast_opts: 48 | 14.26 | — | 395.1 | — | — | 375.0 | — | — | 36 | blocked: compile-failed |
| bspt | real | fast_opts: 2500 <bspt.stdin | 2.40 | — | 138.0 | — | — | 120.0 | — | — | 50000 | blocked: compile-failed |
| cacheprof | real | none:  <cacheprof.faststdin | 2.46 | — | 78.0 | — | — | 60.0 | — | — | 0 | blocked: compile-failed |
| compress | real | none:  <compress.faststdin | 0.97 | — | 123.2 | — | — | 90.0 | — | — | 4038 | blocked: compile-failed |
| compress2 | real | none:  <compress2.faststdin | 0.92 | 13.11 | 108.3 | 2817.1 | 26.00x | 90.0 | — | — | 10126 | ok (byte-identical) |
| eff/CS | real | none: | 0.66 | 12.77 | 318.5 | 2533.6 | 7.96x | 300.0 | — | — | 3 | ok (byte-identical) |
| eff/CSD | real | none: | 0.64 | 12.71 | 288.8 | 6847.6 | 23.71x | 270.0 | — | — | 4 | ok (byte-identical) |
| eff/FS | real | none: | 0.66 | 12.82 | 243.9 | 11742.7 | 48.16x | 225.0 | — | — | 3 | ok (byte-identical) |
| eff/S | real | none: | 0.62 | 12.76 | 410.6 | 2564.3 | 6.24x | 391.0 | — | — | 2 | ok (byte-identical) |
| eff/VS | real | none: | 0.67 | 12.79 | 693.6 | 3670.6 | 5.29x | 655.0 | — | — | 3 | ok (byte-identical) |
| eff/VSD | real | none: | 0.65 | 12.78 | 48.0 | 1509.1 | 31.41x | 30.0 | — | — | 4 | ok (byte-identical) |
| eff/VSM | real | none: | 0.71 | — | 687.7 | — | — | 666.0 | — | — | 4 | blocked: compile-failed |
| fem | real | fast_opts: 20 <fem.stdin | 2.22 | — | 138.1 | — | — | 120.0 | — | — | 0 | blocked: compile-failed |
| fluid | real | fast_opts: 35 <fluid.stdin | 3.07 | — | 78.2 | — | — | 60.0 | — | — | 0 | blocked: compile-failed |
| fulsom | real | fast_opts: 4 | 1.97 | 14.07 | 93.0 | 3189.1 | 34.29x | 75.0 | — | — | 20000 | ok (byte-identical) |
| gamteb | real | fast_opts: 100 | 1.61 | — | 107.7 | — | — | 90.0 | — | — | 4200 | blocked: compile-failed |
| gg | real | fast_opts: 150 <gg.faststdin | 1.98 | 14.32 | 78.2 | 3050.5 | 39.00x | 60.0 | — | — | 3000 | ok (byte-identical) |
| grep | real | fast_opts: 100 .*:..* <grep.faststdin | 0.97 | 13.24 | 78.1 | 2908.6 | 37.24x | 60.0 | — | — | 2000 | ok (byte-identical) |
| hidden | real | fast_opts: runtime_files/houses.plate [+RTS -K1m -RTS (native only)] <hidden.stdin | 1.90 | 13.65 | 93.5 | 3807.6 | 40.72x | 75.0 | — | — | 0 | ok (byte-identical) |
| hpg | real | fast_opts: -nt 8 -dt 4 -nv 10 -dv 6 -de 6 | 1.68 | — | 77.7 | — | — | 60.0 | — | — | 6100 | blocked: compile-failed |
| infer | real | none:  <infer.faststdin | 1.78 | 13.57 | 78.5 | 2996.8 | 38.15x | 60.0 | — | — | 4200 | ok (byte-identical) |
| lift | real | fast_opts: 400 | 1.29 | 13.42 | 75.2 | 2863.7 | 38.07x | 60.0 | — | — | 8400 | ok (byte-identical) |
| linear | real | fast_opts: 2 | 2.08 | — | 120.4 | — | — | 105.0 | — | — | 4200 | blocked: compile-failed |
| maillist | real | fast_opts: runtime_files/fast | 0.66 | 12.91 | 543.5 | 70378.8 | 129.48x | 525.0 | — | — | 11600 | ok (byte-identical) |
| mkhprog | real | fast_opts: 350 <mkhprog.stdin | 0.88 | 12.94 | 107.9 | 3125.2 | 28.95x | 90.0 | — | — | 0 | ok (byte-identical) |
| parser | real | none:  <parser.faststdin | 1.68 | — | 64.7 | — | — | 45.0 | — | — | 10000 | blocked: compile-failed |
| pic | real | fast_opts: 200 18 | 1.43 | 13.26 | 93.0 | 2958.2 | 31.80x | 75.0 | — | — | 0 | ok (byte-identical) |
| prolog | real | none:  <prolog.faststdin | 1.28 | 13.25 | 63.1 | 2777.2 | 44.05x | 45.0 | — | — | 4080 | ok (byte-identical) |
| reptile | real | none:  <reptile.faststdin | 2.10 | 14.50 | 78.1 | 2510.2 | 32.14x | 60.0 | — | — | 10500 | ok (byte-identical) |
| rsa | real | fast_opts: 100 <rsa.faststdin | 0.84 | 12.95 | 146.3 | 26452.8 | 180.80x | 105.0 | — | — | 1800 | ok (byte-identical) |
| scs | real | fast_opts: runtime_files/inverter 345 10n 2u 1 | 1.91 | — | 78.1 | — | — | 60.0 | — | — | 7 | blocked: compile-failed |
| smallpt | real | fast_opts: hash 1 | 2.60 | — | 1039.9 | — | — | 1021.0 | — | — | 12 | blocked: compile-failed |
| symalg | real | none:  <symalg.faststdin | 1.74 | — | 78.4 | — | — | 60.0 | — | — | 6188 | blocked: compile-failed |
| veritas | real | fast_opts: 400 <veritas.stdin | 5.98 | 20.61 | 78.4 | 3021.1 | 38.55x | 60.0 | — | — | 8400 | ok (byte-identical) |
| binary-trees | shootout | fast_opts: 15 11 | 0.66 | — | 75.3 | — | — | 60.0 | — | — | 3270 | blocked: compile-failed |
| fannkuch-redux | shootout | fast_opts: 10 | 0.73 | 12.91 | 225.3 | — | — | 210.0 | — | — | 27 | blocked: jvm-run-failed |
| fasta | shootout | fast_opts: 750000 | 0.69 | — | 84.4 | — | — | 64.0 | — | — | 7625077 | blocked: compile-failed |
| k-nucleotide | shootout | fast_opts: 60000 <k-nucleotide.faststdin | 0.92 | — | 139.6 | — | — | 120.0 | — | — | 248 | blocked: compile-failed |
| n-body | shootout | fast_opts: 500000 | 0.68 | — | 61.2 | — | — | 45.0 | — | — | 26 | blocked: compile-failed |
| pidigits | shootout | fast_opts: 3500 | 0.63 | — | 78.5 | — | — | 60.0 | — | — | 5842 | blocked: compile-failed |
| reverse-complement | shootout | fast_opts: 5000000 <reverse-complement.faststdin | 0.65 | 12.81 | 132.9 | 5927.8 | 44.60x | 107.0 | — | — | 50833411 | ok (byte-identical) |
| spectral-norm | shootout | fast_opts: 1500 | 0.68 | — | 105.2 | — | — | 90.0 | — | — | 12 | blocked: compile-failed |
| ansi | spectral | fast_opts: 150 | 0.66 | 12.82 | 92.9 | 2709.8 | 29.16x | 75.0 | — | — | 54284 | ok (byte-identical) |
| atom | spectral | fast_opts: 1000 | 0.65 | 12.88 | 105.6 | 2383.4 | 22.57x | 90.0 | — | — | 11895 | ok (byte-identical) |
| awards | spectral | fast_opts: 2000 | 0.71 | 12.98 | 104.4 | 3518.3 | 33.70x | 86.0 | — | — | 604360 | ok (byte-identical) |
| banner | spectral | none:  <banner.stdin | 0.69 | 13.11 | 94.0 | 3409.3 | 36.29x | 75.0 | — | — | 4014500 | ok (byte-identical) |
| boyer | spectral | fast_opts: 2 | 0.79 | 13.35 | 120.6 | 3400.7 | 28.20x | 105.0 | — | — | 500 | ok (byte-identical) |
| boyer2 | spectral | fast_opts: 60 | 0.99 | — | 107.8 | — | — | 90.0 | — | — | 1440 | blocked: compile-failed |
| calendar | spectral | fast_opts: 1993 1000 | 0.75 | 13.01 | 90.3 | 2929.6 | 32.43x | 75.0 | — | — | 5000 | ok (byte-identical) |
| cichelli | spectral | fast_opts: 6 | 0.92 | 13.10 | 105.5 | 3141.3 | 29.79x | 90.0 | — | — | 507 | ok (byte-identical) |
| circsim | spectral | fast_opts: 8 4 [+RTS -H30m -RTS (native only)] | 1.02 | — | 105.8 | — | — | 90.0 | — | — | 7178 | blocked: compile-failed |
| clausify | spectral | fast_opts: 1 | 0.69 | 13.11 | 105.2 | 2882.1 | 27.39x | 90.0 | — | — | 402 | ok (byte-identical) |
| constraints | spectral | fast_opts: 6 | 0.79 | 13.12 | 225.3 | 5030.3 | 22.33x | 210.0 | — | — | 2400 | ok (byte-identical) |
| cryptarithm1 | spectral | fast_opts: 1 | 0.63 | 12.85 | 225.7 | 6233.3 | 27.62x | 210.0 | — | — | 24 | ok (byte-identical) |
| cryptarithm2 | spectral | fast_opts: 30 | 0.70 | 13.09 | 102.8 | 2999.9 | 29.19x | 87.0 | — | — | 2100 | ok (byte-identical) |
| cse | spectral | fast_opts: 30000 | 0.77 | 13.14 | 90.3 | 2600.6 | 28.80x | 75.0 | — | — | 0 | ok (byte-identical) |
| dom-lt | spectral | fast_opts: ghc-examples.in 50 | 1.39 | — | 138.3 | — | — | 120.0 | — | — | 7 | blocked: compile-failed |
| eliza | spectral | fast_opts: 1300 <eliza.stdin | 0.75 | 13.36 | 93.6 | 3034.0 | 32.43x | 75.0 | — | — | 4810 | ok (byte-identical) |
| exact-reals | spectral | fast_opts: 60 | 1.16 | — | 61.4 | — | — | 45.0 | — | — | 43 | blocked: compile-failed |
| expert | spectral | fast_opts: 1000 <expert.stdin | 1.09 | 13.20 | 83.1 | 2941.7 | 35.41x | 64.0 | — | — | 4000 | ok (byte-identical) |
| fft2 | spectral | fast_opts: 70 | 0.87 | — | 107.9 | — | — | 90.0 | — | — | 0 | blocked: compile-failed |
| fibheaps | spectral | fast_opts: 500 | 0.78 | 13.05 | 123.0 | 3108.4 | 25.27x | 105.0 | — | — | 0 | ok (byte-identical) |
| fish | spectral | fast_opts: 30 | 0.77 | — | 75.2 | — | — | 60.0 | — | — | 0 | blocked: compile-failed |
| gcd | spectral | fast_opts: 400 | 0.63 | 12.86 | 75.1 | 2683.1 | 35.74x | 60.0 | — | — | 5 | ok (byte-identical) |
| hartel/comp_lab_zift | spectral | fast_opts: 2 | 1.02 | 13.63 | 102.3 | 3062.8 | 29.94x | 83.0 | — | — | 1200 | ok (byte-identical) |
| hartel/event | spectral | fast_opts: 10000 | 0.83 | 13.13 | 93.2 | 2677.3 | 28.72x | 75.0 | — | — | 1400 | ok (byte-identical) |
| hartel/fft | spectral | fast_opts: 1 | 0.86 | — | 63.5 | — | — | 45.0 | — | — | 3600 | blocked: compile-failed |
| hartel/genfft | spectral | fast_opts: 3 | 0.81 | 13.30 | 78.3 | 2544.5 | 32.49x | 60.0 | — | — | 3600 | ok (byte-identical) |
| hartel/ida | spectral | fast_opts: 1500 2 | 0.87 | 13.34 | 100.3 | 3239.2 | 32.29x | 81.0 | — | — | 154500 | ok (byte-identical) |
| hartel/listcompr | spectral | fast_opts: 2000 | 0.81 | 13.16 | 78.0 | 2277.2 | 29.18x | 60.0 | — | — | 8 | ok (byte-identical) |
| hartel/listcopy | spectral | fast_opts: 2000 | 0.81 | 13.12 | 93.2 | 2440.5 | 26.18x | 75.0 | — | — | 8 | ok (byte-identical) |
| hartel/nucleic2 | spectral | fast_opts: 3 | 1.92 | 16.27 | 78.3 | 3072.7 | 39.27x | 60.0 | — | — | 0 | ok (byte-identical) |
| hartel/parstof | spectral | fast_opts: 1 | 1.60 | 15.08 | 106.1 | 3813.0 | 35.93x | 88.0 | — | — | 900 | ok (byte-identical) |
| hartel/sched | spectral | fast_opts: 200 10 | 0.82 | — | 78.3 | — | — | 60.0 | — | — | 1200 | blocked: compile-failed |
| hartel/solid | spectral | fast_opts: 5 | 0.96 | 13.48 | 153.4 | 4397.4 | 28.66x | 135.0 | — | — | 7800 | ok (byte-identical) |
| hartel/transform | spectral | fast_opts: 300 | 1.54 | 14.29 | 93.3 | 2897.2 | 31.06x | 75.0 | — | — | 8 | ok (byte-identical) |
| hartel/typecheck | spectral | fast_opts: 500 | 0.89 | 13.31 | 93.1 | 2590.1 | 27.82x | 75.0 | — | — | 15 | ok (byte-identical) |
| hartel/wang | spectral | fast_opts: 25 | 0.85 | 13.25 | 93.3 | 2833.2 | 30.37x | 75.0 | — | — | 5500 | ok (byte-identical) |
| hartel/wave4main | spectral | fast_opts: 8 | 0.86 | 13.10 | 93.2 | 3162.8 | 33.95x | 75.0 | — | — | 5500 | ok (byte-identical) |
| integer | spectral | fast_opts: -2100000000 14000001 2100000000 | 0.65 | 13.03 | 75.5 | 3043.6 | 40.29x | 60.0 | — | — | 0 | ok (byte-identical) |
| knights | spectral | fast_opts: 8 1 | 1.09 | 13.43 | 143.1 | 3925.0 | 27.42x | 124.0 | — | — | 400 | ok (byte-identical) |
| lambda | spectral | fast_opts: 80 | 0.86 | — | 75.6 | — | — | 60.0 | — | — | 1800 | blocked: compile-failed |
| last-piece | spectral | none: | 0.81 | — | 226.3 | — | — | 210.0 | — | — | 300 | blocked: compile-failed |
| lcss | spectral | fast_opts: 1 2 60 30 31 90 | 0.66 | 12.91 | 90.2 | 3187.8 | 35.33x | 75.0 | — | — | 47500 | ok (byte-identical) |
| life | spectral | fast_opts: 15 | 0.69 | 12.94 | 63.6 | 2182.1 | 34.33x | 45.0 | — | — | 1000 | ok (byte-identical) |
| mandel | spectral | fast_opts: -2.0 -2.0 2.0 2.0 25 25 75 | 0.84 | — | 79.6 | — | — | 60.0 | — | — | 0 | blocked: compile-failed |
| mandel2 | spectral | fast_opts: 2 | 0.82 | 13.15 | 30.2 | 1433.0 | 47.38x | 15.0 | — | — | 0 | ok (byte-identical) |
| mate | spectral | fast_opts: runtime_files/heathcote3.prob | 1.32 | — | 52.6 | — | — | 30.0 | — | — | 435 | blocked: compile-failed |
| minimax | spectral | fast_opts: 180000 | 1.03 | 13.19 | 120.2 | 3826.3 | 31.82x | 105.0 | — | — | 0 | ok (byte-identical) |
| multiplier | spectral | fast_opts: 32 | 0.95 | 13.42 | 90.3 | 2465.3 | 27.29x | 75.0 | — | — | 132037 | ok (byte-identical) |
| para | spectral | fast_opts: 1 runtime_files/input-data | 1.05 | — | 107.9 | — | — | 90.0 | — | — | 0 | blocked: compile-failed |
| power | spectral | fast_opts: 14 | 0.84 | 13.20 | 75.2 | 2982.0 | 39.63x | 60.0 | — | — | 0 | ok (byte-identical) |
| pretty | spectral | none: | 0.83 | 13.06 | 30.2 | 1311.8 | 43.40x | 15.0 | — | — | 343 | ok (byte-identical) |
| primetest | spectral | none:  <primetest.faststdin | 0.88 | — | 78.7 | — | — | 60.0 | — | — | 65 | blocked: compile-failed |
| puzzle | spectral | fast_opts: 2 | 0.79 | 13.20 | 90.3 | 3560.8 | 39.45x | 75.0 | — | — | 0 | ok (byte-identical) |
| rewrite | spectral | fast_opts: 20000 | 0.96 | 13.48 | 60.3 | 2896.9 | 48.07x | 45.0 | — | — | 5 | ok (byte-identical) |
| scc | spectral | none: | 0.66 | 12.73 | 33.1 | 1293.2 | 39.05x | 15.0 | — | — | 24 | ok (byte-identical) |
| secretary | spectral | none: | 2.20 | — | 2066.7 | — | — | 2047.0 | — | — | 34 | blocked: compile-failed |
| simple | spectral | fast_opts: 1 | 2.34 | — | 78.2 | — | — | 60.0 | — | — | 0 | blocked: compile-failed |
| sorting | spectral | fast_opts: 600 Main.hs | 0.86 | 13.11 | 93.1 | 3959.3 | 42.51x | 75.0 | — | — | 12600 | ok (byte-identical) |
| sphere | spectral | fast_opts: 30 | 0.98 | — | 90.6 | — | — | 75.0 | — | — | 2000 | blocked: compile-failed |
| treejoin | spectral | fast_opts: runtime_files/1500.1 runtime_files/1500.2 | 0.64 | 13.09 | 160.9 | 3804.0 | 23.65x | 141.0 | — | — | 300 | ok (byte-identical) |

## Blocker detail (refused/failed benchmarks)

(First line only; full compiler/runtime notes live in `nofib-baseline.json` next to this report.)

- `anna` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): Var v_sw -> isLower (head v_sw) &&`
- `ben-raytrace` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): ‘uniformByteArrayM’:`
- `bspt` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): d here, and in one further location.`
- `cacheprof` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1):  Data.List, but defined in GHC.Internal.List):`
- `compress` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): d from Prelude, but defined in GHC.Internal.List):`
- `eff/VSM` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): turn’ will eventually be removed in favour of ‘pure’`
- `fem` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): /nix-shell.oOSwrl/nix-shell.9CpAng/nofib-campaign-_bgfpzdn/real/fem/stage/Printuvwforce.hs:20:1: warning: [GHC-94817] [-Wtabs]`
- `fluid` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): ule handling`
- `gamteb` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): ase use spaces instead.`
- `hpg` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): use of ‘head’`
- `linear` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1):   = [(i,i+resn, head (drop(i-1) b)) | i <-[1..length b]]`
- `parser` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): rted from Prelude, but defined in GHC.Internal.List):`
- `scs` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): , but defined in GHC.Internal.List):`
- `smallpt` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1):  the use of ‘sizeofMutableByteArray#’`
- `symalg` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): ad.`
- `binary-trees` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): <stage>/Main.hs:53:5: warning: [GHC-94817] [-Wtabs]`
- `fannkuch-redux` (`blocked: jvm-run-failed`): `jvm-run-failed:fork=0:status=1:ended=None`
- `fasta` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1):       ^^^^`
- `k-nucleotide` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): /k-nucleotide/stage/Main.hs:307:5: warning: [GHC-68441] [-Wdeprecations]`
- `n-body` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): the use of ‘head’`
- `pidigits` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): ‘head’`
- `spectral-norm` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1):                          ^^^^`
- `boyer2` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1):  yt`
- `circsim` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): n the use of ‘head’`
- `dom-lt` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): hell.9CpAng/nofib-campaign-_bgfpzdn/spectral/dom-lt/stage/Dom.hs:530:33: warning: [GHC-68441] [-Wdeprecations]`
- `exact-reals` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): d from Prelude, but defined in GHC.Internal.List):`
- `fft2` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1):    In the use of ‘head’`
- `fish` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): <stage>/Main.hs:74:1: warning: [GHC-94817] [-Wtabs]`
- `hartel/fft` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1):  partial function, it throws an error on empty lists. Replace it with 'drop' 1, or use pattern matching or 'GHC.Internal.Data.List.uncons' instead. Consider refactoring to use "Data.List.NonEmpty"."`
- `hartel/sched` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): Main.hs:537:60: warning: [GHC-63394] [-Wx-partial]`
- `lambda` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): but defined in GHC.Internal.List):`
- `last-piece` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): <stage>/Main.hs:19:1: warning: [GHC-94817] [-Wtabs]`
- `mandel` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): . showRGB rgbs`
- `mate` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): stead.`
- `para` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): st):`
- `primetest` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): ghc: refusing: production-rts: unknown import (Just "ghc-internal",Just "GHC.Internal.List","splitAt_$s$wsplitAt'") in precompiled archive (production closure lowering: see the failing node for the unsupported shape)`
- `secretary` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): <stage>/Random.hs:43:1: warning: [GHC-94817] [-Wtabs]`
- `simple` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): n GHC.Internal.List):`
- `sphere` (`blocked: compile-failed`): `jvm-compile-failed:jvm-exe-ghc failed (exit=1): s a partial function, it throws an error on empty lists. Replace it with 'drop' 1, or use pattern matching or 'GHC.Internal.Data.List.uncons' instead. Consider refactoring to use "Data.List.NonEmpty"."`

## Reproduce

```
nix develop -c python3 scripts/run_nofib.py --speed fast --forks 3
```
