<!-- SPDX-License-Identifier: Apache-2.0 -->

Additive native SourceToJar outcome slice, SOURCE ONLY; compile and execution
remain unrun pending resource admission. These new files do not change any
bound v3 Hello/Changed acceptance file or result.

The supplied programs are the existing read-only accepted `jarhello` echo,
uncaught and exit7 Haskell fixtures. `cases.json` binds their exact bytes.
`SourceToJarOutcomeCheck.hs` freshly copies each as `<owned>/<program>/Main.hs`,
builds that source through the existing native API, and records receipts,
217 real resource digests per call, publication/staging checks and FD counts.
Compile independent native GHC executables from those SAME copied absolute
source paths, with the same pinned GHC and `-O1`, so call-site spelling is
comparable without rewriting source paths or stack frames.

The existing program outcomes are unchanged: getArgs echoes each argument
followed by newline; an uncaught error exits1 with its TopHandler report;
explicit `ExitFailure 7` exits7 with empty streams. Two echo vectors cover
empty argv and spaces/Unicode/empty/flags-like/newline arguments. Use the
accepted jarhello `LC_ALL=C.UTF-8` environment for both native and JVM.

For future runtime execution, copy only the three JARs into a fresh isolated
directory and reuse the existing strict relocated-JDK/deny-Nix/native-input
sandbox, per-leg120s/CPU60, RSS4GiB/process24/log32MiB and owned-tree cleanup.
Retain complete raw request/stdout/stderr/exit records before comparison.
`check_outcomes.py` only compares those records; it launches no program.
It reuses the existing protected RX3 program-prefix normalizer. Exception
class, payload, call-site bytes, frames and all trailing output remain exact;
an unrelated Java crash, changed exit, dropped frame or extra byte fails.
No error wording, path, stack trace or unknown stderr is discarded.

First runnable milestone: compile the new Haskell main against the same
read-only SourceToJar65515db5/helper dependencies, run three fresh API builds,
compile the three independent native controls from retained Main.hs bytes,
then compare four native/copied-JAR outcome pairs under a separate grant.
The queued v3 Hello/Changed runtime phase remains first priority.
