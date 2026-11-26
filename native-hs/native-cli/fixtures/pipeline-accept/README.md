<!-- SPDX-License-Identifier: Apache-2.0 -->

These are Apache-2.0 acceptance fixtures, not production compiler helpers.
`Main.hs` derives from the already qualified native plan source (original SHA
345785de7c5b9240fd745af5c255f871386ef4032dca5835264dc23c379659d2), with
the deliberately new exported name `pipelineFreshWorker`. Every positive run
copies this supplied source into a fresh owned directory and invokes the
actual installed matching frontend, never a previous JSTG document. The check
requires the fresh full canonical identity
`main:Main:$wpipelineFreshWorker:v`, full native pipeline admission, and exact
byte publication. It is not a JAR/runMainIO or complete compiler claim.

`PipelineLiveCheck` arguments: actual installed home, frozen C supervisor,
pinned coreutils sha256sum, this fixture directory, fresh owned output directory.
The established digest provider executes sha256sum for every requested raw
file through existing `SupervisedCapture` and the unchanged C supervisor; no
hash implementation, precomputed-PASS provider, or cache is substituted.
Its stderr must be exactly the frozen supervisor terminal diagnostic.
The schema bytes must match the existing pinned schema hash before parsing.
The actual installed layout is read-only and retains all production
obligations in `psCarriedObligations`; none is cleared by this check.

Six stage-specific cases:

1. Direct frozen C + exact installed frontend: fresh source/JSTG, all native
   validation barriers, exact-byte atomic publish, full receipt assertions.
2. Actual pinned clang helper: `ToolUnbound` before tool launch, after resource
   discovery, raw digest verification and admission. The tools PATH is not a
   frontend allowlist. This discriminates the original directory-binding bug.
3. Pre-existing owned producer document: `JstgNotFresh`, its exact cached bytes
   unchanged. It is never presented as a successful fresh result.
4. Broken supplied Haskell through the real frontend: `FrontendFailed` with
   actual exit 1, preserving the previous successful publication.
5. TEST ONLY fault injection: `fault_supervisor.py` invokes the real C
   supervisor with the exact frontend argv, waits for C exit 0 and a nonempty
   fresh document containing the new worker name, then truncates only that
   owned output to `{"format":`. Returning the original C status exercises
   document admission. The earliest canonical barrier must refuse syntax,
   and the previous publication must remain unchanged. The fixture records
   its exact C argv/status/PID, size before corruption, injected bytes and
   elapsed time. This wrapper is never evidence for production-route success.
6. Real frontend cancellation: GHC `-F -pgmF cancel_filter.py` reaches an owned
   preprocessor, which records its PID and actual frontend parent, emits
   nonempty binary stderr, and writes a ready marker. Only then does the
   Haskell caller deliver ThreadKilled. It must propagate through Pipeline;
   existing C cleanup must leave the recorded PIDs absent and preserve the
   previous publication. The filter self-expires after 8 seconds. This tests
   frontend work in flight, not merely a discovery refusal.

All Python is TEST ONLY, using the already pinned Python 3.12.14 absolute
shebang. No shell interpolation, package fetch, new C or FFI is introduced.
Fault wrapper wall self-cap is 35 seconds; its owned C child is waited for
under 25 seconds, with bounded cancellation cleanup on failure. The C request
bounds frontend wall/CPU to 20 seconds (adapter 30); digest tools use 10/5/15.
The native harness has bounded joins and per-stage timers. It checks exact fd
baseline in 0..511 and absence of atomic staging files. PID signal 0 probes
deliver no signal; permission failures refuse conservatively.

Build with pinned GHC 9.14, strict `-Wall -Werror -threaded -rtsopts`, existing
base/directory/filepath/unix/bytestring/text, and CURRENT parent module paths
read-only (especially the exact-frontend binding fix, absent from the original
2697da12 baseline). Do not copy or edit these consumers. Runtime requires the
existing strict sandbox with network denied, owned writes, exact C/frontend/
sha256sum/Python/filter exec closure and verified SDK environment. Bound the
whole run by 600 seconds, RSS observation 4 GiB, 24 processes and 32 MiB logs;
retain existing host memory/CPU policy and use `+RTS -M384m -RTS`.
