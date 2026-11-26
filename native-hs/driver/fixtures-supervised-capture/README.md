<!-- SPDX-License-Identifier: Apache-2.0 -->

`fixture.py` is an Apache-2.0 test tool. It uses the provisioned pinned Python
3.12.14 only for independent acceptance; it adds no production dependency.
Invoke it through argv, using an absolute interpreter and script path. Its
CPU limit is at most 4 seconds (preserving tighter inherited limits), with
initial CPU/DATA limits recorded in `limits-before`; wall self-expiry is 10 seconds (16 for
the holder tool). The only extra process (the holder) self-expires within 15 seconds. No network is
used. Run all cases under a network-denied sandbox with fork and exec granted
only for the native harness, frozen C supervisor and pinned interpreter.
Memory follows the existing `measure_jar_startup.py` ps-sampler policy: record
current/peak RSS of the owned check/fixture processes and stop at 4 GiB observed
tree RSS, with project host-memory stops unchanged. Transient peaks between
samples can be missed. The fixed tool allocations are two 262144-byte bursts,
with at most four owned processes. Finite DATA/AS setters fail on the pinned
host both inside and outside this sandbox; there is no claim of a
kernel-enforced 128 MiB Python limit. Preserve those setup controls and failures.

Build `SupervisedCaptureLiveCheck.hs` with pinned GHC 9.14, `-Wall -Werror
-threaded -rtsopts -hide-all-packages -package base -package unix`, and an
include path pointing to the CURRENT read-only `SupervisedCapture`, `Capture`
and `ProcAdapter` directory. Do not copy their implementation into this test.
Its four arguments are absolute supervisor, interpreter, fixture, and a fresh
owned run directory. Caller stdin must be `/dev/null`. Bound the whole run by
120 seconds wall, 60 seconds CPU, 24 processes, 32 MiB combined log and
`+RTS -M384m -RTS`. Preserve the owned run directory on either success or failure.

Eleven live calls cover:

1. A warm-up with caller stdin at EOF and tool stdin `/dev/null`.
2. Two further consecutive calls with exact binary output and clean reap.
3. Concurrent 262144-byte stdout and stderr bursts, each covering all octets.
4. The same bursts with 257-byte kept prefixes and full exact drain counts.
5. A zero drain allowance: exact prefix, explicit truncation, bounded overshoot.
6. A healthy six-second tool with late binary suffixes on both streams. It
   must complete exactly: a five-second drain deadline measured from launch
   would incorrectly truncate a valid long-running compiler.
7. A 300 ms C supervisor deadline after nonempty binary prefixes.
8. A same-group child holding both pipes beyond the drain deadline. The tool
   SIGSTOPs only its direct parent, the owned C supervisor, forcing the adapter
   deadline and SIGKILL escalation. The required result refuses containment and
   retains both nonempty partial captures with explicit reasons. Fixture
   self-expiry is a safety net, not product containment evidence. Its 14-second
   hold exceeds the adapter's 1+5-second escalation plus a five-second drain
   join; a drain budget starts after supervisor reap, not at healthy launch.
9. Genuine `ThreadKilled` abandonment after a marker proves the fixture emitted
   both nonempty prefixes. The public API rethrows this exception; no captured
   outcome is invented for it. Deadline/escalation calls assert partial bytes.
10. An immediate successful call after async cleanup, exercising fd-number reuse.

The first item plus two consecutive calls and the eight remaining behaviors are
eleven actual calls. Every outcome is retained verbatim in its case directory.
Unknown stderr bytes fail exact comparisons. Expected stderr includes the
frozen C protocol diagnostics, read from `jvm/compiler/native/supervisor.c`:

```
supervisor: tool-terminal si_code si_status 1 0
supervisor: timeout-ms-exceeded 300 0
supervisor: timeout; tool contained
```

The terminal suffix applies to clean exit on the pinned Darwin host (CLD_EXITED
is 1). The two timeout lines apply only to the timeout case. Binary tool stderr
precedes these lines and is compared exactly; none is erased or normalized.
The truncation case cannot retain the final diagnostic, so it checks explicit
truncation rather than asserting complete stderr.

Owned PID ledgers are observed, never used as arbitrary signal targets. The
driver waits for tool, holder and supervisor disappearance, records their IDs,
then compares open descriptors in 0..511 and live GHC threads against the warm
baseline. This bounded fd census matches a harness whose process budget is 24;
it does not claim observation of arbitrary high-numbered ambient descriptors.
The holder is intentionally uncontained after supervisor escalation; its
self-bound cleanup does not establish general descendant containment.
