<!-- SPDX-License-Identifier: Apache-2.0 -->
# Sandbox profile — the measurements behind every rule

Fable's fifth review (LOW-W) noted that repairs 14 and 15 rested on numbers
that lived only in commit prose, which is the pattern the ledger criticises.
These are those numbers, in the tree.

## Drop-one: every allow, not a chosen subset

`sandbox-exec` on this macOS cannot report deny paths, so necessity is
established by removing an entry and observing the workload fail. That is
drop-one, not a syslog trace, and the distinction is stated because the
weaker method is the one actually used.

| allow | dropped → | verdict |
|---|---|---|
| `process*` | rc=71 `execvp() of 'java' failed: Operation not permitted` | keep |
| `sysctl-read` | rc=-6 `ReservedCodeCacheSize=251658240 is outside the allowed range` | keep |
| `mach*` | rc=-11 | keep |
| `file-read-metadata` | rc=-11, also when narrowed to read prefixes | keep |
| `file-read* (literal "/")` | rc=-6 | keep |
| JDK subpath (`JAVA_HOME`) | rc=-6 `dyld: Library not loaded: @rpath/libjli.dylib` | keep |
| `/System/Library/CoreServices` | rc=1 `InternalError: os.version malformed: -1.0` | keep |
| work `file-read*` | rc=1 `Properties init: Could not determine current working directory` | keep |
| work `file-write*` | emit still `values=3`; only the write plant fails | keep, plant only |
| `signal` | workload unaffected | **removed** |
| `ipc*` | workload unaffected | **removed** |
| `file-ioctl` | workload unaffected | **removed** |
| `file-read-xattr` | workload unaffected | **removed** |

The four removals were verified **combined**, which is stricter than dropping
each alone. The absence of all four is pinned by assertion.

## Escape probe: one launch cannot cross its own boundary

Eight operations, each with an open control that succeeds:

| operation | sandboxed | outside inode changed |
|---|---|---|
| write through a pre-planted symlink to outside | fail | no |
| create a symlink in work, then write through it | create ok, write fail | no |
| `work/../sibling` | fail | no |
| `Files.createLink(work/hl, outside)` then write | create fail | no |
| write to a hard link **pre-planted from outside** | **ok** | **yes** |
| `Files.move(work/f, outside)` | fail | no |
| write inside `work/cp/...` | ok | — |
| write the `.sb` profile it was launched with | ok | — |

Every failure is EPERM-class with its open control passing, so each is
failing for the right reason.

## The two rows that are not clean

**Hard-link aliasing.** A hard link planted from outside by a same-user actor
aliases into the work directory, and a path-based allow cannot see it.
Declared as a bound.

**MEDIUM-R.** The last two rows are the finding: `cp/` — the classpath
`Launch` loads — and every `.sb` profile live inside the work directory the
write allow covers. Measured: a sandboxed child truncated `Launch.class` from
6484 bytes to 1; and across two launches sharing a profile path, launch 1
rewrote it to `(allow default)` and launch 2 then listed the home,
count=252.

The pipeline needs none of it — emit and `Launch` complete with **no write
allow at all**, rc=0, `values=3`. The fix is writes off by default with the
plant opting into its own scratch subdirectory. It is implemented and held:
it changes three existing assertions that require the write allow to be
present, and a test change needs operator approval. Declared here per freeze
§2 in the meantime.

## What none of this covers

Linux or Windows; other syscall families; `file-write*` semantics beyond the
eight probed operations; a work directory on a host where `$TMPDIR` is under
`/Users`; and any behaviour of `Launch` itself, which is not sandboxed and is
declared so in the freeze.

N is small everywhere — 8 write operations, 13 profile rules, 6 profile-order
forms. Each is a single deterministic observation, not a sampled rate.
