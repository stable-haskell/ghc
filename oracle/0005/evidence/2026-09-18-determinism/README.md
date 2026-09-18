<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 determinism records at the completion pin, 2026-09-18

Freeze §10 and acceptance criteria 5 and 6. This is the rerun that AC-STATUS's
AC6 row has owed since the periodic review's finding L5: the records of
2026-09-15 (`oracle/0005/evidence/2026-09-15-determinism/`) were taken at
`0e839015` and `e4b3ed1d`, before all 27 source commits from `01fe94d1` on,
including `6509ac68`, which changed the JSTG v2 document format. These records
replace them as the evidence for AC5 and AC6; the old records stay as history.

What moved since then, measured by comparing clone 0 of each run over the 98
programs both recorded (the 8 programs added since, 16 builds, are new here): no
build changed status; **every** JSTG document digest differs (162 of 162), as
V2.7's interface hashes require; 12 of 162 class digests, 2 of 162 link-manifest
digests and 12 of 144 JAR digests differ, all from six programs (P01Char,
P04FloatLitCase, P07TwoArgs, P07WordCall, P08SelfNonTail and P09JoinWord, at
both levels; the link manifests are P08SelfNonTail's). The rest of the class,
link-manifest and JAR digests are unchanged. The comparison attributes no cause
to any of these differences; it shows only that the old records no longer
describe today's output, which is why a rerun rather than a citation settles
AC6.

The tool is `scripts/goal0005_determinism.py`, unchanged since `0e839015`, and
its controls are `tests/goal0005/test_determinism_tooling.py` (a planted JSTG
byte, class byte and JAR entry order each fail the comparison), part of
`make check`. A build's record is its `ghc_jvm.py build` exit status and, when
it built, the SHA-256 of every JSTG document, every entry of `program.jar`, and
the JAR itself.

## Pin

Both commands ran on master at `9bac4b9b` with a clean tracked tree. `9bac4b9b`
is round Q's disposition commit. No commit after `a7707ada`, round Q's pin,
changes a freeze §5 source path, so this is the source tree that round Q
reviewed and that the goal completes on. The records were written outside the
repository while the run was in progress, and copied here afterwards, so that
the tree each clone was taken from stayed clean.

Command, inside `nix develop --impure --offline`, launched detached from the
agent harness with a 3-hour wall limit:

    make goal0005-heavy EVIDENCE=<outside the tree>

which runs `goal0005_determinism.py whole` and then `subset`. It started at
2026-09-18T02:06:58Z and exited 0 at 02:31:01Z: 1,440.34 s of wall time,
1,244.71 s user and 257.02 s system, with a maximum resident set size of
224,854,016 bytes for the largest single process (`time -l`). No gate or other
heavy job of this repository ran beside it.

## Whole corpus: three detached clones

Each clone was a fresh `git clone --no-hardlinks` of `9bac4b9b` in its own
temporary directory. In each, the frontend's `nix build --dry-run` had nothing
to build, so no GHC was built. Clone 0's records were written at 02:12:37Z,
clone 1's at 02:17:45Z, clone 2's at 02:21:12Z, and the result at 02:21:14Z:
14 min 16 s after the start, for all three clones.

| | clone 0 | clone 1 | clone 2 |
|---|---|---|---|
| builds (106 corpus programs × 2 levels) | 212 | 212 | 212 |
| built (status 0) | 152 | 152 | 152 |
| refused at link (status 5) | 58 | 58 | 58 |
| refused by the frontend (status 1) | 2 | 2 | 2 |
| JSTG documents hashed | 174 | 174 | 174 |
| JAR entries hashed: classes | 174 | 174 | 174 |
| JAR entries hashed: link manifests | 174 | 174 | 174 |
| program JARs hashed | 152 | 152 | 152 |

Result: clones 1 and 2 match clone 0 in every status and every digest
(`whole-result.json`, `"differences": {"clone1": [], "clone2": []}`). An
independent reading of the three record files, outside the tool, finds them
equal as whole objects.

The 152 builds are the 138 positive builds (69 programs × 2 levels) and 14
negative builds: N09DropIdentity, N09OtherAbi, N10StackLimit,
N10StaleConstructor, N10StaleDocument, N10StaleType and N11DeepDocument, at
both levels. Each of these is refused through a mutation of the built JAR or
document, or through a launcher option, not by its clean build. The frontend
refuses N11OptionsHpc (`-fhpc` in `OPTIONS_GHC`) at both levels. The other 29
negative cases are refused at link, at both levels.

**AC5.** The six P12 programs (12 builds) all have at least two modules. In
every clone each of them built, and its two or more JSTG documents, its
classes, its per-module link manifests and its JAR have identical digests
across the three clones.

Files: `whole-clone0.json`, `whole-clone1.json`, `whole-clone2.json` (the head
and every record), `whole-result.json`.

Three clones are a count on one machine, one user and one Nix store, not a rate
bound (freeze §3).

## Subset: 20 varied builds

`goal0005_determinism.py subset` builds in the main tree with its `.build`
tools. It ran from 02:21:14Z, when the whole-corpus result was written, to
02:31:01Z: 9 min 47 s.

Programs chosen (`subset-result.json`, `"chosen"`), the same fourteen as on
2026-09-15:
- the lexically first program of each §7.2 category: P01Char, P02DoubleArith,
  P03Int32Shift, P04AlgDefault, P05MultiField, P06Bool, P07Chain,
  P08DeepProduct, P09JoinLoop, P10LocalRec, P11Chained, P12CrossCall;
- the lexically first program meeting the R2 predicate, classified from real
  builds: P12R2Pick;
- the first three positive programs with at least two modules: P12CrossCall,
  P12CrossWord, P12R2Pick.

That is 14 programs, each built 20 times at -O0 and 20 times at -O1: 560
builds, all with status 0. Build 0 of each program and level is the reference:
no unique flags, umask 022, TZ=UTC, LC_ALL=C, PYTHONHASHSEED=0, working
directory a fresh temporary directory, and modules in sorted order. Builds 1–19
differ from it (`subset-records.json`, `"variations"`):

| Dimension | Values across builds 0–19 |
|---|---|
| working directory | a fresh temporary directory, the repository root, `/` (by build number mod 3) |
| module order | rotated by the build number; reversed on odd builds |
| output path and TMPDIR | a fresh temporary directory per build |
| PYTHONHASHSEED | the build number |
| LC_ALL | `C`, `en_US.UTF-8` |
| TZ | `UTC`, `Asia/Seoul`, `America/Los_Angeles` |
| umask | 022, 077, 002 |
| `-dinitial-unique`, `-dunique-increment` | none in build 0; `1000·b+7` and `1+(b mod 13)` in build b |

Result: every one of the 560 records equals build 0 of its program and level
(`"differences": {}`), and an independent reading of `subset-records.json`,
outside the tool, finds every build equal to build 0 of its pair. One build of
each of the 28 program-level pairs together hashes 34 JSTG documents, 68 JAR
entries (34 classes and 34 link manifests) and 28 program JARs; every build
repeats the digests of its pair. No difference arose, so none needed
attribution to the unique flags (the freeze §1 MEDIUM case).

Files: `subset-records.json` (the choice, the variations and every record) and
`subset-result.json`.

Twenty builds per level are a count, on one machine, not a rate bound (freeze
§3).

## Not covered

As `scripts/goal0005_determinism.py` states: other hosts, users, Nix stores and
JDK or GHC builds; the native harness; build outputs outside `jstg/` and
`program.jar`; and store paths that differ between hosts.
