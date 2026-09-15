<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 determinism records, 2026-09-15

Freeze §10 and acceptance criterion 6. The tool is `scripts/goal0005_determinism.py`
at `0e839015`, and its controls are `tests/goal0005/test_determinism_tooling.py`,
part of `make check`. A build's record is its `ghc_jvm.py build` exit status
and, when it built, the SHA-256 of every JSTG document, every entry of
`program.jar`, and the JAR itself.

## Whole corpus: three detached clones

Command: `python3 scripts/goal0005_determinism.py whole --evidence DIR`, inside
`nix develop`, started at 13:03 KST on master at `0e839015`. It exited 0 after
10 min 29 s of wall time (540 s user, 110 s system). Each clone was a fresh
`git clone --no-hardlinks` of that commit in its own temporary directory. The
frontend dry run in each clone had nothing to build. Before the run, the same
check on a fresh clone at `93a7a75c` also had nothing to build.

| | clone 0 | clone 1 | clone 2 |
|---|---|---|---|
| builds (98 corpus programs × 2 levels) | 196 | 196 | 196 |
| built (status 0) | 144 | 144 | 144 |
| refused at link (status 5) | 50 | 50 | 50 |
| refused by the frontend (status 1) | 2 | 2 | 2 |
| JSTG documents hashed | 162 | 162 | 162 |
| JAR entries hashed (classes and link manifests) | 324 | 324 | 324 |
| program JARs hashed | 144 | 144 | 144 |

Result: clones 1 and 2 match clone 0 in every status and every digest
(`whole-result.json`, `"differences": {"clone1": [], "clone2": []}`).

The 144 builds are the 134 positive builds and 10 negative builds: N09DropIdentity,
N09OtherAbi, N10StackLimit, N10StaleDocument and N11DeepDocument, at both
levels. Each of these is refused through a mutation of the built JAR or
document, or through a launcher option, not by its clean build. The frontend
refuses N11OptionsHpc (`-fhpc` in `OPTIONS_GHC`) at both levels. The other 25
negative cases are refused at link.

Files: `whole-clone0.json`, `whole-clone1.json`, `whole-clone2.json` (the head
and every record), `whole-result.json`.

Three clones are a count on one machine, one user and one Nix store, not a rate
bound (freeze §3).

## Subset: 20 varied builds

Command: `python3 scripts/goal0005_determinism.py subset --evidence DIR`, inside
`nix develop`, started at 13:27 KST on master at `e4b3ed1d`. It used this tree's
`.build` tools and ran while no gate was running. It exited 0 after 9 min 4 s of
wall time (497 s user, 95 s system).

Programs chosen (`subset-result.json`, `"chosen"`):
- the lexically first program of each §7.2 category: P01Char, P02DoubleArith,
  P03Int32Shift, P04AlgDefault, P05MultiField, P06Bool, P07Chain,
  P08DeepProduct, P09JoinLoop, P10LocalRec, P11Chained, P12CrossCall;
- the lexically first program meeting the R2 predicate, classified from real
  builds: P12R2Pick;
- the first three positive programs with at least two modules: P12CrossCall,
  P12CrossWord, P12R2Pick.

That is 14 programs, each built 20 times at -O0 and 20 times at -O1: 560 builds,
all with status 0. Build 0 of each program and level is the reference: no unique
flags, umask 022, TZ=UTC, LC_ALL=C, PYTHONHASHSEED=0, working directory a fresh
temporary directory, and modules in sorted order. Builds 1–19 differ from it
(`subset-records.json`, `"variations"`):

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
(`"differences": {}`). One build of each of the 28 program-level pairs
together hashes 34 JSTG documents, 68 JAR entries and 28 program JARs; every
build repeats the digests of its pair. (Corrected after the periodic review of
review-1222..3217a684, finding L5: an earlier wording read as per build.) No difference arose, so none needed attribution to the
unique flags (the freeze §1 MEDIUM case).

Files: `subset-records.json` (the choice, the variations and every record) and
`subset-result.json`.

Twenty builds per level are a count, on one machine, not a rate bound (freeze
§3).

## Not covered

As `scripts/goal0005_determinism.py` states: other hosts, users, Nix stores and
JDK or GHC builds; the native harness; build outputs outside `jstg/` and
`program.jar`; and store paths that differ between hosts.
