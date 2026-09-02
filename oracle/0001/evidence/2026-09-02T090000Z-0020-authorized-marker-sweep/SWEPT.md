# AUTHORIZED marker sweep 2026-09-02

Operator-authorized. Renamed spent launch gates to .consumed (content unchanged,
with one documented exception below: `2026-09-01T022000Z-0020-rev49-c3-fs1-option-a-standing-auth-package`,
where the naive rename first collided with a pre-existing `.consumed` file and
was caught and repaired -- see "Sweep defect: one rename collided with a
pre-existing `.consumed` file" below).
No supervisor process was alive for any package (verified via supervise.pid liveness).

52 `AUTHORIZED` markers existed under `oracle/0001/evidence/` immediately
before this sweep (44 tracked in git, 8 untracked -- the same split
`TEST-REPAIR.md` records independently). All 52 are listed in the table
below and all 52 were swept. See "Corrected counts" for how this reconciles
with a raw `git status` line count.

SHA256                                                            PATH
96fe761edb5f24f9abc213205c89d6100ed5682c436d2d9bb2044a51e95a3779  2026-08-22T380000Z-0020-p-det-optp-stage2-configure-wire/AUTHORIZED
64a1d89f1720ceaf8f9b8270a8d75ea4aab84e96f97cf189265bc67bdcd3baa4  2026-08-22T440000Z-0020-p-det-optp-stage2-capture-enablement-wire/AUTHORIZED
04efc382c5d3c394cffc8844e0e2ce345933e56469c5dd3968c3c515c44490b4  2026-08-22T470000Z-0020-p-det-optp-stage2-make-semantic-wire/AUTHORIZED
077cd984cb536fb7f7ac5ab20cbfd32ea08a77fec710681d205d6c3a7c1b634f  2026-08-22T500000Z-0020-p-det-optp-stage2-base-capture-wire/AUTHORIZED
906148e3c706d19315e7c0fdba24b7835bbfdea47484258ce4d4ab325de0e974  2026-08-22T530000Z-0020-p-det-optp-stage2-base-semantic-wire/AUTHORIZED
fb91811d2500b51d48801e5fbdcb16581c9ea9b1166aa3b8c1530e458345432a  2026-08-22T600000Z-0020-p-det-optp-stage2-base-install-capture-wire/AUTHORIZED
05145b5b08c0d6e3548cc9ca858d712127ddf33fca4f7018113998326153ae44  2026-08-22T630000Z-0020-p-det-optp-stage2-base-install-abi-hash-wire/AUTHORIZED
0048077b12d22049b1db5ae83271411abdd1a68a57a88c26127c716b6c0e8149  2026-08-22T660000Z-0020-p-det-optp-stage2-cabal-syntax-capture-wire/AUTHORIZED
2e0706e057f0a88c047b9d55e48157a018586d4f369903ce1e98bce7042aca5e  2026-08-22T700000Z-0020-p-det-optp-stage2-cabal-syntax-capture-v2-wire/AUTHORIZED
46414be5a3d79b6715e2ea7ea9e02bd39a5668c90bc9bf0da9f7df51e05d2394  2026-08-22T730000Z-0020-p-det-optp-stage2-cabal-syntax-make-wire/AUTHORIZED
42a8bcf470429542316b57df9a729ff9d5a1a3b39039e268458cc9d5ac9f09c4  2026-08-23T100000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-shadow-rel-trace-capture-wire/AUTHORIZED
2ff0a3eb892ebedb91c64f7f3640a0e24baf96f82f2d867873a2d0c4af58100c  2026-08-23T104000Z-0020-p-det-optp-stage2-libffi-no-out-optp-rsp-semantic-wire/AUTHORIZED
b77f4ec6dfb203f4fced7892948ce0743bde8f7f9c5dfeeae569a0e6b93b7a35  2026-08-23T107000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-wire/AUTHORIZED
2aca7b4fb586c6b764df5775cb8468c3a3778b1ee7f975e306b554b701aeeaa0  2026-08-23T110000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-retry/AUTHORIZED
9e5ee60b59655e49c3ef6653d9a17af861ef69270d7251b8b21947e02f086cee  2026-08-23T760000Z-0020-p-det-optp-stage2-cabal-syntax-combined-capture-wire/AUTHORIZED
29063302ecd95d69aef9555c708835e5efe9d33d4db9e5e09df3f90863dfda7b  2026-08-23T790000Z-0020-p-det-optp-stage2-cabal-syntax-path-trace-wire/AUTHORIZED
caa5a923fc9a29e2f5fef3b360725766392147ea96681ba89141f3fff48cc75e  2026-08-23T830000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-semantic-wire/AUTHORIZED
85a9baa2dd72eaea64d196f17df68baa8e4ea7b3758c5bc6bbf20b6262ddb79f  2026-08-23T860000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-probe-trace-wire/AUTHORIZED
199691fcc266874df9100984f85b48439486c563c2f9d8429224b4aa94299e5e  2026-08-23T890000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-relative-wire/AUTHORIZED
2abeaa40c0f6f0d7e26bfec7a8e27c02b5220c35572ba482862106f4a09e94d0  2026-08-23T940000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-at-wire/AUTHORIZED
b752569ac0466333c77145c6dbaddc265d69c43aa5842c344934ae8254873382  2026-08-23T970000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-clib-optp-capture-wire/AUTHORIZED
75c66791f5a9792e581bb2c1658f9862c77099ce366aff248e2cdd803e5aeef8  2026-08-24T043100Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-resume/AUTHORIZED
0720335d1be3205a5e0610c7e6f458fb549f90ccc1af5c2c600e84397cab979f  2026-08-24T044400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-preflight-capture-retry/AUTHORIZED
1535ab0d61052b2b8f5737876fa736518f00bb9c5c1dc8925594d857d86b6bea  2026-08-24T063400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-cross-store-semantic-wire/AUTHORIZED
cc986f2ec75f6053825a2b4658a7a3bcebb7a70eb7edd353f102ccb227c90cbe  2026-08-24T073400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire/AUTHORIZED
e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855  2026-08-24T082400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-2/AUTHORIZED
e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855  2026-08-24T090500Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-3/AUTHORIZED
3acdbf5ed5f9f919ae6d759f05a041fe0104e0dee8fbfff13d1006c1f966c32a  2026-08-24T095500Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-4/AUTHORIZED
785639099628592c5ceb0dbe9aeae6c87004dc887bb7f304e83b235d0e4b2567  2026-08-24T100800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-5/AUTHORIZED
20e4e69c76b5ca799027c9300c4262d6e44691ed1b980188e1f70ada5e032fe2  2026-08-24T102900Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-6/AUTHORIZED
0e336b8803910a67fe2d17f4eba3b6e3c5d2b8542e311d286ee4b59633f866c4  2026-08-24T113200Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-7/AUTHORIZED
c2b3b3c5b07c77c208fac97eb0f930b8981d6d2cdf49a7e548ebadf6a79c8c9d  2026-08-24T122900Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-8/AUTHORIZED
6668a1894d1e882e124ecbe740545c29c2535ae20bb0643cecf133171ddd1049  2026-08-25T090600Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-9/AUTHORIZED
b69ff7db233fe2b90b2f6068e32aa8555af658aa563c6a22249d33f56a5b0f29  2026-08-25T101800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-10/AUTHORIZED
62d836d7c5eb8d98f0b984926cf1ac90129cfd6640d7a84e56b7372851b85551  2026-08-25T102400Z-0020-p-det-optp-stage2-hsc2hs-cc-rsp-odir-standing-auth-wire-18/AUTHORIZED
716abc9eb1669b1474d44846f08f7a4e6796163409cbb96e11ac5214cc774088  2026-08-25T111800Z-0020-p-det-optp-stage2-hpc-bin-relative-main-abs-standing-auth-wire-11/AUTHORIZED
f5138cc6e687fa9a0167e030f9e65114df318751a917f63dd114ea86558c97c1  2026-08-25T112500Z-0020-p-det-optp-stage2-native-ghc-check-rebuild-standing-auth-wire-19/AUTHORIZED
3bb917650de3f47204e64ec9fea0509336d760573177e11fd340a149fb1fcbd4  2026-08-25T120500Z-0020-p-det-optp-stage2-hpc-bin-relative-main-abs-standing-auth-wire-12/AUTHORIZED
e07cf2b8b4ae7ceeb16548388928850f2f0ef7f39fc47aab965dd455da4c3632  2026-08-25T124800Z-0020-p-det-optp-stage2-libffi-c-src-keep-relative-standing-auth-wire-13/AUTHORIZED
2e843bb74ea96180da84baf462fe46a083cdac3b3696f825f00549e65715f484  2026-08-25T131800Z-0020-p-det-optp-stage2-hsc2hs-isrc-pkgroot-standing-auth-wire-14/AUTHORIZED
a702a9eef607710a63d6281dbdeeb3a279800024c5a05ec37bc4589b906454ff  2026-08-25T144500Z-0020-p-det-optp-stage2-hsc2hs-isrc-rel-src-standing-auth-wire-15/AUTHORIZED
ad8752ee5edd70ddf02aff01a9f481c3a1a866432c5434e872002eecbf83c495  2026-08-25T162700Z-0020-p-det-optp-stage2-hsc2hs-diag-wire-16/AUTHORIZED
7e039118b1aa7b8165c7c5224a9e77b0d220ff3b64576c79c873ca24ec2d50c6  2026-08-25T174600Z-0020-p-det-optp-stage2-hsc2hs-bare-i-reset-standing-auth-wire-17/AUTHORIZED
74bfaebbf719145838a188dbd8bf63acce7386d8863a66263011fd81cf4c7e69  2026-08-26T032000Z-0020-rev42-first-realization-standing-auth/AUTHORIZED
63e5a0c6a1c1eef4582dd89f0eac92e616e77b4b5d70a713a285189776860f0e  2026-08-26T042300Z-0020-rev47-d9b-paths-srchash-capture-standing-auth/AUTHORIZED
c001c7f0a8d0d50f09bd4c563ed16aa3bcd8d3cc5f49da6432b0dd4c5aed59b9  2026-08-26T070000Z-0020-rev43-first-realization-standing-auth/AUTHORIZED
56fb2025ad13fa1836232d4e47f2e9f596c271f59137ff75fe3f33ad8ca9ef63  2026-08-26T090000Z-0020-rev44-first-realization-standing-auth/AUTHORIZED
31a0442afcc0833e144ef060f4fc826fa60c5e03f1ad8986c07b56787286b6fc  2026-08-26T110000Z-0020-rev45-first-realization-standing-auth/AUTHORIZED
edeae77ce1faca9e2f9be338e537d579c69d5fbc3a0ec8f9c4e7a2f36f597d5e  2026-08-26T140000Z-0020-rev46-first-realization-standing-auth/AUTHORIZED
d3880cb8b9731f343017f48c531813b10abb5915dea317a4bdaac8fd5f33a3cd  2026-08-26T160000Z-0020-rev47-first-realization-standing-auth/AUTHORIZED
1843fa00383b292a507196943e3261eed67fd8210f1a8be31ead3e31a569efd3  2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth/AUTHORIZED
e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855  2026-09-01T022000Z-0020-rev49-c3-fs1-option-a-standing-auth-package/AUTHORIZED

## Sweep defect: one rename collided with a pre-existing `.consumed` file

The sweep was performed as `mv AUTHORIZED AUTHORIZED.consumed` per package.
One of the 52 packages, `2026-09-01T022000Z-0020-rev49-c3-fs1-option-a-standing-auth-package`,
already had **both** files tracked in git at `HEAD`: an empty `AUTHORIZED`
presence-gate marker (SHA-256 `e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855`,
the well-known SHA-256 of the empty string) *and* an already-`.consumed`
marker from an earlier, separate consumption event, holding real recorded
content:

```
consumed_at=2026-08-31T18:04:16Z
clearance=021000Z
attempt=1
```

(SHA-256 `791d85b8896e7f1e62838e0b392aaeba559ac3c981751035c5c35798ff7ab06a`.)

A blind `mv` onto an existing destination overwrites it. The sweep did
exactly that: the empty `AUTHORIZED` clobbered the non-empty
`AUTHORIZED.consumed`, silently discarding that earlier
`consumed_at`/`clearance`/`attempt` record and replacing it with an empty
file. This directly contradicts the "(content unchanged)" claim in this
document's own header for that one file, and is recorded here rather than
left implicit.

**Found** by an arithmetic check, not by inspection: 28 packages already
had a tracked `.consumed` marker at `HEAD` before this sweep, and 52 more
were swept, so 80 `.consumed` files should exist afterward -- only 79 were
on disk. The missing one was this collision (both markers, tracked and
newly-renamed, landed on the same path, so the pair counts as one file, not
two).

**Repaired**: `git checkout HEAD -- <pkg>/AUTHORIZED.consumed` restored the
original `791d85b8…` content (verified byte-for-byte identical to `HEAD`
after restoration -- `git diff` against that path is empty). The swept
(empty) marker was not discarded: it was preserved beside the restored file
as `AUTHORIZED.swept-2026-09-02` (0 bytes, matching the original empty
`AUTHORIZED`'s content), so this package's launch-gate-consumed fact and its
earlier, unrelated consumption record are both still present in the working
tree, under different names, with nothing lost. This is the only file in
this package whose sweep-target name deviates from the `AUTHORIZED.consumed`
convention used everywhere else in this sweep.

A repo-wide check for any *other* pre-existing `AUTHORIZED`/`AUTHORIZED.consumed`
collision at `HEAD` (i.e. any other directory that had both files tracked
before this sweep, which is the only way this class of collision can occur)
found none: this was the only one. A repo-wide search for any other
`*.swept-*`-style diversion file likewise found only the one created here.

**Lesson recorded for future sweeps**: a blind `mv`-based sweep is unsafe
whenever a `.consumed` marker can already exist for the same package (e.g.
a package that was consumed once, then re-authorized for a second attempt,
as `attempt=1` in the recovered record above implies happened here). A
future sweep script must check the destination for existence first and
divert (as done here, by hand, after the fact) rather than overwrite.

## Corrected counts

- `AUTHORIZED` markers live immediately before the sweep: **52** (44 tracked
  in git, 8 untracked). All 52 are the rows in the table above.
- `AUTHORIZED` markers live now: **0**.
- `AUTHORIZED.consumed` tracked in git at `HEAD` before the sweep: **28**.
- `AUTHORIZED.consumed` on disk now: **79** = 28 pre-existing (one of which,
  the fs1-option-a package, was transiently overwritten and has since been
  byte-for-byte restored to its pre-sweep content) + **51** newly created by
  this sweep.
- The 52nd swept marker did not become a `.consumed` file: it is
  `AUTHORIZED.swept-2026-09-02` in the fs1-option-a package (the collision
  case above). Exactly **1** such file exists, and it is the only sweep
  output that does not follow the `AUTHORIZED.consumed` naming convention.
- 51 (new `.consumed`) + 1 (`.swept-2026-09-02`) = 52, matching the 52
  markers swept and the 52 rows in the table above.

**Reconciling the 52-vs-53 discrepancy an earlier review raised** (a
`git status` snapshot reportedly showed 53 untracked `AUTHORIZED.consumed`
paths): a raw, status-code-blind count of every line whose path ends in
`AUTHORIZED.consumed` -- across the whole repository, not just this
sweep's 52 packages, and not filtered to untracked (`??`) lines only --
comes to exactly 53 at the moment right after the (uncorrected) sweep ran:
51 genuinely new untracked `.consumed` files from this sweep, plus 1 line
for the fs1-option-a package's `.consumed` (which showed as **modified**
(`M`), not untracked, because the sweep overwrote a file `git` already
tracked -- see the collision above), plus 1 line for an entirely unrelated,
pre-existing untracked file elsewhere in the tree,
`agent-scratch/2026-09-02-phase1-clearance/AUTHORIZED.consumed`, which
belongs to a different, independent, still-in-progress package (its own
`AUTHORIZED`/`DELETE-AUTHORIZED` convention for a live build-clearance
decision) and has nothing to do with this sweep. 51 + 1 + 1 = 53, while the
true number of markers this sweep touched is 52. After the collision repair
above, that `M` line is gone (the file is byte-identical to `HEAD` again),
so the same unfiltered count is now 52 (51 new `.consumed` + the 1
unrelated `agent-scratch` file) plus the 1 new `AUTHORIZED.swept-2026-09-02`
line = 53 again, but now for a reason that no longer involves any content
loss.

## Consequence for per-package `SHA256SUMS`

15 of the 52 swept packages list a bare (or `./`-relative) `AUTHORIZED`
filename as an entry in their own immutable per-package `SHA256SUMS`:

```
oracle/0001/evidence/2026-08-22T600000Z-0020-p-det-optp-stage2-base-install-capture-wire/SHA256SUMS
oracle/0001/evidence/2026-08-22T660000Z-0020-p-det-optp-stage2-cabal-syntax-capture-wire/SHA256SUMS
oracle/0001/evidence/2026-08-22T700000Z-0020-p-det-optp-stage2-cabal-syntax-capture-v2-wire/SHA256SUMS
oracle/0001/evidence/2026-08-22T730000Z-0020-p-det-optp-stage2-cabal-syntax-make-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T100000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-shadow-rel-trace-capture-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T104000Z-0020-p-det-optp-stage2-libffi-no-out-optp-rsp-semantic-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T760000Z-0020-p-det-optp-stage2-cabal-syntax-combined-capture-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T790000Z-0020-p-det-optp-stage2-cabal-syntax-path-trace-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T830000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-semantic-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T860000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-probe-trace-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T890000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-relative-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T940000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-at-wire/SHA256SUMS
oracle/0001/evidence/2026-08-23T970000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-clib-optp-capture-wire/SHA256SUMS
oracle/0001/evidence/2026-08-26T032000Z-0020-rev42-first-realization-standing-auth/SHA256SUMS
oracle/0001/evidence/2026-09-01T022000Z-0020-rev49-c3-fs1-option-a-standing-auth-package/SHA256SUMS
```

This count was independently determined by grepping each of the 52 swept
packages' own `SHA256SUMS` for an `AUTHORIZED` entry (case-insensitively,
matching both the bare `AUTHORIZED` and `./AUTHORIZED` spellings actually
used across these files) -- not assumed. It matches the "15" figure this
note was asked to verify.

For 14 of these 15, the consequence is a **missing file**: a future
`sha256sum -c` (or equivalent) run against that package's `SHA256SUMS` will
report the `AUTHORIZED` line as `FAILED open or read` (no such file),
because the file now exists only as `AUTHORIZED.consumed`. This is expected
and is not tampering -- it is the direct, mechanical consequence of the
rename this document records, and this note exists so a future reader (or
automated check) understands it that way rather than re-investigating it as
a regression.

The 15th, `2026-09-01T022000Z-0020-rev49-c3-fs1-option-a-standing-auth-package`,
is different: its `SHA256SUMS` pins **both** `AUTHORIZED`
(`e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855`, the
empty-file hash) **and** `AUTHORIZED.consumed`
(`791d85b8896e7f1e62838e0b392aaeba559ac3c981751035c5c35798ff7ab06a`) as
separate entries, because that package's `SHA256SUMS` was itself written
after an earlier consumption event, while `AUTHORIZED` still existed
alongside `AUTHORIZED.consumed` (the same standing pair that caused the
collision above). Before the collision repair, this was worse than a
missing-file case: the `AUTHORIZED.consumed` entry would also have failed,
as a **content mismatch** (empty file vs. the pinned `791d85b8…`), because
the collision had overwritten that file's bytes. After the repair, only the
ordinary missing-file consequence remains for this package too (the
`AUTHORIZED` entry; `AUTHORIZED.consumed` now verifies correctly again
against `791d85b8…`).

`SHA256SUMS` in every one of these packages is left exactly as committed --
**not edited** -- per this task's guardrails and because these files are
each package's own immutable historical record; a future `sha256sum -c`
failure against the `AUTHORIZED` line in any of the 15 (or 14, once the
fs1-option-a package's `AUTHORIZED.consumed` line is understood to verify
again) packages listed above should be read against this note, not treated
as evidence of tampering.
