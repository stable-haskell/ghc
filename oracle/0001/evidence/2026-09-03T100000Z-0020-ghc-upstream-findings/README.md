<!-- SPDX-License-Identifier: Apache-2.0 -->
# GHC determinism findings — handoff for a separate upstream thread

Goal 0020 reached AC6 by pinning the Unique sequence with `-j1`
(C3-HOST-ALL). That removes the **variation**; it does not fix GHC's
**sensitivity** to Unique order. This package is the self-contained handoff
for that follow-up, so the work does not have to be rediscovered.

Everything here was produced while chasing a reproducibility failure and is
recorded whether or not it was conclusive.

---

## Finding 1 — export-warning order is Unique-ordered (CONFIRMED, fix ready)

**Defect.** `compiler/GHC/Tc/Gen/Export.hs:662` (`aggregate_warnings`):

```haskell
$ sortBy (\(n1, _, _) (n2, _, _) -> n1 `compare` n2) export_warn_spans
```

`Ord Name` = `cmpName` (`Name.hs:598,643`) = `nonDetCmpUnique`
(`Unique.hs:271-283`), whose own comment says it "can introduce
non-determinism". Warnings reach `mi_warns` (`Warnings.hs:347`,
`Iface/Warnings.hs:18-20`) and are **in the ABI fingerprint**, so warning
order changes the ABI hash.

The irony worth quoting upstream: `Note [No Ord for Unique]` records that the
`Ord Unique` instance **was deleted specifically to prevent this class of
accident**. `Ord Name` reintroduces it one level up, and this call site uses it.

**Evidence.** `proxy-root1-CONCLUSION.json`. One module compiled under opposed
seeds (`-dinitial-unique=0 -dunique-increment=1` vs `16777215/-1`):
warning order flipped (`Bounded2, minBound2, maxBound2, foo, bar` →
`bar, foo, maxBound2, minBound2, Bounded2`), ABI hash
`6b4e4b4c44f8a9fa8fef6641a5d0c990` → `49a38833fb8d4b9500dca16ec3be3450`, every
other fingerprint byte-identical, seed-A rerun byte-identical. Observed in the
real build on `base:Data.Enum` (ABI `8aa3866f…` → `acc960d4…`).

**Fix.** `root1-stable-sort.patch` — one line, `compare` → `stableNameCmp`
(`Name.hs:603-620`, compares `NameSort` then `OccName`, never the Unique). No
new import needed. Verified to apply cleanly.

**Tests.** `testsuite-determ025/` follows GHC's own `determ002`–`determ022`
idiom. `root1-tests-provenance/` is the repo-level pin. See
`root1-REGRESSION-TEST.md` for why a plain double-compile cannot catch this
class.

**Report.** `root1-UPSTREAM-REPORT.md`, fileable with Stable Haskell and GHC.

---

## Finding 2 — a Core-level flip in `GHC.Cmm.Info.Build` (mechanism OPEN)

**Phenomenon (FACT).** Between two realizations of one derivation, `Build.o`
differed: `df866a0b…` 193,656 B vs `80bdd894…` 193,336 B. One build introduces
a join point `$j :: Int# -> JoinedFact (Set CAFfyLabel)` around the `$sunion`
specialisation; the other duplicates the continuation. ~60 local text symbols
change size; globals identical. Primary measurement:
`…2026-09-03T130000Z-0020-root2-build-o-primary-measurement/`.

**Why `-fobject-determinism` does not cover it.** That flag is documented
(`using-optimisation.rst:1063-1066`) as a Unique-**renaming** pass *before the
Cmm pipeline*. A **Core**-level decision that depends on Unique order is
outside its guarantee.

**What has been ruled out.** `unique_values` — two independent nulls:
- opposed seeds (`proxy-root2-CONCLUSION.json`): byte-identical Core, join
  point present under both;
- unique strides `-dunique-increment ∈ {1,2,3,7,13}`
  (`proxy-stride-CONCLUSION.json`): byte-identical `Build.o` (`935f20b2…`),
  identical join-point count (71) at every stride.

**What remains untested.** `shared_state_order` — `NameCache`/`FastString`
allocation order, which `-dinitial-unique` cannot reach because FastString
uniques do not come from `genSym`. The planned arrangement proxy was
**infrastructure-blocked**: the reconstructed argv did not flag-fingerprint-
match the 828 prebuilt interfaces, so `[Flags changed]` cascaded into ~580
recompiles. Fixing that LBI argv replay is the prerequisite for any Root 2
mechanism claim.

**Narrowing available.** `-dverbose-core2core` shows `cafAnal3` absent from
every intermediate `CoreToDo` dump and present only in the final
`-ddump-simpl`, placing the decision inside the **Simplifier's
continuation-duplication heuristic**.

---

## Finding 3 — `--make` link order is compile-completion order (fix known)

`link'` uses `hptCollectObjects` unsorted (`Pipeline.hs:413`), which is a bare
`foldr` over the HPT in insertion order (`PackageTable.hs:245-249`), and the
upsweep inserts each module as it finishes (`Make.hs:1087`). Under `-j` the
link order — and the executable's bytes — is a scheduling race.

Fixture (`linkorder-fixture-CONCLUSION.json`): 20 runs at `-j` gave 2 link
orders and 20 distinct hashes; 20 at `-j1` gave 1 order and 1 hash;
`-fobject-determinism` does not fix the order race but collapses the
within-order variation to an exact order↔hash bijection.

Upstream fix: sort `linkables` canonically in `link'`, or make
`hptCollectObjects` return a canonical order. Not applied here — patching the
pinned source would move the `ghc-src` identity Goal 0020 exists to bind.

---

## Method notes for whoever picks this up

- **Opposed `-dinitial-unique` seeds do not model `-j` nondeterminism.** They
  produce clean, gap-free sequences; a `--make -j` session shares one
  atomically-incremented `UniqSupply`, so any given module sees run-varying
  *gaps*. GHC's own determinism idiom cannot see this class. This is why
  Finding 1 reproduced under seeds and Finding 2 did not.
- **A zero-flip pair is not evidence of determinism.** Flip counts across pairs
  were 0, 2 and ~5. One matching rebuild bounds a rate; it never establishes
  zero. This inference wrongly closed the root cause twice in this goal.
- **Small fixtures may lack contention depth.** `j1-validation-CONCLUSION.json`
  is INCONCLUSIVE (`supports_j1_route: null`): 29 trials over three fixtures,
  zero flips under `-j`. The real defect surfaced at module #711 of 891.
  Optimization level was checked and excluded (real argv carries bare `-O`).

`ac6: false` for this package — it records findings, not a bind. No push.
