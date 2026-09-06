# Goal 0004's freeze cannot be taken yet, and re-measuring is why we know

I intended to ratify the Goal 0004 freeze inventory into
`docs/testing/GOAL-0004-FREEZE.md` — step 6 of that goal's pre-execution gate.
Before doing so I had every value RE-MEASURED independently, on the principle
that a freeze recording a value nobody re-measured launders an assumption into
a baseline. The recheck says: do not freeze yet.

## Result

141 entries, **136 AGREE, 5 DISAGREE**. All five disagreements are one cause:

| entry | inventory | re-measured |
|---|---|---|
| `docs/spec/JSTG-V1.md` sha256 | `358d3c30…` | `261efbd1…` |
| `docs/spec/JSTG-V1.md` bytes | 10327 | 11625 |
| `patches/ghc/jstg/validate.py` sha256 | `d9984795…` | `96667b78…` |
| `patches/ghc/jstg/validate.py` bytes | 15505 | 15978 |
| inventory HEAD | `10681cb6` | `9f9fac0f` |

Verified: the re-measured values match the current tree exactly, and
`git log 10681cb6..HEAD -- docs/spec/JSTG-V1.md patches/ghc/jstg/validate.py`
returns the two commits that moved them — `262b65b4` (round 8's M1, tightening
the empty-`modules` check) and `537a3d29` (stating in R3.5 and R2.1 what the
code enforces). The inventory was stale by two commits before anyone tried to
use it.

## The conclusion, which is about sequencing

**Goal 0004's freeze must not be taken while Goal 0003 is still amending its own
inputs.** The spec and the validator ARE Goal 0004's inputs, and closing AC10
has been changing both — twice in the last four commits. Freezing now would pin
a moving target and produce exactly the artefact this project keeps finding: a
record that looks authoritative and is wrong.

So step 6 waits for Goal 0003's completion commit, and is then taken against
that commit. Steps 2, 3 and 5 are done and stay done; step 7 was already
gated on 0003.

## What the recheck also establishes

Every tracked freeze input — the manifest, profile, schemas, the committed
bundle, the corpus dumps, the contract, the flake pins, the spike sources and
outcomes — is present in `git archive HEAD` (7320 files). The machine-local
entries are exactly the Nix store objects: the oracle binary, its derivation,
and `ghc --version` output. That is the expected boundary and not an H8-shaped
defect: the store paths are NAMED in tracked files and realisable from the
tracked manifest, whereas H8's sentinel products are named nowhere and
reconstructible only by a compile whose output the mtime rule then refuses.
