<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 035000Z leading-dash root-frontier characterization

**Reviewer:** independent read-only subagent  
**Subject:** `2026-09-01T035000Z-0020-rev49-c3-fs1-leading-dash-root-frontier-characterization`  
**Authorization consumed:** `2026-09-01T034000Z` `root_frontier_characterization_permitted` only  
**Goal:** 0020 Rev49  
**This package:** `2026-09-01T036000Z-0020-rev49-c3-fs1-leading-dash-root-frontier-review`  
**Priors:** `253000Z` seed census; `256000Z` minority-root review; `034000Z` mismatch review

## Verdict

**ACCEPT-WITH-ERRATA** — characterization accepted; mixed seed classes and open non-hi
channels confirmed; **no** fix surface named; **no** TDD/impl/fix/retry/Rule-14/build;
`root_frontier_closed=false`; `ac6=false`; `push=false`.

## Independent checks (read-only)

| Check | Result |
| --- | --- |
| Outs `6zcyg977…` / `r6za2zfb…` present | true (live dirs) |
| Stage1 non-hi n=88; classes 63/9/2/4/10 | recounted from enumeration; live md5 spot-check OK |
| Host-ghc codesign+UUID-zero equality | packaged `stage1-tool-macho-uuid.json`: after strip+UUID-zero md5 equal `ac3199a8…`; live raw md5s match package |
| Frontier 271; seeds 233 / prop 38 | row recount matches |
| Remap 199; minorities 3+12+(17+2)=34 | class recount matches; remap controls all true |
| build/build 9084 equal-import 19 vs 253’s 1 | factual delta (17 no-token + 2 with-token); not a fix license |
| Hi-differ 5681 vs 5682 | 5678 common + 3 only-LD + 4 only-SI; live exclusive paths differ on their campaign outs |
| vs 253/256 conclusions | remap 199 / host minorities structure preserved; 256 keep-closed permissions posture preserved |
| `make review-status` | `review-596`; 18 commits since; gate not due |

## Errata

1. Do not overclaim all stage1 equal — only `.hi`/`.o`/`.a`; 88 non-hi remain (034000Z).
2. Do not broaden host-ghc UUID/codesign strip-equality to all stage1 tool/setup exes (252000Z).
3. Do not treat remap n=199 as covering minorities (3 token-not-sole, 12 self-consistent, 19 build/build equal-import).
4. build/build 9084 equal-import 19 (17+2) vs 253’s 1 is a factual campaign delta, not a fix license.
5. Candidates / partial UsageFile design targets may be stated; stating them ≠ `fix_surface_named`.
6. Package-db / cabal / setup / non-det-src stage2 `.hi` remain open; not assumed causal.
7. Characterization does not close the root frontier.

## Permissions decision

| Flag | Value |
| --- | --- |
| characterization_accepted | true |
| fix_surface_named | **false** |
| tdd_design_step_permitted | **false** |
| fix_permitted | **false** |
| implementation_permitted | **false** |
| retry / rule14 / build | **false** |
| ac6 / push | **false** |
| root_frontier_closed | **false** |
| another_control_or_locus_characterization_permitted | **true** (bounded read-only) |

## Next permitted step

Bounded read-only control/locus-pinning characterization (partial UsageFile/$out design
scope, minority ABI/time channel, or open stage1 non-hi package-db/cabal/setup) **without**
naming a fix surface or authorizing TDD/impl/fix/retry/Rule-14/build/AC6/push.
