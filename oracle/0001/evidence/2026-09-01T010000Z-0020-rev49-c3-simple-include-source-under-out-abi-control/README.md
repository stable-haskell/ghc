# 010000Z — source_under_out vs ABI/UsageFile causal control

Read-only follow-on to 255000Z/256000Z to resolve overclaiming Unique/iface nondeterminism.

## Result

- All 5 independents carry `source_under_out` `.hs` paths; check `.hi` embeds baseline hash after Nix rewrite.
- **Format / host MonthDay:** zero UsageFiles; ABI+iface still differ → UsageFile cannot explain ABI.
- **Encoder / Foreign:** UsageFile `$out` restore/neg proves causal for **iface_hash** only; ABI still differs.
- Equal-length path `fingerprintString` differs for baseline vs check `$out` in the source path.
- Binary equal-length path flip changes displayed paths, not stored ABI/iface fields.

**Do not call Unique/iface nondeterminism** — `source_under_out` is not excluded as an ABI input.

**Unified statement:** UsageFile `$out` and source_under_out are two manifestations of one pre-hash absolute-`$out` path problem.

**Review ask:** can one path-stabilization surface cover both?

No build / implementation / Rule-14 / AC6 / push.

## Superseded — 2026-09-02T12:13:00Z

**This package's "Do not call Unique/iface nondeterminism" conclusion is
superseded; it is not deleted.** It was reached by comparing a baseline
`nix-build` output against a `nix-build --check` output — the same
scratch-path instrument that
`oracle/0001/evidence/2026-09-02T010000Z-0020-phase0-ac6-check-unsoundness/`
later showed manufactures spurious self-referential differences on this
host. A delete-and-rebuild of the identical native-GHC oracle derivation
(sound against that mechanism, since both sides build at the canonical
`$out`), done as part of an adversarial review dated 2026-09-02, came back
negative and identified a real, source-verified Unique-order-dependent
defect that does not depend on any `$out` path string: `Ord Name` in
`compiler/GHC/Tc/Gen/Export.hs:663`'s `sortBy` compares Uniques
(`cmpName = … nonDetCmpUnique …`). 255000Z's original H1 is restored. See
`oracle/0001/evidence/2026-08-31T255000Z-…/conclusion.json`
`correction_2026-09-02` and this package's own `conclusion.json`
`superseded_2026-09-02` for full detail. This package's F1-F9 (path and
UsageFile mechanics) are unaffected and remain on record.
