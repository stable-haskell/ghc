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
