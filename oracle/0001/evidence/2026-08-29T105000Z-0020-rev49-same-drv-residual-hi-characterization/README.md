# Rev49 same-drv residual .hi characterization (105000Z)

Read-only compare of preserved baseline `vbraz0ir…` vs check `9v0a56s…` using existing forensics + deep-triage tools (path-bound copies).

## Tree
- content_changed: **10979** / identical: 14813
- `.hi`: 8322; `.o`: 2208

## .hi primary classes
- abi_or_src_changed: **3911**
- flags_fingerprint_class: **2634**
- interface_hash_only: 936
- parse_failed_excluded: 905

## Smallest verified residual class
**`stage1_flags_fingerprint_only_iface_stable`** (2263 rows; stage1 only).

Stage1 ComponentsGraph remains abi/src/iface-equal with flags unequal. Stage2/lib abi_or_src_changed treated as cascade, not the root residual.

AC6 false. No code change until independent review of this characterization.

Independent review: **105500Z ACCEPT** (`fix_permitted` false).
