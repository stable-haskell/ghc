# IPE fixtures — sources only

`LookupIpe.hs` is the `lookupIPE` reader template for the later native/JVM
differential. It is a source record only: the IPE helper slice never
compiles, links, or executes it, and no GHC invocation is authorized here.

Layout contract (frozen policy IPE-META-001, pinned GHC rev `2c2ebfa8`):
`bool lookupIPE(StgInfoTable*, InfoProvEnt*)` fills `ent = {info@0,
prov@8}` (72 bytes); `prov` carries 7 CStrings plus a u32 closure
descriptor at `0/8/16/24/32/40/48/56` (64 bytes, 64-bit profile). The
JSTG form is a foreign ccall safe static is_function `label=lookupIPE`
with args `[ADDR,ADDR,VOID]` and result `[WORD8]`. Downstream reads are
7x `readAddrOffAddr#` plus 1x `readWord32OffAddr#` plus
`indexCharOffAddr#` bytes; `whereFrom#` is unreachable from
`$wlookupIPE` and stays held.

All field values in the template are explicit synthetic vectors. They
claim no real binder, module, unit, or source-span provenance: real
publication takes table_name/module/unit_id from the binder id and
leaves label/ty_desc/src_file/src_span empty (JSTG carries no srcspans;
paths are never fabricated). The descriptor comes from the Info to
native-tag map.
