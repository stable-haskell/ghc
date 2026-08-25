<!-- SPDX-License-Identifier: Apache-2.0 -->
# 151500Z — Rev47 package dist build/ `.hs-incl` materialization (design)

Bounded Revision 47 extends Rev46 on the **same** six-part topology:

```text
stage2/build/<host|build>/<platform>/<package>/build
```

## Materializer change

`_package_dist_build_top_level_materialize_name`: top-level regular `.h` **or**
`*.hs-incl` (`name.endswith('.hs-incl')`). Rejects bare `.incl`, `.hs`, objects,
nested trees, symlinks.

Helper SHA: `799e680d719969ffcfbc979e075cfb0ffe11d5a5e554bc4e8237b2cf209d97d6`

No build launched.
