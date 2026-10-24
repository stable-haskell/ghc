# Native-only installation selector fixture notes

This directory holds fixtures for the native-only selector of
`tests/e2e/test_native_without_python_assets.py`
(`GHC_JVM_NATIVE_ONLY_FIXTURE`).

* Distinct from the legacy `GHC_JVM_PYTHON_ASSETS_FIXTURE` selector, which
  requires the recorded original prefix to still carry the legacy Python
  assets (`libexec/ghc-jvm/ghc_jvm.py`,
  `libexec/ghc-jvm/validator-pythonpath.txt`, `libexec/ghc-jvm/jstg2/*.py`)
  and removes a nonempty set.
* The native-only selector requires every one of those legacy asset keys
  ABSENT in both the recorded `before` and the copied `after` inventories
  (`require_native_only_prefix`); preparation copies the prefix and records
  `removed == {}` plus `"mode": "native-only"`.
* Snapshot records stay bounded (<= 1 MiB), receipt/index/supervisor
  provenance and the no-original-prefix config scan are identical in both
  modes; the fresh-source / EXPECTED / direct-trusted-native / two-copied-JAR
  / cleanup assertions are unchanged.
* No executable or generated helpers live here; the fixture directory
  itself stays 0755. Output/snapshot records are NOT written into this
  fixture directory; the admitted controller writes them into an external
  controller-owned 0700 directory at acceptance time.
