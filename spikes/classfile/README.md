<!-- SPDX-License-Identifier: Apache-2.0 -->
# Classfile splitting spike (E7 / JVM-001..006)

JDK 25 Class-File API. Frozen pins (do not calibrate): seed **20260821**,
method code **65535**, pool **65535**, split block **8000**, E7 **N = 30**.

```
make -C spikes/classfile negative
make -C spikes/classfile test    # --path-a out/path-a --path-b out/path-b
```
