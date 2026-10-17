# CString length

`Main.hs` keeps GHC's `cstringLength#` behind a `NOINLINE Addr# -> Int`
wrapper so the native and JVM runs exercise the `unsafe "strlen"` foreign
operation instead of folding each literal at its call site. The cases cover
empty and ASCII strings, UTF-8 byte lengths, an embedded NUL, and an offset
into a literal. The expected output is six decimal byte lengths, one per line:

```text
0
5
2
4
1
3
```

The e2e runner compares native GHC and installed source-to-JAR runs at `-O0`
and `-O1`. Each leg is opt-in through explicit environment selectors; a skip
is reported as NOT ACCEPTANCE.
