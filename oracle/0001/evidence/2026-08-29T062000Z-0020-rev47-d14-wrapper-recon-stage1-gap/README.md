# D14 adversarial review — wrapper reconstruction gap

**Verdict:** ACCEPT. Reconstruction is **not** faithful; production cpp member
**not** named.

`cabal-e1.rewrite_argv` is a no-op on ghc LBI flags. `optp.transform` is off the
stage1 bootstrap path; its out=rrrv vs out=mbc1 branch split must not be read as
member ID. Keep the D13 one-command logger as the minimal remaining gap.
