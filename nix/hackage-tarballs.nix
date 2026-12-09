# SPDX-License-Identifier: Apache-2.0
# Hashed Hackage tarballs from cabal.project.stage* of pinned ghc-src.
# Generated from nix-prefetch-url --type sha256. Do not edit hashes casually.
{ fetchurl }:
{
  "Win32-2.14.2.1" = fetchurl {
    url = "https://hackage.haskell.org/package/Win32-2.14.2.1/Win32-2.14.2.1.tar.gz";
    sha256 = "0583vy22b89z4zdgg52ayga46mw8qmj0lw7qm99q6wggnjgmmlb9";
  };
  "alex-3.5.2.0" = fetchurl {
    url = "https://hackage.haskell.org/package/alex-3.5.2.0/alex-3.5.2.0.tar.gz";
    sha256 = "02601mzx303gqicm1d528nqblnmwvc6mkmwyrl74f9s88vq04dli";
  };
  "alex-3.5.4.0" = fetchurl {
    url = "https://hackage.haskell.org/package/alex-3.5.4.0/alex-3.5.4.0.tar.gz";
    sha256 = "1plasa0h85dfcga2h4yd1bqfi8smx4ghscyg299nh3lhqkr71sm9";
  };
  "array-0.5.8.0" = fetchurl {
    url = "https://hackage.haskell.org/package/array-0.5.8.0/array-0.5.8.0.tar.gz";
    sha256 = "0sz6cm7p8n7kh8xyn0lpl7g6g744r57v9c2d827ng3b0mkb2s0is";
  };
  "binary-0.8.9.3" = fetchurl {
    url = "https://hackage.haskell.org/package/binary-0.8.9.3/binary-0.8.9.3.tar.gz";
    sha256 = "1vvvciasvxj3fxmpwv67kn2iwn1nfad8rx3y4ln5pj12zc0chywp";
  };
  "bytestring-0.12.2.0" = fetchurl {
    url = "https://hackage.haskell.org/package/bytestring-0.12.2.0/bytestring-0.12.2.0.tar.gz";
    sha256 = "18zvh1fpj8x4w35hrcp1l8cd9x7v401s17wn5l5vlbgwhdrimnif";
  };
  "containers-0.8" = fetchurl {
    url = "https://hackage.haskell.org/package/containers-0.8/containers-0.8.tar.gz";
    sha256 = "1n2bm64z66myhls9bm4yli3a2760c95abkih1d6q8vvvymzi5hdi";
  };
  "deepseq-1.5.1.0" = fetchurl {
    url = "https://hackage.haskell.org/package/deepseq-1.5.1.0/deepseq-1.5.1.0.tar.gz";
    sha256 = "0yz1b3c4fpa1pknwd64fba37wbr7mxzawd0han2ifq70mgiqfkiz";
  };
  "directory-1.3.10.0" = fetchurl {
    url = "https://hackage.haskell.org/package/directory-1.3.10.0/directory-1.3.10.0.tar.gz";
    sha256 = "1xz5ffxd0hn42481bgkgnshwqmshjq7b9cihw9q8zy6qkhglzrw0";
  };
  "exceptions-0.10.11" = fetchurl {
    url = "https://hackage.haskell.org/package/exceptions-0.10.11/exceptions-0.10.11.tar.gz";
    sha256 = "1v3gyzy3yjs4ph6jz97ivgddy0saa3rkmxsxfm9fdp7mzlb2z9ai";
  };
  "file-io-0.1.5" = fetchurl {
    url = "https://hackage.haskell.org/package/file-io-0.1.5/file-io-0.1.5.tar.gz";
    sha256 = "0nvxp3d7j2fdkfcvk5n7swc0id7c7gzp3g0jr4q4vpljqzj1j2ii";
  };
  "filepath-1.5.4.0" = fetchurl {
    url = "https://hackage.haskell.org/package/filepath-1.5.4.0/filepath-1.5.4.0.tar.gz";
    sha256 = "1bswvf1hrsslb8xlwvsccz12h5habrdpqq4zgcyjg4zm6b28dajl";
  };
  "happy-2.1.5" = fetchurl {
    url = "https://hackage.haskell.org/package/happy-2.1.5/happy-2.1.5.tar.gz";
    sha256 = "1i21bklax7fjh5l2a2yw1va0wx8ww1pf3f8082r53yavyqj2zy3s";
  };
  "happy-2.1.7" = fetchurl {
    url = "https://hackage.haskell.org/package/happy-2.1.7/happy-2.1.7.tar.gz";
    sha256 = "0aky5m9r3420h88ghq0qf9ck09g8ysr1aqlgb531vlc2n050yfcy";
  };
  "happy-lib-2.1.5" = fetchurl {
    url = "https://hackage.haskell.org/package/happy-lib-2.1.5/happy-lib-2.1.5.tar.gz";
    sha256 = "1swlva1h9shz8vwvi12b0dr66xrg627087n9p3scll5i5md6qnm2";
  };
  "happy-lib-2.1.7" = fetchurl {
    url = "https://hackage.haskell.org/package/happy-lib-2.1.7/happy-lib-2.1.7.tar.gz";
    sha256 = "0sgj004khhy95xlw514s7pl8vk02fmssh3sn7kxgmdgjlg2b49gn";
  };
  # Strategic Pivot Item 4 (w254-08): offline hscolour provisioning.
  # Hash corroborated two independent ways from the nixpkgs fixed-output
  # derivation for hscolour-1.25 (``mirror://hackage/hscolour-1.25.tar.gz``):
  # the derivation ``__json`` hash field AND the ATerm output-hash tuple
  # both name ``0z679khnmb6as1zcdb44n9qjk7in32jpm4ldscpqg7jrapd31kjl``,
  # which decodes (nix base32, LSB-first) to sha256
  # ``54ce30da55599e872fd38d927aa518369e2971b284acc67ed0caac6ae14cc77c``.
  "hscolour-1.25" = fetchurl {
    url = "https://hackage.haskell.org/package/hscolour-1.25/hscolour-1.25.tar.gz";
    sha256 = "0z679khnmb6as1zcdb44n9qjk7in32jpm4ldscpqg7jrapd31kjl";
  };
  "haskeline-0.8.3.0" = fetchurl {
    url = "https://hackage.haskell.org/package/haskeline-0.8.3.0/haskeline-0.8.3.0.tar.gz";
    sha256 = "119mcjmmxg18qvj8mbyn4dw0ashh3ypgbgy16ngn8pzxyj0x4mwi";
  };
  "hpc-0.7.0.2" = fetchurl {
    url = "https://hackage.haskell.org/package/hpc-0.7.0.2/hpc-0.7.0.2.tar.gz";
    sha256 = "17dnfs7wllcivxyl49gqn9xj1q94l43sbk57x8b690yjxh5ki0gh";
  };
  "libffi-clib-3.5.2" = fetchurl {
    url = "https://hackage.haskell.org/package/libffi-clib-3.5.2/libffi-clib-3.5.2.tar.gz";
    sha256 = "12wsws5fsq3khfxakppagi5730c38ahh1ngax3gyh9ppqhzgfqmn";
  };
  "mtl-2.3.1" = fetchurl {
    url = "https://hackage.haskell.org/package/mtl-2.3.1/mtl-2.3.1.tar.gz";
    sha256 = "19ywdksxkv4gfbf05xgpjbnnxd81mgxjnyl2h2vlqapyc35z2y11";
  };
  "os-string-2.0.8" = fetchurl {
    url = "https://hackage.haskell.org/package/os-string-2.0.8/os-string-2.0.8.tar.gz";
    sha256 = "11i62ysdlqjzajj5s7s6n696mqhflpfn1a251mxjwa1hvmwl4y82";
  };
  # NoFib SRC_DEPS staging (scripts/run_nofib.py `_NOFIB_SRC_DEPS`):
  # vendored Hackage sources compiled with `-i` on both the native and
  # JVM sides, so benchmarks importing non-boot units need no installed
  # package DB. `random-1.1` preserves the pre-1.2 `StdGen` stream the
  # `spectral/secretary` golden was recorded with; `random-1.3.1`
  # provides `System.Random.Stateful` (incl. `uniformByteArrayM`, which
  # `real/ben-raytrace` implements) for `real/ben-raytrace`.
  "parallel-3.2.2.0" = fetchurl {
    url = "https://hackage.haskell.org/package/parallel-3.2.2.0/parallel-3.2.2.0.tar.gz";
    sha256 = "1xkfi96w6yfpppd0nw1rnszdxmvifwzm699ilv6332ra3akm610p";
  };
  "parsec-3.1.18.0" = fetchurl {
    url = "https://hackage.haskell.org/package/parsec-3.1.18.0/parsec-3.1.18.0.tar.gz";
    sha256 = "1byha0j1i0h5wwzafm0csx0y8maga17r6my2z5w2ciki789rybs0";
  };
  "pretty-1.1.3.6" = fetchurl {
    url = "https://hackage.haskell.org/package/pretty-1.1.3.6/pretty-1.1.3.6.tar.gz";
    sha256 = "1s363nax6zxqs4bnciddsfc2sanv1lp4x02y58z3yzdgrciwq4pb";
  };
  "primitive-0.9.1.0" = fetchurl {
    url = "https://hackage.haskell.org/package/primitive-0.9.1.0/primitive-0.9.1.0.tar.gz";
    sha256 = "0xixplp2b5sh2sx6hqllhr8bcsd028v7ry2pibdwayrwh50xxd24";
  };
  "process-1.6.29.0" = fetchurl {
    url = "https://hackage.haskell.org/package/process-1.6.29.0/process-1.6.29.0.tar.gz";
    sha256 = "1d2cksvl49rjic0wm146f767kr512hhlbv0k9h8b7kkv1k7mg7ap";
  };
  "random-1.1" = fetchurl {
    url = "https://hackage.haskell.org/package/random-1.1/random-1.1.tar.gz";
    sha256 = "0nis3lbkp8vfx8pkr6v7b7kr5m334bzb0fk9vxqklnp2aw8a865p";
  };
  "random-1.3.1" = fetchurl {
    url = "https://hackage.haskell.org/package/random-1.3.1/random-1.3.1.tar.gz";
    sha256 = "0d8snwlrq8x4r197q1igpvwhrdbyc9wfry3qlsiczc35ya1sqh6q";
  };
  "semaphore-compat-1.0.0" = fetchurl {
    url = "https://hackage.haskell.org/package/semaphore-compat-1.0.0/semaphore-compat-1.0.0.tar.gz";
    sha256 = "1qnrdqayrdazmsflh37p1igd25nh1cfgn4k1v3jwwb0w0amnyvhw";
  };
  "stm-2.5.3.1" = fetchurl {
    url = "https://hackage.haskell.org/package/stm-2.5.3.1/stm-2.5.3.1.tar.gz";
    sha256 = "1rrh4s07vav9mlhpqsq9r6r0gh3f4k8g1gjlx63ngkpdj59ldc7b";
  };
  "splitmix-0.1.3.2" = fetchurl {
    url = "https://hackage.haskell.org/package/splitmix-0.1.3.2/splitmix-0.1.3.2.tar.gz";
    sha256 = "136yjj3vsqrks5h80dvz43928ydffjv724fkswk6b8gm625lw7d6";
  };
  "template-haskell-lift-0.1.0.0" = fetchurl {
    url = "https://hackage.haskell.org/package/template-haskell-lift-0.1.0.0/template-haskell-lift-0.1.0.0.tar.gz";
    sha256 = "09zilw0nbjmn1k688l058183rwa3br0fvh3x8jxqygjh3011w8ps";
  };
  "template-haskell-quasiquoter-0.1.0.0" = fetchurl {
    url = "https://hackage.haskell.org/package/template-haskell-quasiquoter-0.1.0.0/template-haskell-quasiquoter-0.1.0.0.tar.gz";
    sha256 = "06zm27d72faad2ln7xn7d3kmvy04hq663a1q75cp7yyyca7fgjhf";
  };
  "terminfo-0.4.1.7" = fetchurl {
    url = "https://hackage.haskell.org/package/terminfo-0.4.1.7/terminfo-0.4.1.7.tar.gz";
    sha256 = "16mm5cb48aiqxv6634b3xwjw197g784631yfqicnysixg9vh54dn";
  };
  "text-2.1.3" = fetchurl {
    url = "https://hackage.haskell.org/package/text-2.1.3/text-2.1.3.tar.gz";
    sha256 = "17gqrvcw7hsm64560dypvmvpqfn1zwb772fllwbn9b4x7vj1xfxi";
  };
  "time-1.15" = fetchurl {
    url = "https://hackage.haskell.org/package/time-1.15/time-1.15.tar.gz";
    sha256 = "0632fg4n4psg4b756fhs6cq0yspyb6k5n3nvpql6bycsbj7i78jg";
  };
  "transformers-0.6.1.2" = fetchurl {
    url = "https://hackage.haskell.org/package/transformers-0.6.1.2/transformers-0.6.1.2.tar.gz";
    sha256 = "1db1gr4dkz1gi5q3fvqlv83qg5r5x89cmk8y9affa3n433xmrn1z";
  };
  "unboxed-ref-0.4.0.0" = fetchurl {
    url = "https://hackage.haskell.org/package/unboxed-ref-0.4.0.0/unboxed-ref-0.4.0.0.tar.gz";
    sha256 = "0gvpp35mzx6ydwhwqdv319pl4yw7g4pyayciry83lnh3a3asisv4";
  };
  "unix-2.8.8.0" = fetchurl {
    url = "https://hackage.haskell.org/package/unix-2.8.8.0/unix-2.8.8.0.tar.gz";
    sha256 = "0gjsg9w6psn1gqzkc8akv5a2343fc3x7dlr25xb1lwzbpyixwa51";
  };
  "xhtml-3000.2.2.1" = fetchurl {
    url = "https://hackage.haskell.org/package/xhtml-3000.2.2.1/xhtml-3000.2.2.1.tar.gz";
    sha256 = "0939kwpinq6l4n3nyvd1gzyl7f83gymw0wzqndlgy1yc7q0nkj2w";
  };
}
