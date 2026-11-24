# SPDX-License-Identifier: Apache-2.0
# Demo Highlights application source tarballs (WO72).
# Fetched from Hackage 2026-11-23; hashes verified against live downloads.
# alex/happy pins cross-checked byte-identical with nix/hackage-tarballs.nix.
# The Cabal 3.17 stack ships via cabal-src git (see nix/cabal-install-317.nix),
# not Hackage; its rev is recorded in nix/demo-highlights-lock.json.
# Cabal-syntax-3.8.1.0 is the executable differential substrate for the
# cabal-install acceptance slices (3.17 units ship via cabal-src).
# atomic-counter-0.1.2.3 closes directory-ospath-streaming (tar pack).
{ fetchurl }:
{
  "aeson-2.2.5.1" = fetchurl {
    url = "https://hackage.haskell.org/package/aeson-2.2.5.1/aeson-2.2.5.1.tar.gz";
    sha256 = "0xdfpvsv9b2fbgz8qkjzlva7xgp3madkp80kpxyqgn5vq18dd0pa";
  };
  "alex-3.5.4.0" = fetchurl {
    url = "https://hackage.haskell.org/package/alex-3.5.4.0/alex-3.5.4.0.tar.gz";
    sha256 = "1plasa0h85dfcga2h4yd1bqfi8smx4ghscyg299nh3lhqkr71sm9";
  };
  "async-2.2.5" = fetchurl {
    url = "https://hackage.haskell.org/package/async-2.2.5/async-2.2.5.tar.gz";
    sha256 = "1xqnixmcxbird7rxl124bn5swpyyxxx2jxpdsbx2l8drp8z4f60q";
  };
  "atomic-counter-0.1.2.3" = fetchurl {
    url = "https://hackage.haskell.org/package/atomic-counter-0.1.2.3/atomic-counter-0.1.2.3.tar.gz";
    sha256 = "016gyi2nzgr0lyd3g99snjjh49i2hgs8kbrjprn4439w3cwn6jyf";
  };
  "base16-bytestring-1.0.2.0" = fetchurl {
    url = "https://hackage.haskell.org/package/base16-bytestring-1.0.2.0/base16-bytestring-1.0.2.0.tar.gz";
    sha256 = "1167f9jaivnabn6kg2gc421ac9njb67fr4v0adbj3qph7qa92nhx";
  };
  "base64-bytestring-1.2.1.0" = fetchurl {
    url = "https://hackage.haskell.org/package/base64-bytestring-1.2.1.0/base64-bytestring-1.2.1.0.tar.gz";
    sha256 = "1ja9vkgnpkzaw8gz6sm5jmgha6wg3m1j281m0nv1w9yyxlqfvy7v";
  };
  "Cabal-3.8.1.0" = fetchurl {
    url = "https://hackage.haskell.org/package/Cabal-3.8.1.0/Cabal-3.8.1.0.tar.gz";
    sha256 = "0236fddzhalsr2gjbjsk92rgh8866fks28r04g8fbmzkqbkcnr3l";
  };
  "cabal-install-solver-3.8.1.0" = fetchurl {
    url = "https://hackage.haskell.org/package/cabal-install-solver-3.8.1.0/cabal-install-solver-3.8.1.0.tar.gz";
    sha256 = "1rzzi3jx5ivxy43vdg460fsbn1p2v5br1havcara65vmqgv6j8yz";
  };
  "Cabal-syntax-3.8.1.0" = fetchurl {
    url = "https://hackage.haskell.org/package/Cabal-syntax-3.8.1.0/Cabal-syntax-3.8.1.0.tar.gz";
    sha256 = "03yfk3b2sjmqpxmvx3mj185nifiaqapvc8hmbx4825z0kyqxvs07";
  };
  "citeproc-0.9.0.1" = fetchurl {
    url = "https://hackage.haskell.org/package/citeproc-0.9.0.1/citeproc-0.9.0.1.tar.gz";
    sha256 = "1s1gdd7piwssp5b6bwbfyp9sfna052v3rayav7di44yapm5dazmr";
  };
  "commonmark-0.2.6.1" = fetchurl {
    url = "https://hackage.haskell.org/package/commonmark-0.2.6.1/commonmark-0.2.6.1.tar.gz";
    sha256 = "0wwh0smqdmyb1qa992d0jva24yml4lxmmwr3av3c8s0xh3z7vkpv";
  };
  "commonmark-extensions-0.2.8" = fetchurl {
    url = "https://hackage.haskell.org/package/commonmark-extensions-0.2.8/commonmark-extensions-0.2.8.tar.gz";
    sha256 = "0h6rlwsaaiiyfw4cw4wkczds8abyyxg07r1q9ir37hfv884rv56z";
  };
  "commonmark-pandoc-0.2.3" = fetchurl {
    url = "https://hackage.haskell.org/package/commonmark-pandoc-0.2.3/commonmark-pandoc-0.2.3.tar.gz";
    sha256 = "187gkvv0pp7bb8np8nns80aqprd2zpw7hxp9knvylckayysgig5l";
  };
  "cryptohash-sha256-0.11.102.1" = fetchurl {
    url = "https://hackage.haskell.org/package/cryptohash-sha256-0.11.102.1/cryptohash-sha256-0.11.102.1.tar.gz";
    sha256 = "1xkb7iqplbw4fy1122p79xf1zcb7k44rl0wmfj1q06l7cdqxr9vk";
  };
  "Diff-1.0.2" = fetchurl {
    url = "https://hackage.haskell.org/package/Diff-1.0.2/Diff-1.0.2.tar.gz";
    sha256 = "11ad6ng3pqjb9dixnqk35bpgzjzva7ifnnjjlz0z5xzbsp9jcznd";
  };
  "directory-ospath-streaming-0.2.2" = fetchurl {
    url = "https://hackage.haskell.org/package/directory-ospath-streaming-0.2.2/directory-ospath-streaming-0.2.2.tar.gz";
    sha256 = "1xsfaps14pm68qfva4crqsmpqqcl8yjxrv514a6mxc9xw6z8zphs";
  };
  "doclayout-0.5.0.3" = fetchurl {
    url = "https://hackage.haskell.org/package/doclayout-0.5.0.3/doclayout-0.5.0.3.tar.gz";
    sha256 = "1sa8gm9iilwmmhdabdgjv2l3cqsp33gszyz6997ldr3kh4kydpsj";
  };
  "doctemplates-0.11.1" = fetchurl {
    url = "https://hackage.haskell.org/package/doctemplates-0.11.1/doctemplates-0.11.1.tar.gz";
    sha256 = "0w6cl5063yljz0iz2wr9x1qp6f4jk5sw7d939a6m3hbh4sgalkxp";
  };
  "echo-0.1.4" = fetchurl {
    url = "https://hackage.haskell.org/package/echo-0.1.4/echo-0.1.4.tar.gz";
    sha256 = "0hqfdd4kvpp59cjjv790bkf72yqr9xjfqlbjcrdsc9a8j3r1pzn9";
  };
  "ed25519-0.0.5.0" = fetchurl {
    url = "https://hackage.haskell.org/package/ed25519-0.0.5.0/ed25519-0.0.5.0.tar.gz";
    sha256 = "0v8msqvgzimhs7p5ri25hrb1ni2wvisl5rmdxy89fc59py79b9fq";
  };
  "edit-distance-0.2.2.1" = fetchurl {
    url = "https://hackage.haskell.org/package/edit-distance-0.2.2.1/edit-distance-0.2.2.1.tar.gz";
    sha256 = "0jkca97zyv23yyilp3jydcrzxqhyk27swhzh82llvban5zp8b21y";
  };
  "emojis-0.1.6" = fetchurl {
    url = "https://hackage.haskell.org/package/emojis-0.1.6/emojis-0.1.6.tar.gz";
    sha256 = "0rgj1f6bcq9dfrh604w9zl0azijhhgky39jm32nxrl2cjx3wwxl2";
  };
  "fgl-5.8.3.1" = fetchurl {
    url = "https://hackage.haskell.org/package/fgl-5.8.3.1/fgl-5.8.3.1.tar.gz";
    sha256 = "0brn82y7gc2a09fdzfm45ha4s3q4rb9mxiaq793zi1pjsf217xq2";
  };
  "ghcup-0.2.6.2" = fetchurl {
    url = "https://hackage.haskell.org/package/ghcup-0.2.6.2/ghcup-0.2.6.2.tar.gz";
    sha256 = "0wsi9gf17hk9q9zz2zw1y4da68k1h016yk3hp7lyx9k7ba7s5fv2";
  };
  "gridtables-0.1.1.1" = fetchurl {
    url = "https://hackage.haskell.org/package/gridtables-0.1.1.1/gridtables-0.1.1.1.tar.gz";
    sha256 = "0csj5mxpg5hl7qxwa166nkpxi72ikh16hzh3hbg2v24bx4irhg79";
  };
  "hackage-security-0.6.3.1" = fetchurl {
    url = "https://hackage.haskell.org/package/hackage-security-0.6.3.1/hackage-security-0.6.3.1.tar.gz";
    sha256 = "05sckvvwj10krkhp1457mgp1hgq45p7r2sp850g3b5689i91mvqx";
  };
  "haddock-library-1.11.0" = fetchurl {
    url = "https://hackage.haskell.org/package/haddock-library-1.11.0/haddock-library-1.11.0.tar.gz";
    sha256 = "02m2pr1jyn0k86bjqksn2vrpyv0y40sj3rq5svcs5c3qlg4mw1vw";
  };
  "happy-2.1.7" = fetchurl {
    url = "https://hackage.haskell.org/package/happy-2.1.7/happy-2.1.7.tar.gz";
    sha256 = "0aky5m9r3420h88ghq0qf9ck09g8ysr1aqlgb531vlc2n050yfcy";
  };
  "happy-lib-2.1.7" = fetchurl {
    url = "https://hackage.haskell.org/package/happy-lib-2.1.7/happy-lib-2.1.7.tar.gz";
    sha256 = "0sgj004khhy95xlw514s7pl8vk02fmssh3sn7kxgmdgjlg2b49gn";
  };
  "hscolour-1.25" = fetchurl {
    url = "https://hackage.haskell.org/package/hscolour-1.25/hscolour-1.25.tar.gz";
    sha256 = "0z679khnmb6as1zcdb44n9qjk7in32jpm4ldscpqg7jrapd31kjl";
  };
  "HTTP-4000.4.1" = fetchurl {
    url = "https://hackage.haskell.org/package/HTTP-4000.4.1/HTTP-4000.4.1.tar.gz";
    sha256 = "0lyl5lpkk51xn3dfndh8ksgvwcdsviyigmsnp3d28lbpxkpxhcfz";
  };
  "ipynb-0.2" = fetchurl {
    url = "https://hackage.haskell.org/package/ipynb-0.2/ipynb-0.2.tar.gz";
    sha256 = "1iwia4sxg40m4d290gys72wabqmkqx24ywsaranwzk2wx5s3sx4s";
  };
  "jira-wiki-markup-1.5.1" = fetchurl {
    url = "https://hackage.haskell.org/package/jira-wiki-markup-1.5.1/jira-wiki-markup-1.5.1.tar.gz";
    sha256 = "0875x0x8v92zh89m28xq3y8gb9c8ca7dm790zczipkrwkhv3v8lw";
  };
  "lukko-0.1.1.2" = fetchurl {
    url = "https://hackage.haskell.org/package/lukko-0.1.1.2/lukko-0.1.1.2.tar.gz";
    sha256 = "1lh7cv0fqbrn8sf54xz74wq991bl8p67jcyq4ing3khcvh9x2yca";
  };
  "network-uri-2.6.4.2" = fetchurl {
    url = "https://hackage.haskell.org/package/network-uri-2.6.4.2/network-uri-2.6.4.2.tar.gz";
    sha256 = "0a3jg6aykwm1yw32nh137hi6r86w2640xwl1p18352bf29rqj64w";
  };
  "pandoc-3.7.0.2" = fetchurl {
    url = "https://hackage.haskell.org/package/pandoc-3.7.0.2/pandoc-3.7.0.2.tar.gz";
    sha256 = "1l33amh5dkbxbgicvk4hh231b8x36fb90jlpxmgqwfqldk7j3lmz";
  };
  "pandoc-types-1.23.1.2" = fetchurl {
    url = "https://hackage.haskell.org/package/pandoc-types-1.23.1.2/pandoc-types-1.23.1.2.tar.gz";
    sha256 = "16si06wlmk7x8br8nzd628pdgk72k0jl552xrkkdq965m2yavpc1";
  };
  "parsec-3.1.18.0" = fetchurl {
    url = "https://hackage.haskell.org/package/parsec-3.1.18.0/parsec-3.1.18.0.tar.gz";
    sha256 = "1byha0j1i0h5wwzafm0csx0y8maga17r6my2z5w2ciki789rybs0";
  };
  "pretty-1.1.3.6" = fetchurl {
    url = "https://hackage.haskell.org/package/pretty-1.1.3.6/pretty-1.1.3.6.tar.gz";
    sha256 = "1s363nax6zxqs4bnciddsfc2sanv1lp4x02y58z3yzdgrciwq4pb";
  };
  "QuickCheck-2.16.0.0" = fetchurl {
    url = "https://hackage.haskell.org/package/QuickCheck-2.16.0.0/QuickCheck-2.16.0.0.tar.gz";
    sha256 = "1h02m26hvhfcs82rrfmfznwh4vj799gn55kysmv3sr8ixak3ymhb";
  };
  "regex-base-0.94.0.3" = fetchurl {
    url = "https://hackage.haskell.org/package/regex-base-0.94.0.3/regex-base-0.94.0.3.tar.gz";
    sha256 = "1gs76xbda39gq8wzb8as3y49npa93vfrndf4q78hsyccb7p2vjp8";
  };
  "regex-tdfa-1.3.2.7" = fetchurl {
    url = "https://hackage.haskell.org/package/regex-tdfa-1.3.2.7/regex-tdfa-1.3.2.7.tar.gz";
    sha256 = "0qm8z769lzhqlbhv419j6xygrg01f5fxlzk21s7vsfvhrg8516wh";
  };
  "resolv-0.2.0.2" = fetchurl {
    url = "https://hackage.haskell.org/package/resolv-0.2.0.2/resolv-0.2.0.2.tar.gz";
    sha256 = "0jz798kliih4lb16s9bjk7sa9034x1qhyrr8z9sp6ahkz4yjh3c8";
  };
  "semigroups-0.20.1" = fetchurl {
    url = "https://hackage.haskell.org/package/semigroups-0.20.1/semigroups-0.20.1.tar.gz";
    sha256 = "1zlg6j3isiiqa7jlb0sl4wzs3m9ikif5y53rd9z7ghwp8ci72k5z";
  };
  "ShellCheck-0.11.0" = fetchurl {
    url = "https://hackage.haskell.org/package/ShellCheck-0.11.0/ShellCheck-0.11.0.tar.gz";
    sha256 = "003lhhmaqbzvddw2im4ki5vz6v4imd8f5cp470gk122p36f2x9w1";
  };
  "skylighting-0.14.7" = fetchurl {
    url = "https://hackage.haskell.org/package/skylighting-0.14.7/skylighting-0.14.7.tar.gz";
    sha256 = "07q087vryki5dklha90bh7v36a70rf8ii3k1ggdgfnms1b76ppq5";
  };
  "skylighting-core-0.14.7" = fetchurl {
    url = "https://hackage.haskell.org/package/skylighting-core-0.14.7/skylighting-core-0.14.7.tar.gz";
    sha256 = "1gbxmdfmbjpnwva9r4vak3c98prpplk0zqcsh5lwpda389xvqkz0";
  };
  "syb-0.7.4" = fetchurl {
    url = "https://hackage.haskell.org/package/syb-0.7.4/syb-0.7.4.tar.gz";
    sha256 = "0gysqpj6mjxcbq9r6zxmz7i8163pd2i3gl6vrz0718b77yccmjnx";
  };
  "tar-0.7.2.0" = fetchurl {
    url = "https://hackage.haskell.org/package/tar-0.7.2.0/tar-0.7.2.0.tar.gz";
    sha256 = "0pldp10ky9wpiicg5nf795i8lizlxyi5m02f6bsaqkh252q7fknq";
  };
  "texmath-0.12.10.3" = fetchurl {
    url = "https://hackage.haskell.org/package/texmath-0.12.10.3/texmath-0.12.10.3.tar.gz";
    sha256 = "0xpv5zxaixn2kkc3kn547jg7rkg6bl2mrmxiwvxf2r0qgj4kmr2p";
  };
  "transformers-0.6.1.2" = fetchurl {
    url = "https://hackage.haskell.org/package/transformers-0.6.1.2/transformers-0.6.1.2.tar.gz";
    sha256 = "1db1gr4dkz1gi5q3fvqlv83qg5r5x89cmk8y9affa3n433xmrn1z";
  };
  "typst-0.8.1" = fetchurl {
    url = "https://hackage.haskell.org/package/typst-0.8.1/typst-0.8.1.tar.gz";
    sha256 = "1234gmz8f4daj06dgfn7h3jrzbvv9dfxbpqsgqlhzm8zna1p7jgr";
  };
  "xhtml-3000.2.2.1" = fetchurl {
    url = "https://hackage.haskell.org/package/xhtml-3000.2.2.1/xhtml-3000.2.2.1.tar.gz";
    sha256 = "0939kwpinq6l4n3nyvd1gzyl7f83gymw0wzqndlgy1yc7q0nkj2w";
  };
  "zlib-0.7.1.1" = fetchurl {
    url = "https://hackage.haskell.org/package/zlib-0.7.1.1/zlib-0.7.1.1.tar.gz";
    sha256 = "1hf1csbc5gb6yipqydkqydlyr5yalpxrb8fyml0fhjwjxl0sp5dz";
  };
}
