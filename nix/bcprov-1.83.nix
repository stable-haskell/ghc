# SPDX-License-Identifier: Apache-2.0
#
# Bouncy Castle provider 1.83 (MD5 Fingerprint bridge, Goal 0024).
# Pinned Maven artifact; upstream JAR used intact beside the RTS (no shading).
#
# License (artifact): MIT-style, Copyright (c) 2000-2023 The Legion of the
#   Bouncy Castle Inc. (https://www.bouncycastle.org). Complete text retained
#   in nix/bcprov-1.83.LICENSE.txt, reassembled in document order from the
#   constant-pool strings of org/bouncycastle/LICENSE.class inside the
#   verified artifact below (all MIT sentences present; no extra download).
#   Root-verified against official sidecars and source tag
#   d4cc9614fc849e840ffdc7941f4a2941131d0c9c.
# Artifact: org.bouncycastle:bcprov-jdk18on:1.83, 8492458 bytes.
# SHA256 (hex): 82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb
# Verified fetched from repo1.maven.org (repo.maven.apache.org mirror listed).
# No Nix fetch/provenance claim until a qualified Nix materialization.
{ fetchurl }:
fetchurl {
  urls = [
    "https://repo1.maven.org/maven2/org/bouncycastle/bcprov-jdk18on/1.83/bcprov-jdk18on-1.83.jar"
    "https://repo.maven.apache.org/maven2/org/bouncycastle/bcprov-jdk18on/1.83/bcprov-jdk18on-1.83.jar"
  ];
  sha256 = "1yxavbc4ayi2i9p7gp32jzqai6cb1brbjdkd9y3vrhv6ywm3mkw2";
}
