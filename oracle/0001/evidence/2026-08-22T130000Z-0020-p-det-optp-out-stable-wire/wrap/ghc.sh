#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
exec "/nix/store/kmq6qdcg0yq6r4awf02dgq003n42r6zk-python3-3.14.7/bin/python3.14" "/nix/store/6276wphlilj62759c2s64s82czhn3zd7-ghc-jvm-native-oracle-9.14/e4-host-ghc/bin/optp_out_stable.py" --real-ghc "/nix/store/6276wphlilj62759c2s64s82czhn3zd7-ghc-jvm-native-oracle-9.14/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc" --out "/nix/store/6276wphlilj62759c2s64s82czhn3zd7-ghc-jvm-native-oracle-9.14" -- "$@"
