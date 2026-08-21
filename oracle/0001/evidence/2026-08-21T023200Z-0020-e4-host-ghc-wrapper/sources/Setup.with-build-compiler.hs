-- SPDX-License-Identifier: BSD-3-Clause
-- cabal-install/src/Distribution/Client/Setup.hs:1049-1063 cabal-src 01d053ac
  , option
      "W"
      ["with-build-compiler", "with-build-hc"]
      "give the path to the compiler for the build stage"
      configBuildHcPath
      (\v flags -> flags{configBuildHcPath = v})
      (reqArgFlag "PATH")
  , option
      ""
      ["with-build-hc-pkg"]
      "give the path to the package tool for the build stage"
      configBuildHcPkg
      (\v flags -> flags{configBuildHcPkg = v})
      (reqArgFlag "PATH")
  ]
