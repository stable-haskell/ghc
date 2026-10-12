-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import PinnedContents (pinnedContents)

main :: IO ()
main = pinnedContents >>= print
