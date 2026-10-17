-- SPDX-License-Identifier: Apache-2.0
module Main where

import Worker (applySucc)

main :: IO ()
main = print (applySucc 41)
