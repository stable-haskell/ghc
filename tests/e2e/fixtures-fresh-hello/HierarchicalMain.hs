-- SPDX-License-Identifier: Apache-2.0
module Main where

import qualified Foo.Bar as Bar

main :: IO ()
main = Bar.greet
