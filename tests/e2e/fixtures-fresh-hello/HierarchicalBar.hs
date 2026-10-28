-- SPDX-License-Identifier: Apache-2.0
module Foo.Bar (greet) where

greet :: IO ()
greet = putStrLn "Hello nested!"
