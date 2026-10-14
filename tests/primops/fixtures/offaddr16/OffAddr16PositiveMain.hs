-- SPDX-License-Identifier: Apache-2.0
module Main where

import OffAddr16Positive (offAddr16Positive)

main :: IO ()
main = do
  (signedMin, unsignedMax, byteSignedMin, byteUnsigned) <- offAddr16Positive
  print signedMin
  print unsignedMax
  print byteSignedMin
  print byteUnsigned
