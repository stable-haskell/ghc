-- SPDX-License-Identifier: Apache-2.0
main = print second
  where
    first :: Int
    second :: Int
    (first, second) = (3 + 4, 5 + 6)
