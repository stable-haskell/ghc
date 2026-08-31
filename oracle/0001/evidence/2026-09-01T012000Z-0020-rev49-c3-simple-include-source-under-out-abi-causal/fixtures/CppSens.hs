-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
module CppSens (payload) where
#include "payload.h"
payload :: Int
payload = PAYLOAD_VALUE
