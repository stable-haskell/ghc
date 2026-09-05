-- SPDX-License-Identifier: Apache-2.0
-- Target used with --frontend Ac8FrontendRw.
--
-- 2026-09-06 tenth AC10 review, finding 1. The comment here used to say the
-- pipeline is replaced so adapter STG is not produced. That was false: a
-- frontend plugin that DRIVES the pipeline (setTargets + load) emits adapter
-- STG like any other compile, and its Core pass's rewrite is visible in it.
module Ac8FrontendTarget (n) where

n :: Int
n = 777
