-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Goal29 v1.11 single-word non-tail frame family helper.
--
-- Thin worker-payload wrapper over 'IntNonTailCallFrame': run
-- 'projectIntNonTailCallFrame' with the same arguments, then return
-- 'encodeNonTailCallPlan' of the resulting 'NonTailCallPlan'. The
-- returned text is the canonical sidecar wrapper with exact sorted
-- keys @entry, entry_info, kind, resume, resume_info@. Any refusal
-- from the projector propagates unchanged; this helper adds no
-- fallback and no name guessing.
module IntNonTailCallFrameFamily
  ( projectIntNonTailCallFrameSidecar
  ) where

import IntNonTailCallFrame (encodeNonTailCallPlan, projectIntNonTailCallFrame)
import Jstg.Ast (AstDoc, AstIdent)
import PlanAdmission (MethodSpec, WantedWorker)
import PlanModel (TargetBinding)

-- | Project the retained single-word non-tail worker and encode the
-- resulting pair as the canonical sidecar wrapper text.
projectIntNonTailCallFrameSidecar
  :: WantedWorker -> MethodSpec -> String -> String
  -> (AstIdent -> Either String TargetBinding)
  -> AstDoc -> Either String String
projectIntNonTailCallFrameSidecar wanted method docHash sourceHash resolve doc =
  encodeNonTailCallPlan
    <$> projectIntNonTailCallFrame wanted method docHash sourceHash resolve doc
