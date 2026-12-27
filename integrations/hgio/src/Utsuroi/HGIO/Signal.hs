-- | Interpret an Utsuroi signal directly in a typed HGIO shader.
module Utsuroi.HGIO.Signal (shaderOps) where

import GameIO.Graphics.Shader (Expr (Compare), FloatComparison (Less))
import GameIO.Graphics.Surface qualified as S
import Utsuroi.Signal (Ops (..))

-- | Works in both vertex and fragment stages. The comparison uses an HGIO
-- branch, so only the selected expression is evaluated. As with other
-- shader control flow, put derivatives outside nonuniform branches.
shaderOps :: Ops (S.Scalar local stage)
shaderOps = Ops S.saturate S.fract (\a b yes no -> S.branch (Compare Less a b) yes no)
