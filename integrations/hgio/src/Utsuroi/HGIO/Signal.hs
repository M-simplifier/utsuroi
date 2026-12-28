-- | Interpret an Utsuroi signal directly in a typed HGIO shader.
module Utsuroi.HGIO.Signal (shaderOps, selectOps) where

import GameIO.Graphics.Shader (Expr (Compare), FloatComparison (Less))
import GameIO.Graphics.Surface qualified as S
import Utsuroi.Signal (Ops (..))

-- | Works in both vertex and fragment stages. The comparison uses an HGIO
-- branch, so only the selected expression is evaluated. As with other
-- shader control flow, put derivatives outside nonuniform branches.
shaderOps :: Ops (S.Scalar local stage)
shaderOps = Ops S.saturate S.fract (\a b yes no -> S.branch (Compare Less a b) yes no)

-- | Use for Utsuroi.Optics with fragment derivatives. Both operands
-- execute, keeping derivatives out of divergent branches. Only use with
-- expressions whose unselected operands are also safe to evaluate.
selectOps :: Ops (S.Scalar local stage)
selectOps = Ops S.saturate S.fract (\a b -> S.choose (Compare Less a b))
