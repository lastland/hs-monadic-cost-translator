module Cost.Translate.Frontend.Expression.Evidence
    ( ExpressionEvidence (..)
    , checkedExpressions
    ) where

import Cost.Translate.ScalarTypes (closedScalar)
import Cost.Translate.TypeEvidence (SourceKey)
import Data.Map.Strict qualified as Map
import GHC (Type)
import GHC.Core qualified as Core
import GHC.Core.TyCo.Rep (scaledThing)
import GHC.Core.Type (splitFunTys)
import GHC.Core.Utils (exprType)
import GHC.Tc.Utils.TcType (tcSplitSigmaTy)

data ExpressionEvidence = ExpressionEvidence
    { occurrenceTypes :: Map.Map SourceKey Type
    , closedScalarTypes :: Map.Map SourceKey Type
    }

checkedExpressions ::
    Map.Map SourceKey Core.CoreExpr ->
    ExpressionEvidence
checkedExpressions cores =
    ExpressionEvidence types (Map.filter closedScalarType types)
    where
        types = Map.map exprType cores

closedScalarType :: Type -> Bool
closedScalarType ty =
    null variables
        && null predicates
        && all closedScalar (result : map scaledThing arguments)
    where
        (variables, predicates, body) = tcSplitSigmaTy ty
        (arguments, result) = splitFunTys body
