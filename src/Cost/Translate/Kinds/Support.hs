module Cost.Translate.Kinds.Support (kindDeclarations) where

import Cost.Translate.Kinds.Lifting (lifting)
import Cost.Translate.Kinds.Mapping (mapping)
import Cost.Translate.Kinds.Requirements
    ( generatedRequirements
    , shapeRequirements
    )
import Cost.Translate.Output qualified as O

kindDeclarations :: [(O.Ty, String, String, String)] -> [O.Decl]
kindDeclarations cases =
    mapping
        "Rep"
        "M.Rep"
        repBuiltins
        [(kind, s, t) | (kind, s, t, _) <- cases]
        ++ mapping
            "Dem"
            "M.Dem"
            demBuiltins
            [(kind, t, d) | (kind, _, t, d) <- cases]
        ++ lifting "Repr" "RepOf" "M.Repr"
        ++ lifting "Demand" "DemOf" "M.Demand"
        ++ generatedRequirements
        ++ shapeRequirements
        ++ constraintSupport
    where
        typ = O.t "Type"
        repBuiltins =
            [ (O.arrow typ typ, "[]", "L.ListT")
            , (O.arrow typ typ, "Maybe", "M.MaybeT")
            , (O.arrows [typ, typ] typ, "(,)", "M.PairT")
            ]
        demBuiltins =
            [ (O.arrow typ typ, "L.ListT", "L.ListD")
            , (O.arrow typ typ, "M.MaybeT", "M.MaybeD")
            , (O.arrows [typ, typ] typ, "M.PairT", "M.PairD")
            ]

constraintSupport :: [O.Decl]
constraintSupport =
    [ O.sig
        "withConstraint"
        (O.qualified [c] (O.arrows [O.tc "Proxy" [c], O.qualified [c] r] r))
    , O.val "withConstraint" [O.p "_", O.p "body"] (O.v "body")
    ]
    where
        c = O.t "c"
        r = O.t "r"
