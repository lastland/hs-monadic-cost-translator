module Cost.Translate.Kinds.Support (kindDeclarations) where

import Cost.Translate.Builtins (TypeBuiltin (..), containerBuiltins)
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
            [ (kind, source, target)
            | (kind, source, target, _) <- builtins
            ]
        demBuiltins =
            [ (kind, target, demand)
            | (kind, _, target, demand) <- builtins
            ]
        builtins =
            [ ( O.arrows (replicate (builtinArity entry) typ) typ
              , builtinSource entry
              , target
              , demand
              )
            | entry <- containerBuiltins
            , Just (target, demand) <- [builtinRepresentation entry]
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
