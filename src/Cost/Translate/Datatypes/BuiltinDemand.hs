module Cost.Translate.Datatypes.BuiltinDemand (builtinDemandSupport) where

import Cost.Translate.Builtins
    ( consTarget
    , justTarget
    , nilTarget
    , nothingTarget
    , pairTarget
    )
import Cost.Translate.Datatypes.DemandSupport
import Cost.Translate.Output (patternFor)
import Cost.Translate.Output qualified as O

builtinDemandSupport :: [O.Decl]
builtinDemandSupport = [listDemand, maybeDemand, pairDemand]

listDemand :: O.Decl
listDemand =
    O.instanceD
        (O.qualified [generatedDemand a] (generatedDemand (O.tc "L.ListT" [a])))
        [ O.val generationName [O.p "_", O.conP nilTarget []] nilDemand
        , O.val
            generationName
            [O.p budgetName, patternFor consTarget [headName, tailName]]
            (O.applicative (O.v "L.ConsD") fields)
        , shrinkTwo consTarget "L.ConsD" headName tailName "dh" "dt"
        , emptyShrink
        ]
    where
        headName = "h"
        fields = [field half headName, field half tailName]
        nilDemand = O.ret (O.v "L.NilD")

maybeDemand :: O.Decl
maybeDemand =
    O.instanceD
        (O.qualified [generatedDemand a] target)
        [ O.val
            generationName
            [O.p "_", O.conP nothingTarget []]
            (O.ret (O.v "M.NothingD"))
        , O.val
            generationName
            [O.p budgetName, justPattern]
            (O.applicative (O.v justDemand) [field (O.v budgetName) tailName])
        , O.val
            shrinkName
            [justPattern, patternFor justDemand [demandName]]
            (O.listComp smaller [("s", shrunk tailName demandName)])
        , emptyShrink
        ]
    where
        target = generatedDemand (O.tc "M.MaybeT" [a])
        justPattern = patternFor justTarget [tailName]
        justDemand = "M.JustD"
        demandName = "d"
        smaller = O.call justDemand [O.v "s"]

pairDemand :: O.Decl
pairDemand =
    O.instanceD
        ( O.qualified
            [generatedDemand a, generatedDemand b]
            (generatedDemand (O.tc pairTarget [a, b]))
        )
        [ O.val
            generationName
            [O.p budgetName, patternFor pairTarget [firstField, secondField]]
            (O.applicative (O.v "M.PairD") fields)
        , shrinkTwo pairTarget "M.PairD" firstField secondField "da" "db"
        ]
    where
        firstField = "a"
        secondField = "b"
        fields = [field half firstField, field half secondField]

a, b :: O.Ty
a = O.t "a"
b = O.t "b"

tailName :: String
tailName = "t"

half :: O.Expr
half = O.op "div" (O.v budgetName) (O.integer 2)

shrinkTwo :: String -> String -> String -> String -> String -> String -> O.Decl
shrinkTwo con demand x y dx dy =
    O.val
        shrinkName
        [patternFor con [x, y], patternFor demand [dx, dy]]
        $ O.op
            "++"
            ( O.listComp
                (O.call demand [O.v smaller, O.v dy])
                [(smaller, shrunk x dx)]
            )
            ( O.listComp
                (O.call demand [O.v dx, O.v smaller])
                [(smaller, shrunk y dy)]
            )
    where
        smaller = "d"

shrunk :: String -> String -> O.Expr
shrunk value demand = O.call "shrinkField" [O.v value, O.v demand]
