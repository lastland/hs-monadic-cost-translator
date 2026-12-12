module Cost.Translate.Foldable (foldableSupport) where

import Cost.Translate.Builtins
    ( justTarget
    , nilTarget
    , nothingTarget
    , pairTarget
    )
import Cost.Translate.Output qualified as O

foldableSupport :: [O.Decl]
foldableSupport = foldableClass : foldableInstances

foldableClass :: O.Decl
foldableClass =
    O.classD
        []
        foldableName
        [O.b "t"]
        [ O.sig foldrName (foldType [O.thunkType a, O.thunkType b])
        , O.sig foldlName (foldType [O.thunkType b, O.thunkType a])
        , O.sig concatMapName (O.arrows [mapper, container] listResult)
        , concatMapDefault
        ]
    where
        a = O.t "a"
        b = O.t "b"
        container = O.thunkType (O.tc "t" [a])
        foldType args =
            O.arrows [O.thunkType step, O.thunkType b, container] result
            where
                step = O.arrows args result
                result = O.monadicType b
        mapper = O.thunkType (O.arrow (O.thunkType a) listResult)
        listResult = O.monadicType (O.tc listName [b])

concatMapDefault :: O.Decl
concatMapDefault =
    O.val concatMapName (map O.p [functionArgument, containerArgument]) $
        O.doE
            [ O.thenS O.tick
            , O.bind "callback" (O.lazyThunk (O.ret callback))
            , O.bind "nil" (O.lazyThunk (O.ret (O.v nilTarget)))
            ]
            (O.call foldrName (map O.v ["callback", "nil", containerArgument]))
    where
        callback =
            O.lam (map O.p [elementName, "rest"]) $
                O.doE
                    [ O.bind functionName (O.force (O.v functionArgument))
                    , O.bind
                        "ys"
                        (O.lazyThunk (O.call functionName [O.v elementName]))
                    ]
                    (O.call "ML.appendM" (map O.v ["ys", "rest"]))

foldableInstances :: [O.Decl]
foldableInstances =
    [ O.instanceD
        (O.tc foldableName [O.t listName])
        [ O.val method [] (O.v runtime)
        | (method, runtime) <-
            [ (foldrName, "ML.foldrM")
            , (foldlName, "ML.foldlM")
            , (concatMapName, "ML.concatMapM")
            ]
        ]
    , O.instanceD
        (O.tc foldableName [O.t "M.MaybeT"])
        [ direct
            method
            [ (O.conP nothingTarget [], O.force (O.v accumulatorName))
            , (O.conP justTarget [O.p elementName], invoke args)
            ]
        | (method, args) <- methods
        ]
    , O.instanceD
        (O.tc foldableName [O.tc pairTarget [O.t "c"]])
        [ direct
            method
            [(O.conP pairTarget (map O.p ["_", elementName]), invoke args)]
        | (method, args) <- methods
        ]
    ]
    where
        methods =
            [ (foldrName, [elementName, accumulatorName])
            , (foldlName, [accumulatorName, elementName])
            ]
        invoke args =
            O.doE
                [O.bind functionName (O.force (O.v functionArgument))]
                (O.call functionName (map O.v args))
        direct method branches =
            O.val
                method
                (map O.p [functionArgument, accumulatorName, containerArgument])
                $ O.doE
                    [ O.thenS O.tick
                    , O.bind "xs" (O.force (O.v containerArgument))
                    ]
                    (O.caseE (O.v "xs") branches)

foldableName, foldrName, foldlName, concatMapName, listName :: String
foldableName = "FoldableT"
foldrName = "foldrT"
foldlName = "foldlT"
concatMapName = "concatMapT"
listName = "L.ListT"

functionName, functionArgument, elementName, accumulatorName :: String
functionName = "f"
functionArgument = "tf"
elementName = "x"
accumulatorName = "z"

containerArgument :: String
containerArgument = "txs"
