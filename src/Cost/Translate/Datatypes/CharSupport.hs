module Cost.Translate.Datatypes.CharSupport (charSupport, needsChar) where

import Cost.Translate.Builtins (builtinChar, builtinType, visibleArguments)
import Cost.Translate.Output qualified as O
import GHC (TyCon, Type, tyConDataCons)
import GHC.Core.DataCon (dataConOrigArgTys)
import GHC.Core.TyCo.Rep (scaledThing)
import GHC.Core.Type
    ( splitAppTy_maybe
    , splitForAllTyVars
    , splitFunTys
    , splitTyConApp_maybe
    )

needsChar :: [TyCon] -> [Type] -> Bool
needsChar [] _ = False
needsChar locals uses =
    any representsChar fields || any instantiated uses
    where
        fields =
            [ scaledThing field
            | tc <- locals
            , con <- tyConDataCons tc
            , field <- dataConOrigArgTys con
            ]
        instantiated ty
            | Just (tc, args) <- splitTyConApp_maybe body
            , let visible = visibleArguments tc args =
                (tc `elem` locals && any representsChar visible)
                    || any instantiated visible
            | Just (f, a) <- splitAppTy_maybe body =
                instantiated f || instantiated a
            | otherwise =
                let (args, result) = splitFunTys body
                 in not (null args)
                        && any instantiated (result : map scaledThing args)
            where
                body = snd (splitForAllTyVars ty)

representsChar :: Type -> Bool
representsChar ty
    | Just (tc, args) <- splitTyConApp_maybe body =
        maybe False builtinChar (builtinType tc)
            || any representsChar (visibleArguments tc args)
    | Just (f, a) <- splitAppTy_maybe body =
        representsChar f || representsChar a
    | otherwise = False
    where
        body = snd (splitForAllTyVars ty)

charSupport :: [O.Decl]
charSupport =
    [ O.instanceD
        (O.tc "M.Repr" [char])
        [ O.assoc "Rep" [char] char
        , O.val "reprM" [] (O.v "pure")
        , O.val "abstract" [characterPattern] character
        ]
    , O.instanceD
        (O.tc "M.Demand" [char])
        [ O.assoc "Dem" [char] char
        , O.val "fullDemand" [characterPattern] character
        ]
    , O.instanceD
        (O.tc "M.LBoundDemand" [char])
        [O.val "minDemand" [characterPattern] character]
    , O.instanceD
        (O.tc "M.DemandArb" [char])
        [O.val "arbDemandFrom" [] (O.v "pure")]
    ]
    where
        char = O.t "Char"
        characterPattern = O.p "c"
        character = O.v "c"
