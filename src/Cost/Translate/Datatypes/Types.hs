module Cost.Translate.Datatypes.Types (renderType, render) where

import Cost.Translate.Builtins (TypeBuiltin (..), builtinType, promotedBuiltin)
import Cost.Translate.Kinds (visibleArguments)
import Cost.Translate.Names (generatedName, sourceConstructor)
import Cost.Translate.Output qualified as O
import GHC
import GHC.Core.TyCon (isPromotedDataCon_maybe)
import GHC.Core.Type
    ( getTyVar_maybe
    , isCharLitTy
    , isNumLitTy
    , isStrLitTy
    , splitAppTy_maybe
    , splitTyConApp_maybe
    )
import GHC.Data.FastString (unpackFS)
import GHC.Types.Name (getOccString)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)

renderType :: [TyCon] -> Type -> Either String O.Ty
renderType = render "T"

render :: String -> [TyCon] -> Type -> Either String O.Ty
render suffix locals ty
    | Just v <- getTyVar_maybe ty = Right (O.t (getOccString v))
    | Just n <- isNumLitTy ty = Right (O.numT n)
    | Just s <- isStrLitTy ty = Right (O.strT (unpackFS s))
    | Just c <- isCharLitTy ty = Right (O.charT c)
    | Just (tc, args) <- splitTyConApp_maybe ty = do
        rendered <- mapM recurse (visibleArguments tc args)
        renderConstructor suffix locals ty tc rendered
    | Just (f, a) <- splitAppTy_maybe ty =
        O.tapp <$> recurse f <*> ((: []) <$> recurse a)
    | otherwise = unsupportedType ty
    where
        recurse = render suffix locals

renderConstructor ::
    String -> [TyCon] -> Type -> TyCon -> [O.Ty] -> Either String O.Ty
renderConstructor suffix locals ty tc rendered
    | Just con <- isPromotedDataCon_maybe tc = do
        name <- promotedName locals con
        pure (O.promoted name rendered)
    | Just entry <- builtinType tc
    , Just (target, demand) <- builtinRepresentation entry =
        pure (O.tc (choose (builtinSource entry) target demand) rendered)
    | tc `elem` locals = pure (O.tc localName rendered)
    | otherwise = unsupportedType ty
    where
        choose original target demand = case suffix of
            "" -> original
            "D" -> demand
            _ -> target
        localName =
            if null suffix
                then sourceConstructor (getName tc)
                else generatedName suffix (getName tc)

promotedName :: [TyCon] -> DataCon -> Either String String
promotedName locals con
    | con `elem` concatMap tyConDataCons locals =
        Right (sourceConstructor (getName con))
    | Just name <- promotedBuiltin con = Right name
    | otherwise =
        Left ("unsupported promoted constructor: " ++ showSDocUnsafe (ppr con))

unsupportedType :: Type -> Either String a
unsupportedType ty =
    Left ("unsupported type representation: " ++ showSDocUnsafe (ppr ty))
