module Cost.Translate.Frontend.Signatures
    ( translatedLocalSignature
    , translatedSignatureAs
    , monadicType
    , thunkType
    ) where

import Control.Monad (unless)
import Cost.Translate.Builtins (ClassBuiltin (..), builtinClass)
import Cost.Translate.Datatypes.Types (renderType)
import Cost.Translate.Kinds (renderBinder)
import Cost.Translate.Output qualified as O
import GHC
import GHC.Core.TyCo.Rep (scaledThing)
import GHC.Core.Type
    ( isPredTy
    , splitForAllTyVars
    , splitFunTys
    , splitTyConApp_maybe
    )
import GHC.Utils.Outputable (ppr, showSDocUnsafe)

translatedLocalSignature ::
    [TyCon] -> Int -> Type -> Either String O.Ty
translatedLocalSignature datatypes count =
    translatedSignatureAs wrapResult datatypes count
    where
        wrapResult resultType
            | count == 0 = thunkType resultType
            | otherwise = monadicType resultType

translatedSignatureAs ::
    (O.Ty -> O.Ty) -> [TyCon] -> Int -> Type -> Either String O.Ty
translatedSignatureAs wrap datatypes count ty = do
    let (vars, body) = splitForAllTyVars ty
        (scaledArgs, result) = splitFunTys body
        (constraints, args) = span isPredTy (map scaledThing scaledArgs)
    quantified <- mapM (renderBinder datatypes) vars
    renderedConstraints <- concat <$> mapM translatedConstraint constraints
    unless
        (length args == count)
        (Left "function-valued result has no validated calling convention")
    argTypes <- mapM (renderType datatypes) args
    resultType <- renderType datatypes result
    pure
        $ O.forallT quantified
        $ O.qualified renderedConstraints
        $ O.arrows (map thunkType argTypes) (wrap resultType)

translatedConstraint :: Type -> Either String [O.Ty]
translatedConstraint ty = case splitTyConApp_maybe ty of
    Just (tc, args)
        | Just entry <- builtinClass (getName tc) -> do
            rendered <- mapM (renderType []) args
            pure
                ( O.tc (builtinConstraint entry) rendered
                    : [ O.tc "Scalar" [a]
                      | builtinComparison entry
                      , a <- rendered
                      ]
                )
    _ -> Left ("unsupported type constraint: " ++ showSDocUnsafe (ppr ty))

monadicType :: O.Ty -> O.Ty
monadicType resultType = O.tc "M.MemoristM" [resultType]

thunkType :: O.Ty -> O.Ty
thunkType resultType = O.tc "M.Th" [resultType]
