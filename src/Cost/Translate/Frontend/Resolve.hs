module Cost.Translate.Frontend.Resolve
    ( resolve
    , resolveAt
    , functionResolver
    , constructorResolver
    , remainingArity
    , resolvedConstructor
    , booleanConstant
    ) where

import Cost.Translate.Builtins (ValueBuiltin (..), builtinValue)
import Cost.Translate.Callable (callArity)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.ConstructorSites (Lookup (..))
import Cost.Translate.Output qualified as O
import Cost.Translate.Primitive (primitiveAdapter)
import Cost.Translate.Typed (sourceKey)
import Data.List (find)
import Data.Map.Strict qualified as Map
import GHC
import GHC.Core.TyCo.Compare (eqType)

resolve :: Env -> Name -> Maybe Binding
resolve env name = case lookupEnv name env of
    Just binding -> Just binding
    Nothing -> resolveBuiltin name

resolveBuiltin :: Name -> Maybe Binding
resolveBuiltin name = case builtinValue name of
    Just (LibraryFunction target arity) -> Just (Function target arity)
    Just (LibraryConstructor target arity) ->
        Just (Constructor target arity [])
    Just UndefinedValue -> Just (LiteralFailure "source undefined")
    _ -> (`Adapter` 2) <$> primitiveAdapter name

resolveAt :: Env -> LHsExpr GhcRn -> Name -> Maybe Binding
resolveAt env expression name = case resolve env name of
    Just (SpecializedThunks thunks) -> do
        (ty, _) <-
            Map.lookup
                (sourceKey (getLocA expression))
                (inferredExpressions env)
        Thunk . snd <$> find (eqType ty . fst) thunks
    binding -> binding

remainingArity :: Env -> LHsExpr GhcRn -> Either String Int
remainingArity env = callArity (functionResolver env)

functionResolver :: Env -> Name -> Maybe (O.Expr, Int)
functionResolver env name = case resolve env name of
    Just (Function fn count) -> Just (O.v fn, count)
    Just (Adapter fn count) -> Just (fn, count)
    _ -> Nothing

constructorResolver :: Env -> Lookup
constructorResolver env = Lookup named record adapter
    where
        named = layout . resolve env
        record n = layout (lookupEnv n env)
        adapter n = case resolve env n of
            Just Adapter {} -> True
            _ -> False
        layout (Just (Constructor con count labels)) = Just (con, count, labels)
        layout _ = Nothing

resolvedConstructor :: Env -> Name -> Maybe String
resolvedConstructor env name
    | Just (Constructor con _ _) <- resolve env name = Just con
    | Just ConsValue <- builtinValue name = Just "L.ConsT"
    | Just NilValue <- builtinValue name = Just "L.NilT"
    | Just (BooleanValue value) <- builtinValue name = Just (show value)
    | otherwise = Nothing

booleanConstant :: Name -> Maybe Bool
booleanConstant name = case builtinValue name of
    Just (BooleanValue value) -> Just value
    _ -> Nothing
