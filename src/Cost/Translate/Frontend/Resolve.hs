module Cost.Translate.Frontend.Resolve
    ( resolve
    , functionResolver
    , constructorResolver
    , remainingArity
    , resolvedConstructor
    , booleanConstant
    ) where

import Cost.Translate.Builtins
    ( ValueBuiltin (..)
    , builtinValue
    , consTarget
    , nilTarget
    )
import Cost.Translate.Callable (callArity)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.ConstructorSites (Lookup (..))
import Cost.Translate.Output qualified as O
import Cost.Translate.Primitive (primitiveAdapter)
import GHC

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
    | Just ConsValue <- builtinValue name = Just consTarget
    | Just NilValue <- builtinValue name = Just nilTarget
    | Just UnitValue <- builtinValue name = Just "()"
    | Just (BooleanValue value) <- builtinValue name = Just (show value)
    | otherwise = Nothing

booleanConstant :: Name -> Maybe Bool
booleanConstant name = case builtinValue name of
    Just (BooleanValue value) -> Just value
    _ -> Nothing
