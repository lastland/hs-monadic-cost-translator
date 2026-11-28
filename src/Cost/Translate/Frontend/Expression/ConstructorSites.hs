module Cost.Translate.Frontend.Expression.ConstructorSites
    ( Lookup (..)
    , Site (..)
    , constructorSite
    , constructionKeys
    , fieldActionKey
    ) where

import Control.Monad (guard)
import Cost.Translate.Callable (spine)
import Cost.Translate.Frontend.Syntax
import Data.Maybe (catMaybes, isNothing)
import GHC
import GHC.Types.Basic (Boxity (..))

type Expression = LHsExpr GhcRn
type Resolve = Name -> Maybe (String, Int, [Name])
data Lookup = Lookup
    { namedLayout :: Resolve
    , recordLayout :: Resolve
    , adapterValue :: Name -> Bool
    }

data Site
    = Fields String [Maybe Expression]
    | Cells [Expression]
    | InvalidRecord

constructorSite :: Lookup -> Expression -> Maybe Site
constructorSite lookupCon expr = case unLoc expr of
    ExplicitTuple _ [Present _ a, Present _ b] Boxed -> fields "M.PairT" [a, b]
    ExplicitList _ elements -> Just (Cells elements)
    RecordCon _ name record -> do
        (con, count, labels) <- recordLayout lookupCon (unLoc name)
        let supplied =
                [ (fieldName (unLoc (hfbLHS f)), hfbRHS f)
                | L _ f <- rec_flds record
                ]
        pure $
            if length labels == count
                then Fields con (map (`lookup` supplied) labels)
                else InvalidRecord
    HsApp {} -> uncurry named (spine expr)
    OpApp _ l op r
        | HsVar _ n <- unLoc op
        , builtin (unLoc n) "GHC.Types" ":" ->
            fields "L.ConsT" [l, r]
        | otherwise -> named op [l, r]
    _ -> Nothing
    where
        fields con = Just . Fields con . map Just
        named op args = do
            HsVar _ n <- pure (unLoc op)
            (con, count, _) <- namedLayout lookupCon (unLoc n)
            guard (length args == count)
            fields con args

constructionKeys :: Lookup -> Expression -> [String]
constructionKeys lookupCon expr = case constructorSite lookupCon expr of
    Just (Fields _ fields) ->
        constructorActionKey (argumentKey expr) : computed (catMaybes fields)
    Just (Cells xs) ->
        [constructorActionKey key | (key, _) <- listCellKeys expr xs]
            ++ computed xs
    _ -> []
    where
        computed = map fieldActionKey . filter candidate
        candidate field = case unLoc field of
            HsPar _ inner -> candidate inner
            ExprWithTySig _ inner _ -> candidate inner
            HsVar _ name -> adapterValue lookupCon (unLoc name)
            HsLit {} -> False
            HsOverLit {} -> False
            _ -> isNothing (constructorSite lookupCon field)

fieldActionKey :: Expression -> String
fieldActionKey = actionKey "compute" . getLocA
