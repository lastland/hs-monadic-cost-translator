module Cost.Translate.Frontend.Syntax
    ( collect
    , identity
    , arity
    , firstPatterns
    , parameterBinders
    , fieldName
    , actionKey
    , patternRoot
    , fieldPath
    , stringPattern
    , argumentKey
    , strictBindNames
    ) where

import Control.Applicative ((<|>))
import Data.Data (Data, cast, gmapQ)
import Data.List (transpose)
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)
import GHC
import GHC.Data.FastString (FastString, unpackFS)
import GHC.Data.Strict qualified as Strict
import GHC.Types.Name (getOccString, nameModule_maybe)
import GHC.Types.SourceText (SourceText (NoSourceText))
import GHC.Types.SrcLoc (BufPos (..), BufSpan (..))

collect :: (Data a, Data b) => b -> [a]
collect x = maybeToList (cast x) ++ concat (gmapQ collect x)

strictBindNames :: [LHsBind GhcRn] -> [Name]
strictBindNames bindings =
    [ unLoc name
    | L _ (FunBind _ name matches) <- bindings
    , L _ Match {m_ctxt = FunRhs {mc_strictness = SrcStrict}} <-
        unLoc (mg_alts matches)
    ]

identity :: Name -> String
identity n =
    maybe "local" (moduleNameString . moduleName) (nameModule_maybe n)
        ++ "."
        ++ getOccString n

arity :: MatchGroup GhcRn (LHsExpr GhcRn) -> Int
arity matches = length (firstPatterns matches)

firstPatterns :: MatchGroup GhcRn (LHsExpr GhcRn) -> [LPat GhcRn]
firstPatterns matches = case unLoc (mg_alts matches) of
    L _ match : _ -> m_pats match
    [] -> []

parameterBinders :: MatchGroup GhcRn (LHsExpr GhcRn) -> [Maybe Name]
parameterBinders matches =
    map choose (transpose (map (m_pats . unLoc) (unLoc (mg_alts matches))))
    where
        choose [] = Nothing
        choose (p : ps) =
            binder True p <|> listToMaybe (mapMaybe (binder False) ps)
        binder first (L _ pat) = case pat of
            VarPat _ n | first -> Just (unLoc n)
            AsPat _ n _ -> Just (unLoc n)
            ParPat _ nested -> binder first nested
            _ -> Nothing

fieldName :: FieldOcc GhcRn -> Name
fieldName = foExt

actionKey :: String -> SrcSpan -> String
actionKey prefix (RealSrcSpan location buffer) =
    prefix ++ concatMap (("_" ++) . show) (logical ++ physical)
    where
        logical =
            [ srcSpanStartLine location
            , srcSpanStartCol location
            , srcSpanEndLine location
            , srcSpanEndCol location
            ]
        physical = case buffer of
            Strict.Just (BufSpan (BufPos start) (BufPos end)) -> [start, end]
            Strict.Nothing -> []
actionKey prefix _ = prefix ++ "_generated"

patternRoot :: LPat GhcRn -> Int -> String
patternRoot pattern' index =
    actionKey "pattern" (getLocA pattern') ++ "_" ++ show index

argumentKey :: LHsExpr GhcRn -> String
argumentKey expression = actionKey "argument" (getLocA expression)

fieldPath :: String -> Int -> String
fieldPath path index = path ++ "_field" ++ show index

stringPattern :: FastString -> LPat GhcRn
stringPattern text =
    noLocA
        ( ListPat
            noExtField
            (map character (unpackFS text))
        )
    where
        character = noLocA . LitPat noExtField . HsChar NoSourceText
