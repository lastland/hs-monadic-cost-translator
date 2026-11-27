module Cost.Translate.Frontend.Syntax
    ( collect
    , identity
    , builtin
    , arity
    , firstPatterns
    , parameterBinders
    , fieldName
    , actionKey
    , patternRoot
    , fieldPath
    , stringPattern
    , argumentKey
    , listCellKeys
    , constructorActionKey
    , explicitScopes
    , plainRhs
    ) where

import Control.Applicative ((<|>))
import Data.Data (Data, cast, gmapQ)
import Data.List (transpose)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)
import GHC
import GHC.Data.FastString (FastString, unpackFS)
import GHC.Data.Strict qualified as Strict
import GHC.Types.Name (getOccString, nameModule_maybe)
import GHC.Types.SourceText (SourceText (NoSourceText))
import GHC.Types.SrcLoc (BufPos (..), BufSpan (..))

collect :: (Data a, Data b) => b -> [a]
collect x = maybeToList (cast x) ++ concat (gmapQ collect x)

plainRhs :: Match GhcRn (LHsExpr GhcRn) -> Maybe (LHsExpr GhcRn)
plainRhs match = case m_grhss match of
    GRHSs _ [L _ (GRHS _ [] expression)] (EmptyLocalBinds _) -> Just expression
    _ -> Nothing

explicitScopes :: HsGroup GhcRn -> Map.Map Name [Name]
explicitScopes group =
    Map.fromList
        [ (unLoc name, map hsLTyVarName binders)
        | L _ (TypeSig _ names signature) <- collect group :: [LSig GhcRn]
        , HsOuterExplicit _ binders <- [sig_bndrs (unLoc (hswc_body signature))]
        , name <- names
        ]

identity :: Name -> String
identity n =
    maybe "local" (moduleNameString . moduleName) (nameModule_maybe n)
        ++ "."
        ++ getOccString n

builtin :: Name -> String -> String -> Bool
builtin name modName occurrence =
    getOccString name == occurrence
        && maybe
            False
            ((== modName) . moduleNameString . moduleName)
            (nameModule_maybe name)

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

listCellKeys :: LHsExpr GhcRn -> [a] -> [(String, a)]
listCellKeys expression = zip [prefix ++ show depth | depth <- [0 :: Int ..]]
    where
        prefix = argumentKey expression ++ "_list"

constructorActionKey :: String -> String
constructorActionKey = ("build_" ++)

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
