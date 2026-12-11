module Cost.Translate.Frontend.Gates
    ( checkImport
    , checkDeclaration
    , bindingError
    , locatedAt
    , checkRecursiveValues
    , checkSourceExtensions
    , checkFailureApplications
    , literalErrorMessage
    , checkLocalValueBindings
    ) where

import Control.Monad (unless, void, when)
import Cost.Translate.Builtins (ValueBuiltin (ErrorValue), builtinValue)
import Cost.Translate.Callable (expressions, spine)
import Cost.Translate.Frontend.Syntax (arity, collect)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC
import GHC.Data.FastString (unpackFS)
import GHC.Driver.Session (xopt)
import GHC.LanguageExtensions.Type qualified as Extension
import GHC.Tc.Utils.TcType (tcSplitSigmaTy)
import GHC.Types.Basic (RecFlag (..))
import GHC.Utils.Outputable
    ( SDocContext (sdocSuppressUniques)
    , defaultSDocContext
    , ppr
    , showSDocOneLine
    , showSDocUnsafe
    )

checkImport :: LImportDecl GhcRn -> Either String ()
checkImport located =
    unless
        (moduleNameString (unLoc (ideclName (unLoc located))) == "Prelude")
        $ locatedAt (getLocA located) (Left "unsupported import")

checkFailureApplications :: HsGroup GhcRn -> Either String ()
checkFailureApplications group = mapM_ check (expressions group)
    where
        check located = case unLoc located of
            HsApp {} -> uncurry (application located) (spine located)
            OpApp _ left operator right ->
                application located operator [left, right]
            _ -> Right ()
        application located function arguments = case unLoc function of
            HsVar _ name
                | builtinValue (unLoc name) == Just ErrorValue ->
                    void (literalErrorMessage (getLocA located) arguments)
            _ -> Right ()

literalErrorMessage :: SrcSpan -> [LHsExpr GhcRn] -> Either String String
literalErrorMessage site arguments = case arguments of
    message : _ | Just text <- literalString message -> Right text
    _ ->
        locatedAt site $
            Left
                "error supports only directly applied string-literal messages;\
                \ computed [Char] messages are unsupported"

literalString :: LHsExpr GhcRn -> Maybe String
literalString located = case unLoc located of
    HsLit _ (HsString _ text) -> Just (unpackFS text)
    HsOverLit _ literal
        | HsIsString _ text <- ol_val literal -> Just (unpackFS text)
    HsPar _ nested -> literalString nested
    ExprWithTySig _ nested _ -> literalString nested
    _ -> Nothing

checkDeclaration :: LHsDecl GhcPs -> Either String ()
checkDeclaration located = case unLoc located of
    ValD {} -> Right ()
    SigD {} -> Right ()
    TyClD _ DataDecl {tcdDataDefn = defn} | null (dd_derivs defn) -> Right ()
    TyClD _ DataDecl {} ->
        Left
            ( showSDocUnsafe (ppr (getLocA located))
                ++ ": source deriving clauses are unsupported"
            )
    _ -> locatedAt (getLocA located) (Left "unsupported declaration")

bindingError :: LHsBind GhcRn -> Either String a
bindingError located =
    Left
        (showSDocUnsafe (ppr (getLocA located)) ++ ": " ++ detail)
    where
        detail = case unLoc located of
            PatBind {pat_lhs = pat} ->
                "unsupported pattern binding "
                    ++ showSDocOneLine
                        defaultSDocContext {sdocSuppressUniques = True}
                        (ppr pat)
                    ++ "; only named value bindings are supported"
            _ -> "unsupported binding form: " ++ showSDocUnsafe (ppr located)

locatedAt :: SrcSpan -> Either String a -> Either String a
locatedAt srcSpan =
    either (Left . ((showSDocUnsafe (ppr srcSpan) ++ ": ") ++)) Right

checkRecursiveValues :: (RecFlag, [LHsBind GhcRn]) -> Either String ()
checkRecursiveValues (Recursive, bindings@(binding : _))
    | any isValue bindings =
        locatedAt (getLocA binding) $
            Left "recursive value bindings are unsupported"
    where
        isValue (L _ (FunBind _ _ matches)) = arity matches == 0
        isValue _ = False
checkRecursiveValues _ = Right ()

checkSourceExtensions :: FilePath -> ModSummary -> Either String ()
checkSourceExtensions file summary =
    when
        ( any
            (`xopt` ms_hspp_opts summary)
            [Extension.Strict, Extension.StrictData, Extension.RebindableSyntax]
        )
        ( Left
            ( file
                ++ ":1: Strict, StrictData and RebindableSyntax\
                   \ are unsupported"
            )
        )

checkLocalValueBindings ::
    Map.Map Name Type -> HsGroup GhcRn -> Either String ()
checkLocalValueBindings inferred group =
    mapM_
        check
        [ name
        | L _ (FunBind _ name matches) <- collect group :: [LHsBind GhcRn]
        , unLoc name `Set.notMember` topLevel
        , arity matches == 0
        ]
    where
        topLevel =
            Set.fromList $
                collectHsValBinders CollNoDictBinders (hs_valds group)
        check name =
            locatedAt (getLocA name) $ case Map.lookup (unLoc name) inferred of
                Nothing -> Left "missing inferred type for local value binding"
                Just ty ->
                    let (variables, predicates, _) = tcSplitSigmaTy ty
                     in unless (null variables && null predicates) $
                            Left
                                "polymorphic or constrained local value\
                                \ bindings are unsupported"
