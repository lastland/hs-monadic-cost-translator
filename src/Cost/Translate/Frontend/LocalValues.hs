module Cost.Translate.Frontend.LocalValues
    ( localSignatures
    , withLocalThunk
    , usedNames
    , typedDeclarations
    , localFunctions
    , checkLocalBinding
    , checkLocalAliases
    , checkRecursiveGroup
    ) where

import Control.Monad (unless)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Gates
import Cost.Translate.Frontend.NamePlan (NamePlan (..))
import Cost.Translate.Frontend.Resolve (remainingArity)
import Cost.Translate.Frontend.Signatures
import Cost.Translate.Frontend.Strict (strictBindNames)
import Cost.Translate.Frontend.Syntax
import Cost.Translate.Output qualified as O
import Cost.Translate.Validation (closedScalar)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
import GHC
import GHC.Core.TyCo.Rep (scaledThing)
import GHC.Core.Type
    ( isPredTy
    , splitForAllTyVars
    , splitFunTys
    )
import GHC.Data.Bag (bagToList)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)

localSignatures :: Env -> HsValBinds GhcRn -> Either String (Map.Map Name O.Ty)
localSignatures env (XValBindsLR (NValBinds groups sigs)) = do
    let explicit =
            Set.fromList
                [unLoc n | L _ (TypeSig _ ns _) <- sigs, n <- ns]
        sigSpans =
            Map.fromList
                [(unLoc n, locA loc) | L loc (TypeSig _ ns _) <- sigs, n <- ns]
    signatures <-
        sequence
            [ (,) (unLoc name)
                <$> locatedAt
                    (Map.findWithDefault (getLocA name) (unLoc name) sigSpans)
                    ( translatedSignatureUsing
                        (sourceDatatypes env)
                        (arity matches)
                        ty
                    )
            | L _ (FunBind _ name matches) <- concatMap (bagToList . snd) groups
            , unLoc name `Set.member` explicit
            , Just ty <- [Map.lookup (unLoc name) (inferredBindings env)]
            ]
    pure (Map.fromList signatures)
localSignatures _ _ = Right Map.empty

strictLocalValue :: Env -> LHsBind GhcRn -> Name -> Maybe Type -> Bool
strictLocalValue scope binding name bindingType =
    name `elem` strictBindNames [binding]
        && name `Set.notMember` strictWhnfValues scope
        && case bindingType of
            Just ty ->
                not
                    ( any
                        (isPredTy . scaledThing)
                        (fst (splitFunTys (snd (splitForAllTyVars ty))))
                    )
            Nothing -> False

withLocalThunk ::
    Env ->
    LHsBind GhcRn ->
    Name ->
    Maybe Type ->
    O.Expr ->
    (Env -> Either String O.Expr) ->
    Either String O.Expr
withLocalThunk scope binding name bindingType reference done
    | strictLocalValue scope binding name bindingType = do
        value <-
            maybe
                (Left "missing strict local name")
                Right
                (Map.lookup name (plannedStrictValues (namePlan scope)))
        let inner = case bindingType of
                Just ty
                    | closedScalar ty ->
                        rememberScalar (name, ty) (O.v value) bound
                _ -> bound
        continuation <- done inner
        pure
            ( O.doE
                [O.bind value (O.call "M.force" [reference])]
                (O.call "Prelude.seq" [O.v value, continuation])
            )
    | otherwise = done bound
    where
        bound = insertEnv name (Thunk reference) scope

usedNames :: O.Expr -> Set.Set String
usedNames continuation =
    Set.fromList
        (map (occNameString . rdrNameOcc) (collect continuation :: [RdrName]))

typedDeclarations :: Map.Map Name O.Ty -> Env -> Name -> O.Decl -> [O.Decl]
typedDeclarations signatures scope name declaration =
    maybeToList (O.sig (localName scope name) <$> Map.lookup name signatures)
        ++ [declaration]

localFunctions :: Env -> [LHsBind GhcRn] -> [(Name, Binding)]
localFunctions scope bindings =
    [ (unLoc n, Function (localName scope (unLoc n)) (arity ms))
    | L _ (FunBind _ n ms) <- bindings
    , arity ms > 0
    ]

checkLocalBinding :: LHsBind GhcRn -> Either String ()
checkLocalBinding (L _ FunBind {}) = Right ()
checkLocalBinding binding = bindingError binding

checkLocalAliases :: Env -> Match GhcRn (LHsExpr GhcRn) -> Either String ()
checkLocalAliases scope match = mapM_ check (grhssGRHSs (m_grhss match))
    where
        check :: LGRHS GhcRn (LHsExpr GhcRn) -> Either String ()
        check (L _ (GRHS _ _ rhs)) = case remainingArity scope rhs of
            Right n
                | n > 0 ->
                    locatedAt
                        (getLocA rhs)
                        ( Left
                            "function-valued alias has no validated\
                            \ calling convention"
                        )
            _ -> Right ()

checkRecursiveGroup :: [(Name, Binding)] -> [LHsBind GhcRn] -> Either String ()
checkRecursiveGroup functions bindings =
    unless
        (length functions == length bindings)
        (Left (location ++ ": recursive value bindings are unsupported"))
    where
        location = case bindings of
            b : _ -> showSDocUnsafe (ppr (getLocA b))
            [] -> "empty binding group"
