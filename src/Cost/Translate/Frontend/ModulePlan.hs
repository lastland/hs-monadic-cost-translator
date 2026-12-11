module Cost.Translate.Frontend.ModulePlan
    ( moduleEnvironment
    , topLevelGroups
    , reservedModuleNames
    , namesFor
    , bindingSignature
    ) where

import Cost.Translate.Datatypes.Constructor (constructors)
import Cost.Translate.Datatypes.Selectors (selectors)
import Cost.Translate.Datatypes.Types (renderType)
import Cost.Translate.Frontend.Environment
import Cost.Translate.Frontend.Expression.Evidence (ExpressionEvidence (..))
import Cost.Translate.Frontend.Gates (bindingError, locatedAt)
import Cost.Translate.Frontend.NamePlan (NamePlan, planNames)
import Cost.Translate.Frontend.Resolve (constructorResolver)
import Cost.Translate.Frontend.Signatures (monadicType, translatedSignatureAs)
import Cost.Translate.Frontend.Syntax
import Cost.Translate.Names (generatedName)
import Cost.Translate.Output qualified as O
import Cost.Translate.Typed (SourceKey)
import Data.Data (Data)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC
import GHC.Data.Bag (bagToList)
import GHC.Types.Basic (RecFlag (..))

moduleEnvironment ::
    Set.Set Name ->
    [TyCon] ->
    Map.Map SourceKey String ->
    Map.Map Name Type ->
    ExpressionEvidence ->
    HsGroup GhcRn ->
    Env
moduleEnvironment strict datatypes literals types evidence group =
    let expressionTypes =
            Map.fromList
                [ (location, (ty, rendered))
                | (location, ty) <- Map.toList (occurrenceTypes evidence)
                , Right rendered <- [renderType datatypes ty]
                ]
        env =
            Env
                ( Map.fromList
                    ( [ (n, Constructor c a fs)
                      | (n, c, a, fs) <- constructors datatypes
                      ]
                        ++ [(n, Function f 1) | (n, f) <- selectors datatypes]
                    )
                )
                literals
                types
                expressionTypes
                (certifiedScalars evidence)
                Map.empty
                False
                []
                datatypes
                ( Set.fromList
                    ( "M.PairT"
                        : [ generatedName "T" (getName c)
                          | tc <- datatypes
                          , [c] <- [tyConDataCons tc]
                          ]
                    )
                )
                (namesFor env globals group)
                strict
     in env
    where
        globals = reservedModuleNames datatypes group

topLevelGroups :: HsGroup GhcRn -> [(RecFlag, [LHsBind GhcRn])]
topLevelGroups group = case hs_valds group of
    XValBindsLR (NValBinds groups _) ->
        [(recursive, bagToList bindings) | (recursive, bindings) <- groups]
    ValBinds _ bs _ -> [(NonRecursive, bagToList bs)]

reservedModuleNames :: [TyCon] -> HsGroup GhcRn -> Set.Set String
reservedModuleNames datatypes group =
    Set.fromList
        ( [ generatedName "M" (unLoc n)
          | L _ (FunBind _ n _) <- concatMap snd (topLevelGroups group)
          ]
            ++ map snd (selectors datatypes)
        )

namesFor :: (Data a) => Env -> Set.Set String -> a -> NamePlan
namesFor env globals = planNames globals layouts (constructorResolver env)
    where
        types = sourceDatatypes env
        layouts = Map.fromList [(n, fs) | (n, _, _, fs) <- constructors types]

bindingSignature :: Env -> LHsBind GhcRn -> Either String (String, O.Ty)
bindingSignature env (L _ (FunBind _ name matches)) = do
    ty <-
        maybe
            (Left "missing inferred binding type")
            Right
            (Map.lookup (unLoc name) (inferredBindings env))
    signature <-
        locatedAt
            (getLocA name)
            ( translatedSignatureAs
                monadicType
                (sourceDatatypes env)
                (arity matches)
                ty
            )
    pure (generatedName "M" (unLoc name), signature)
bindingSignature _ b = bindingError b
