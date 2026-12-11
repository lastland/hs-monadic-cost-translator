module Cost.Translate.Names
    ( generatedName
    , demandHelperName
    , sourceConstructor
    , reservedNames
    ) where

import Cost.Translate.Datatypes.BuiltinDemand (builtinDemandSupport)
import Cost.Translate.Datatypes.CharSupport (charSupport)
import Cost.Translate.Datatypes.DemandSupport (generationSupport)
import Cost.Translate.Foldable (foldableSupport)
import Cost.Translate.Kinds.Support (kindDeclarations)
import Cost.Translate.Output qualified as O
import Cost.Translate.Sharing.NativeSupport (nativeSharingSupport)
import Cost.Translate.Sharing.Support (sharingSupport)
import Cost.Translate.Validation (scalarSupport)
import Data.Char (isAlpha, isAlphaNum, ord)
import Data.Set qualified as Set
import GHC.Types.Name (Name, getOccString, nameNameSpace)
import GHC.Types.Name.Occurrence (NameSpace, OccName, mkOccName, varName)

generatedName :: String -> Name -> String
generatedName suffix name = avoidReserved namespace raw
    where
        namespace = if suffix == "M" then varName else nameNameSpace name
        occurrence = getOccString name
        raw
            | simpleIdentifier occurrence = occurrence ++ suffix
            | otherwise =
                (if suffix == "M" then "operator" else "Constructor")
                    ++ suffix
                    ++ encode occurrence

demandHelperName :: String -> Name -> String
demandHelperName prefix name = avoidReserved varName raw
    where
        occurrence = getOccString name
        raw
            | simpleIdentifier occurrence = prefix ++ occurrence ++ "Demand"
            | otherwise = prefix ++ "Operator" ++ encode occurrence

avoidReserved :: NameSpace -> String -> String
avoidReserved namespace name
    | mkOccName namespace name `Set.member` reservedNames =
        avoidReserved namespace (name ++ "'")
    | otherwise = name

reservedNames :: Set.Set OccName
reservedNames =
    O.declaredNames
        ( scalarSupport
            ++ foldableSupport
            ++ generationSupport True
            ++ charSupport
            ++ builtinDemandSupport
            ++ kindDeclarations []
            ++ sharingSupport True
            ++ nativeSharingSupport True
        )

encode :: String -> String
encode = concatMap (("_" ++) . show . ord)

simpleIdentifier :: String -> Bool
simpleIdentifier (c : cs) =
    (isAlpha c || c == '_') && all (\x -> isAlphaNum x || x `elem` "_'") cs
simpleIdentifier [] = False

sourceConstructor :: Name -> String
sourceConstructor name = "Source." ++ getOccString name
