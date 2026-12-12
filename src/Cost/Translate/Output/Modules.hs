module Cost.Translate.Output.Modules
    ( moduleD
    , importD
    , hideImport
    ) where

import Cost.Translate.Output.Ast (Decl)
import GHC hiding (Pat, Stmt)
import GHC.Types.Name.Occurrence (OccName, isDataOcc, isTcOcc)
import GHC.Types.Name.Reader (mkRdrUnqual)

moduleD :: String -> [LImportDecl GhcPs] -> [Decl] -> HsModule GhcPs
moduleD name =
    HsModule
        (XModulePs noAnn EpNoLayout Nothing Nothing)
        (Just (noLocA (mkModuleName name)))
        Nothing

importD :: String -> Maybe String -> LImportDecl GhcPs
importD name alias =
    noLocA
        ( (simpleImportDecl (mkModuleName name))
            { ideclQualified = maybe NotQualified (const QualifiedPre) alias
            , ideclAs =
                if alias == Just name
                    then Nothing
                    else fmap (noLocA . mkModuleName) alias
            }
        )

hideImport :: String -> [OccName] -> LImportDecl GhcPs
hideImport name hidden =
    noLocA
        ( (simpleImportDecl (mkModuleName name))
            { ideclImportList =
                Just
                    ( EverythingBut
                    , noLocA
                        (map hiddenName hidden)
                    )
            }
        )

hiddenName :: OccName -> LIE GhcPs
hiddenName occurrence =
    noLocA
        ( if isTcOcc occurrence
            then IEThingAbs noAnn (noLocA wrapped) Nothing
            else IEVar noAnn (noLocA wrapped) Nothing
        )
    where
        name = noLocA (mkRdrUnqual occurrence)
        wrapped
            | isTcOcc occurrence = IEType noAnn name
            | isDataOcc occurrence = IEPattern noAnn name
            | otherwise = IEName noExtField name
