module Cost.Translate.Output.Ast
    ( Expr
    , Ty
    , Pat
    , Decl
    , Stmt
    , Binder
    , rdr
    , preludeVar
    , nameParts
    ) where

import Data.Char (isUpper)
import GHC hiding (Pat, Stmt)
import GHC.Builtin.Names (pRELUDE)
import GHC.Types.Name.Occurrence (NameSpace, mkOccName, mkVarOcc)
import GHC.Types.Name.Reader (mkOrig, mkRdrQual, mkRdrUnqual)

type Expr = LHsExpr GhcPs
type Ty = LHsType GhcPs
type Pat = LPat GhcPs
type Decl = LHsDecl GhcPs
type Stmt = ExprLStmt GhcPs
type Binder = LHsTyVarBndr () GhcPs

rdr :: NameSpace -> String -> RdrName
rdr ns text = case nameParts text of
    (Just qualifier, occ) -> mkRdrQual qualifier (mkOccName ns occ)
    (Nothing, occ) -> mkRdrUnqual (mkOccName ns occ)

-- Keep the origin distinct from local variables until GHC prints the name.
preludeVar :: String -> Expr
preludeVar = nlHsVar . mkOrig pRELUDE . mkVarOcc

nameParts :: String -> (Maybe ModuleName, String)
nameParts text = case break (== '.') text of
    (qual@(first : _), '.' : occ)
        | isUpper first ->
            (Just (mkModuleName qual), occ)
    _ -> (Nothing, text)
