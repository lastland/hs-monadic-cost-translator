module ConstructorLayoutChecks (checkConstructorLayout) where

import Control.Monad (forM_, guard, unless, when)
import Data.Data (Data, cast, gmapQ)
import Data.List (sort, unsnoc)
import Data.Maybe (isJust, mapMaybe)
import GHC
    ( ExprLStmt, GhcPs, HsBind, HsBindLR(..), HsExpr(..), HsLocalBindsLR(..), HsOuterTyVarBndrs(..)
    , HsOverLit(..), HsSigType(..), HsType(..), HsWildCardBndrs(..), LHsType
    , HsValBinds, HsValBindsLR(..), Match(..), MatchGroup(..), OverLitVal(..), Sig(..), StmtLR(..), hsLTyVarName, unLoc )
import GHC.Data.Bag (bagToList)
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc (GenLocated(..))
import GHC.Types.SourceText (il_value)
import GeneratedSyntax

checkConstructorLayout :: (String -> IO Binding) -> IO ()
checkConstructorLayout select = do
    let checked name = do
            binding <- select name
            checkSuspensions name binding
            pure binding
    sample <- checked "sampleM"
    let numbers = sort (mapMaybe inlineInteger (suspensions (m_grhss sample)))
    unless (numbers == [7, 8, 9]) $
        fail ("sampleM: expected inline suspended literals 7, 8, 9; got " ++ show numbers)
    _ <- checked "branchM"
    select "computedFieldM" >>= checkBothNamed "computedFieldM" (returnedFields "M.PairT")
    select "siblingArgumentsM" >>= checkBothNamed "siblingArgumentsM" (arguments "readSiblingsM" . result . flow)
    checked "scopedFieldM" >>= checkQuantifiedScope
    checked "functionalFieldM" >>= checkFunctionalScope
    bounded checked "shallowM" ["deepM", "longListM"]
    bounded checked "alternatingShortM" ["alternatingLongM"]
    bounded checked "negateShortM" ["negateLongM"]
    -- A strict primitive can suspend an ordinary call operand as well as the fields.
    bounded select "scalarShortM" ["scalarLongM"]
  where
    bounded load short longer = do
        let depths name = do
                body <- m_grhss <$> load name
                pure (blockDepth body, nestedDefinitions body)
        reference@(blocks, defs) <- depths short
        forM_ longer $ \name -> do
            actual@(blocks', defs') <- depths name
            when (blocks' > blocks || defs' > defs) $
                fail ("constructor layout depth (blocks, helpers): " ++ short ++ " " ++ show reference ++
                    ", " ++ name ++ " " ++ show actual)

suspensions :: Data a => a -> [Expr]
suspensions tree =
    [action | expr <- collectAst tree, isCall (unLoc expr), Just [action] <- [arguments "M.lazy" expr]]
  where
    -- Inspect the application itself once, regardless of wrappers around it.
    isCall HsApp{} = True
    isCall OpApp{} = True
    isCall _ = False

definedActions :: Data a => a -> [(RdrName, MatchGroup GhcPs Expr)]
definedActions tree =
    [(unLoc n, body) | FunBind _ n body <- collectAst tree :: [HsBind GhcPs]]

suspendedNames :: [Expr] -> [RdrName]
suspendedNames = mapMaybe (expressionVariable . fst . application)

inlineInteger :: Expr -> Maybe Integer
inlineInteger action = do
    [value] <- arguments "pure" action
    HsOverLit _ literal <- pure (bareExpression value)
    HsIntegral number <- pure (ol_val literal)
    pure (il_value number)

checkSuspensions :: String -> Binding -> IO ()
checkSuspensions name binding = do
    let body = m_grhss binding
        locals = map fst (definedActions body)
        actions = suspensions body
    unless (any (`elem` locals) (suspendedNames actions)) $
        fail (name ++ ": expected a local action passed to M.lazy")
    unless (all inlineAction actions) $
        fail (name ++ ": M.lazy still contains an anonymous compound field action")
  where
    inlineAction action = case bareExpression action of
        HsDo{} -> False
        HsLet{} -> False
        HsCase{} -> False
        HsIf{} -> False
        _ -> null (suspensions action)

-- Follow both fields of the returned pair (or both arguments of the consumer)
-- to their own allocations. Nested arguments of an ordinary call can be inline.
checkBothNamed :: String -> (Expr -> Maybe [Expr]) -> Binding -> IO ()
checkBothNamed name fields binding = unless (isJust witness) $
    fail (name ++ ": expected both constructor fields/arguments to suspend named actions")
  where
    witness = do
        body <- oneRhs binding
        [left, right] <- fields body
        guard (expressionVariable left /= expressionVariable right)
        forM_ [left, right] $ \slot -> do
            action <- boundArgument "M.lazy" body slot
            guard (isJust (localValue body action))

-- Follow the return path without descending into unrelated sibling RHSs.
data Flow = Flow { groups :: [HsValBinds GhcPs], statements :: [ExprLStmt GhcPs], result :: Expr }

flow :: Expr -> Flow
flow expr = case bareExpression expr of
    HsLet _ locals inner -> prepend [locals] [] inner
    HsDo _ _ stmts | Just (prefix, lastStmt) <- unsnoc (unLoc stmts),
            Just end <- terminalExpression lastStmt ->
        prepend [locals | L _ (LetStmt _ locals) <- prefix] prefix end
    _ -> Flow [] [] expr
  where
    prepend locals before inner = case flow inner of
        Flow nested rest end -> Flow ([g | HsValBinds _ g <- locals] ++ nested) (before ++ rest) end

unique :: [a] -> Maybe a
unique [x] = Just x
unique _ = Nothing

localValue :: Expr -> Expr -> Maybe Expr
localValue scope use = do
    name <- expressionVariable use
    unique [body | ValBinds _ bs _ <- groups (flow scope), L _ binding <- bagToList bs,
        Just (n, body) <- [valueBinding binding], n == name]

boundArgument :: String -> Expr -> Expr -> Maybe Expr
boundArgument operation body slot = do
    name <- expressionVariable slot
    unique [x | L _ (BindStmt _ pat rhs) <- statements (flow body), patternVariable pat == Just name,
        Just [x] <- [arguments operation rhs]]

returnedFields :: String -> Expr -> Maybe [Expr]
returnedFields con body = do
    [value] <- arguments "pure" (result (flow body))
    arguments con value

justAction :: Expr -> Maybe Expr
justAction body = do
    [field] <- returnedFields "M.JustT" body
    boundArgument "M.lazy" body field

signed :: Expr -> Maybe (Expr, HsSigType GhcPs)
signed (L _ (HsPar _ inner)) = signed inner
signed (L _ (ExprWithTySig _ inner sig)) = Just (inner, unLoc (hswc_body sig))
signed _ = Nothing

signedResult :: Expr -> Maybe (Expr, HsSigType GhcPs)
signedResult (L _ (HsPar _ e)) = signedResult e
signedResult (L _ (HsLet _ _ e)) = signedResult e
signedResult (L _ (HsDo _ _ stmts)) = unsnoc (unLoc stmts) >>= terminalExpression . snd >>= signedResult
signedResult e = signed e

typePath :: LHsType GhcPs -> Maybe [RdrName]
typePath (L _ (HsParTy _ ty)) = typePath ty
typePath (L _ (HsAppTy _ f x)) = do
    [con] <- typePath f
    (con :) <$> typePath x
typePath (L _ (HsTyVar _ _ n)) = Just [unLoc n]
typePath _ = Nothing

-- At this call site the expression forall b is instantiated at Int; its
-- translated signature still marks exactly which operand owns the list action.
-- Separately, the local function's forall really binds the type of y in
-- absent (y :: a). Follow the selected field, rather than an arbitrary type
-- annotation in the same helper.
checkQuantifiedScope :: Binding -> IO ()
checkQuantifiedScope binding = unless (isJust witness) $
    fail "scopedFieldM: the signed Just must own its list action, with the local forall's annotated argument"
  where
    witness = do
        outer <- oneRhs binding
        let (fn, actuals) = application (result (flow outer))
        called <- expressionVariable fn
        [actual] <- pure actuals
        [outerPat] <- pure (m_pats binding)
        outerArg <- patternVariable outerPat
        guard (expressionVariable actual == Just outerArg)
        (sig, method) <- unique [(unLoc (hswc_body ty), eq) | ValBinds _ bs sigs <- groups (flow outer),
            L _ (TypeSig _ names ty) <- sigs, called `elem` map unLoc names,
            L _ (FunBind _ n ms) <- bagToList bs, unLoc n == called, L _ eq <- unLoc (mg_alts ms)]
        HsOuterExplicit _ [binder] <- pure (sig_bndrs sig)
        let tv = hsLTyVarName binder
        HsFunTy _ _ input _ <- pure (unLoc (sig_body sig))
        [thunk, paramTy] <- typePath input
        guard (named "M.Th" thunk && paramTy == tv)
        [pat] <- pure (m_pats method)
        param <- patternVariable pat
        body <- oneRhs method
        (region, boundary) <- justAction body >>= localValue body >>= signedResult
        path <- typePath (sig_body boundary)
        let concrete = ["M.MemoristM", "M.MaybeT", "L.ListT", "M.MaybeT", "Int"]
        guard (length path == length concrete && and (zipWith named concrete path))
        list <- justAction region >>= localValue region
        [h, _] <- returnedFields "L.ConsT" list
        call <- boundArgument "M.lazy" list h
        [arg] <- arguments "absentM" call
        (variable, annotation) <- signed arg
        HsOuterImplicit{} <- pure (sig_bndrs annotation)
        guard (expressionVariable variable == Just param && typePath (sig_body annotation) == Just [thunk, tv])

-- Follow the matched Just to the named closure. Its argument is available only
-- in the lambda: the first bump is suspended there and the second consumes it.
checkFunctionalScope :: Binding -> IO ()
checkFunctionalScope binding = unless (isJust witness) $
    fail "functionalFieldM: expected the Just field to suspend a named closure with a lambda-local bump"
  where
    witness = do
        body <- oneRhs binding
        HsCase _ subject _ <- pure (bareExpression (result (flow body)))
        box <- boundArgument "M.force" body subject >>= boundArgument "M.lazy" body >>= localValue body
        maker <- justAction box >>= localValue body
        [callback] <- arguments "pure" maker
        HsLam _ _ matches <- pure (bareExpression callback)
        [L _ lambda] <- pure (unLoc (mg_alts matches))
        [pat] <- pure (m_pats lambda)
        param <- patternVariable pat
        rhs <- oneRhs lambda
        [middle] <- arguments "bumpM" (result (flow rhs))
        first <- boundArgument "M.lazy" rhs middle
        [arg] <- arguments "bumpM" first
        guard (expressionVariable arg == Just param)

nestedDefinitions :: Data a => a -> Int
nestedDefinitions = maxNodeDepth definition
  where
    definition :: HsBind GhcPs -> Bool
    definition FunBind{} = True
    definition _ = False

-- Sibling actions add width; nesting a new do/let per constructor adds depth.
blockDepth :: Data a => a -> Int
blockDepth = maxNodeDepth block
  where
    block :: HsExpr GhcPs -> Bool
    block HsDo{} = True
    block HsLet{} = True
    block _ = False

maxNodeDepth :: (Data a, Data node) => (node -> Bool) -> a -> Int
maxNodeDepth counts tree = fromEnum (maybe False counts (cast tree)) + maximum (0 : gmapQ (maxNodeDepth counts) tree)
