module ConstructorLayoutChecks (checkConstructorLayout, checkAppliedField) where

import Control.Monad (forM_, guard, unless, when)
import Data.Data (Data, cast, gmapQ)
import Data.List (unsnoc)
import Data.Maybe (isJust)
import GHC
    ( ExprLStmt, GhcPs, HsBind, HsBindLR(..), HsExpr(..), HsLocalBindsLR(..), HsOuterTyVarBndrs(..)
    , HsOverLit(..), HsSigType(..), HsType(..), HsWildCardBndrs(..), LHsType
    , HsValBinds, HsValBindsLR(..), Match(..), MatchGroup(..), OverLitVal(..), Sig(..), StmtLR(..), hsLTyVarName, unLoc )
import GHC.Data.Bag (bagToList)
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc (GenLocated(..))
import GHC.Types.SourceText (il_value)
import GeneratedSyntax
import Paths_cost_translate (getDataFileName)

checkConstructorLayout :: (String -> IO Binding) -> IO ()
checkConstructorLayout select = do
    let check name predicate = do
            binding <- select name
            unless (isJust (predicate binding)) (fail (name ++ ": wrong constructor or allocation layout"))
    check "sampleM" sampleTree
    forM_ [("shallowM", 1, 2), ("deepM", 5, 2), ("longListM", 1, 6)] $
        \(name, layers, size) -> check name (reusedTree layers size)
    controls <- getDataFileName "test/constructor-layout-controls/LayoutControls.hs" >>= generatedBindings
    forM_ [("direct", True), ("helper", False), ("escaped", False)] $ \(name, expected) -> do
        specimen <- controls name
        unless (isJust (reusedTree 1 1 specimen) == expected) $
            fail ("constructor layout control: " ++ name)
    single <- controls "singleForce"
    let doubled = do
            [x] <- traverse patternVariable (m_pats single)
            oneRhs single >>= doubledInput x
    when (isJust doubled) (fail "accepted a single force for two distinct operands")
    check "computedFieldM" computedFields
    check "queueFieldM" queueField
    check "selectorFieldM" (selectorField pure)
    check "signedSelectorFieldM" (selectorField signedInt)
    check "siblingArgumentsM" siblingArguments
    check "mixedM" $ \binding -> do
        [x] <- traverse patternVariable (m_pats binding)
        body <- oneRhs binding
        ([], [stamp, contents]) <- applicativeFields "PacketT" (result (flow body))
        guard ((unary "M.lazy" stamp >>= inlineInteger) == Just 7)
        guard ((unary "pure" contents >>= expressionVariable) == Just x)
    check "taggedM" $ \binding -> do
        params <- traverse patternVariable (m_pats binding)
        body <- oneRhs binding
        slots <- unary "pure" (result (flow body)) >>= arguments "M.PairT"
        guard (traverse expressionVariable slots == Just params)
    select "branchM" >>= \binding -> unless (nestedDefinitions (m_grhss binding) == 0) $
        fail "branchM: unexpected constructor helper in a record branch"
    select "scopedFieldM" >>= checkQuantifiedScope
    select "functionalFieldM" >>= checkFunctionalScope
    -- The two-layer call fits inline. Deeper calls may name a computed
    -- action, but their helpers must remain siblings rather than a tower.
    maxDepth "alternatingShortM" (2, 0)
    maxDepth "alternatingLongM" (3, 1)
    bounded "negateShortM" ["negateLongM"]
    bounded "scalarShortM" ["scalarLongM"]
  where
    depths name = do
        body <- m_grhss <$> select name
        pure (blockDepth body, nestedDefinitions body)
    maxDepth name bound@(blocks, defs) = do
        actual@(blocks', defs') <- depths name
        when (blocks' > blocks || defs' > defs) $
            fail (name ++ ": constructor layout depth (blocks, helpers) " ++ show actual ++
                " exceeds " ++ show bound)
    bounded short longer = depths short >>= \bound -> mapM_ (`maxDepth` bound) longer

selectorField :: (Expr -> Maybe Expr) -> Binding -> Maybe ()
selectorField subject binding = do
    [x] <- traverse patternVariable (m_pats binding)
    end <- afterEntryTick binding
    child "M.JustT" end >>= subject >>= shortCall "stampM" "PacketT" [x, x]

afterEntryTick :: Binding -> Maybe Expr
afterEntryTick binding = do
    body <- oneRhs binding
    Flow [] [L _ (BodyStmt _ tick _ _)] end <- pure (flow body)
    [] <- arguments "M.tick" tick
    pure end

signedInt :: Expr -> Maybe Expr
signedInt action = do
    (inner, sig) <- signed action
    [monadTy, resultTy] <- typePath (sig_body sig)
    guard (named "M.MemoristM" monadTy && named "Int" resultTy)
    pure inner

inlineInteger :: Expr -> Maybe Integer
inlineInteger action = do
    [value] <- arguments "pure" action
    HsOverLit _ literal <- pure (bareExpression value)
    HsIntegral number <- pure (ol_val literal)
    pure (il_value number)

-- A pure tree has exactly the entry block; every interior edge is an
-- applicative operand, never a sibling allocation or an assembly helper.
reusedTree :: Int -> Int -> Binding -> Maybe ()
reusedTree layers size binding = do
    [p] <- pure (m_pats binding)
    x <- patternVariable p
    end <- afterEntryTick binding
    nest layers end >>= reusedSpine x size

nest :: Int -> Expr -> Maybe Expr
nest 0 e = child "EndT" e
nest n e = child "MoreT" e >>= nest (n - 1)

child :: String -> Expr -> Maybe Expr
child con e = do
    ([], [operand]) <- applicativeFields con e
    unary "M.lazy" operand

nil :: Expr -> Maybe ()
nil e = do
    [] <- unary "pure" e >>= arguments "L.NilT"
    pure ()

reusedSpine :: RdrName -> Int -> Expr -> Maybe ()
reusedSpine _ 0 e = nil e
reusedSpine x n e = do
    ([h], [t]) <- applicativeFields "L.ConsT" e
    guard (expressionVariable h == Just x)
    unary "M.lazy" t >>= reusedSpine x (n - 1)

sampleTree :: Binding -> Maybe ()
sampleTree binding = do
    body <- oneRhs binding
    Flow [] [_] end <- pure (flow body)
    slot <- unary "readNestedM" end
    boundArgument "M.lazy" body slot >>= nest 1 >>= literals [7, 8, 9]
  where
    literals [] e = nil e
    literals (n:ns) e = do
        ([], [h, t]) <- applicativeFields "L.ConsT" e
        guard ((unary "M.lazy" h >>= inlineInteger) == Just n)
        unary "M.lazy" t >>= literals ns

siblingArguments :: Binding -> Maybe ()
siblingArguments binding = do
    [x, y] <- traverse patternVariable (m_pats binding)
    body <- oneRhs binding
    [a, b] <- arguments "readSiblingsM" (result (flow body))
    forM_ [(x, a), (y, b)] $ \(param, slot) ->
        boundArgument "M.lazy" body slot >>= reusedSpine param 1

-- Follow Just -> pair -> suspended second field. A named action here, or
-- allocating the Batched argument before this M.lazy, breaks the witness.
queueField :: Binding -> Maybe ()
queueField binding = do
    [x, front, rear] <- traverse patternVariable (m_pats binding)
    body <- oneRhs binding
    pair <- child "M.JustT" (result (flow body))
    ([first], [second]) <- applicativeFields "M.PairT" pair
    guard (expressionVariable first == Just x)
    action <- unary "M.lazy" second
    shortCall "checkM" "BatchedT" [front, rear] action

shortCall :: String -> String -> [RdrName] -> Expr -> Maybe ()
shortCall target constructor expected action = do
    [allocate, call] <- arguments ">>=" action
    [] <- arguments target call
    fields <- unary "M.lazy" allocate >>= unary "pure" >>= arguments constructor
    guard (traverse expressionVariable fields == Just expected)

-- The second operand allocates its closed tag before suspending taggedM.
-- The doubled argument must instead be allocated by that suspended call.
computedFields :: Binding -> Maybe ()
computedFields binding = do
    [x] <- traverse patternVariable (m_pats binding)
    body <- oneRhs binding
    ([], [left, right]) <- applicativeFields "M.PairT" (result (flow body))
    first <- unary "M.lazy" left >>= localValue body
    [input, increment] <- unary "pure" (result (flow first)) >>= arguments "+"
    guard ((boundArgument "M.force" first input >>= expressionVariable) == Just x)
    one <- boundArgument "M.force" first increment >>= boundArgument "M.lazy" first
    guard (inlineInteger one == Just 1)
    action <- unary "M.lazy" (result (flow right)) >>= localValue right
    [tag, sumSlot] <- arguments "taggedM" (result (flow action))
    guard ((boundArgument "M.lazy" right tag >>= inlineInteger) == Just 7)
    boundArgument "M.lazy" action sumSlot >>= doubledInput x

doubledInput :: RdrName -> Expr -> Maybe ()
doubledInput x summed = do
    Flow [] [left, right] end <- pure (flow summed)
    let forced stmt = do
            BindStmt _ pat rhs <- pure (unLoc stmt)
            guard ((unary "M.force" rhs >>= expressionVariable) == Just x)
            patternVariable pat
    a <- forced left
    b <- forced right
    operands <- unary "pure" end >>= arguments "+"
    guard (a /= b && traverse expressionVariable operands == Just [a, b])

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

-- Follow the root suspension into the chosen Packet field. Both branches
-- retain their typed allocations; only the single simple argument uses >>=.
checkAppliedField :: Binding -> IO ()
checkAppliedField binding = unless (isJust witness) $
    fail "fieldViewsM: expected a compact typed keep of Nothing and a nested do inside the larger field"
  where
    witness = do
        body <- oneRhs binding
        (yes, no) <- unique [(y, n) | HsApp _ lazy action <- collectAst body,
            typed "M.lazy" lazy, HsIf _ _ y n <- [bareExpression (result (flow action))]]
        simple <- field yes
        [allocation, keep] <- arguments ">>=" simple
        guard (typed "keepM" keep)
        absent <- suspend allocation
        [] <- unary "pure" absent >>= arguments "M.NothingT"
        complex <- field no
        nested <- dependent complex
        absent' <- dependent nested
        [] <- unary "pure" absent' >>= arguments "M.NothingT"
        pure ()
    field branch = do
        [_, operand] <- arguments "<$>" branch
        suspend operand
    suspend expression = do
        let (fn, args) = application expression
        guard (typed "M.lazy" fn)
        [action] <- pure args
        pure action
    dependent action = do
        Flow [] [L _ (BindStmt _ pat rhs)] end <- pure (flow action)
        let (fn, args) = application end
        [use] <- pure args
        binder <- patternVariable pat
        guard (typed "keepM" fn && expressionVariable use == Just binder)
        suspend rhs
    typed target fn = maybe False (named target) (expressionVariable fn) &&
        not (null [() | HsForAllTy{} <- collectAst fn :: [HsType GhcPs]])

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
        (region, boundary) <- child "M.JustT" (result (flow body)) >>= signedResult
        path <- typePath (sig_body boundary)
        let concrete = ["M.MemoristM", "M.MaybeT", "L.ListT", "M.MaybeT", "Int"]
        guard (length path == length concrete && and (zipWith named concrete path))
        list <- child "M.JustT" region
        ([], [h, _]) <- applicativeFields "L.ConsT" list
        call <- unary "M.lazy" h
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
        box <- boundArgument "M.force" body subject >>= boundArgument "M.lazy" body
        maker <- child "M.JustT" box >>= localValue body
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
