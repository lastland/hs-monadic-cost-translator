module ConstructorLayoutChecks (checkConstructorLayout) where

import Control.Monad (forM_, unless, when)
import Data.Data (Data, cast, gmapQ)
import Data.List (sort, unsnoc)
import Data.Maybe (isJust, mapMaybe)
import GHC
    ( ExprLStmt, GhcPs, HsBind, HsBindLR(..), HsExpr(..), HsOverLit(..), Match(..)
    , MatchGroup, OverLitVal(..), StmtLR(..), unLoc )
import GHC.Types.Name.Occurrence (isTvOcc)
import GHC.Types.Name.Reader (RdrName, rdrNameOcc)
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
    let pairFields expr = do
            [value] <- arguments "pure" expr
            arguments "M.PairT" value
    select "computedFieldM" >>= checkBothNamed "computedFieldM" pairFields
    select "siblingArgumentsM" >>= checkBothNamed "siblingArgumentsM" (arguments "readSiblingsM")
    checked "scopedFieldM" >>= checkQuantifiedScope
    shallow <- blockDepth . m_grhss <$> checked "shallowM"
    forM_ ["deepM", "longListM"] $ \name -> do
        depth <- blockDepth . m_grhss <$> checked name
        when (depth > shallow) $
            fail (name ++ ": constructor layout gets deeper with the input: shallow=" ++
                  show shallow ++ ", actual=" ++ show depth)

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
checkBothNamed name fields binding = do
    let body = m_grhss binding
        locals = map fst (definedActions body)
        namedSlots = [slot | L _ (BindStmt _ pat rhs) <- collectAst body :: [ExprLStmt GhcPs],
            Just slot <- [patternVariable pat], Just [action] <- [arguments "M.lazy" rhs],
            target <- suspendedNames [action], target `elem` locals]
        selected = oneRhs binding >>= terminal >>= fields >>= mapM expressionVariable
    case selected of
        Just [x, y] | x /= y && all (`elem` namedSlots) [x, y] -> pure ()
        _ -> fail (name ++ ": expected both constructor fields/arguments to suspend named actions")
  where
    terminal expr = case bareExpression expr of
        HsLet _ _ inner -> terminal inner
        HsDo _ _ stmts -> unsnoc (unLoc stmts) >>= terminalExpression . snd >>= terminal
        _ -> Just expr

-- The outer Just suspends an explicitly quantified expression. Its list field
-- mentions the quantified variable, so its action belongs inside that scope.
checkQuantifiedScope :: Binding -> IO ()
checkQuantifiedScope binding = do
    let innerActions =
            [body | (_, parent) <- definedActions (m_grhss binding),
             any (isJust . arguments "M.JustT") (collectAst parent),
             let uses = suspendedNames (suspensions parent),
             (child, body) <- definedActions parent, child `elem` uses]
        hasScopedAnnotation body = or
            [any (isTvOcc . rdrNameOcc) (collectAst signature :: [RdrName])
            | ExprWithTySig _ _ signature <- collectAst body :: [HsExpr GhcPs]]
    unless (any hasScopedAnnotation innerActions) $
        fail "scopedFieldM: the annotated child action escaped the explicitly quantified expression"

-- Sibling actions add width; nesting a new do/let per constructor adds depth.
blockDepth :: Data a => a -> Int
blockDepth tree = level + maximum (0 : gmapQ blockDepth tree)
  where
    level = case cast tree :: Maybe (HsExpr GhcPs) of
        Just HsDo{} -> 1
        Just HsLet{} -> 1
        _ -> 0
