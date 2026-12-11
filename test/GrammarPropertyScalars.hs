-- Typed scalar families supplement the recursive Int grammar. Their equations,
-- arities, local placement, constructors and bottom positions vary with Spec.
module GrammarPropertyScalars (scalarSource, scalarCases) where

import Data.List (intercalate)
import GrammarPropertySyntax

-- Label, ground scalar, named worker family. Char instances are provided by the
-- generated module; alpha variants are deliberately compiled in separate clients.
scalarCases :: [(String, String, String)]
scalarCases =
    [("Int", "Int", "Num"), ("Integer", "Integer", "Num")
    ,("Double", "Double", "Num"), ("Float", "Float", "Num")
    ,("FractionalFloat", "Float", "Fractional"), ("FractionalDouble", "Double", "Fractional")
    ,("Bool", "Bool", "Eq"), ("Char", "Char", "Eq")
    ,("OrdBool", "Bool", "Ord"), ("OrdChar", "Char", "Ord")
    ,("OuterChar", "Char", "Outer"), ("OuterDouble", "Double", "Outer")]

scalarSource :: Bool -> Spec -> String
scalarSource alpha spec = unlines (concatMap family ["Num", "Fractional", "Eq", "Ord", "Outer"] ++
    concatMap wrappers scalarCases)
  where
    ns = names alpha spec
    fun = binding ns
    sh = shape spec
    (a, b) = typeVars ns
    x = fun "sx"
    y = fun "sy"
    z = fun "sz"
    value = fun "scalarLocal"
    sibling = fun "scalarSibling"
    concrete ty = unwords (typeName ns : replicate (variables sh) ty)
    construct arguments = unwords (constructorNames ns !! selectedConstructor spec :
        map (\argument -> "(" ++ argument ++ ")") arguments)
    placed lhs body definitions = case placement spec of
        InLet -> lhs ++ " = let { " ++ intercalate "; " definitions ++ " } in " ++ body
        InWhere -> lhs ++ " = " ++ body ++ " where { " ++ intercalate "; " definitions ++ " }"
    arity = constrainedArity spec
    args = take arity [x, y, z]
    applied = take arity [x, y, y]
    (lo, hi) = constants spec
    op = case operator spec of { Add -> "+"; Sub -> "-"; Mul -> "*" }
    arithmetic = "(" ++ intercalate (" " ++ op ++ " ") (args ++ ["(" ++ show lo ++ ")"]) ++ ")"
    choice cls = if guarded spec then
        " | " ++ condition ++ " = " ++ x ++ " | otherwise = " ++ last args
        else " = if " ++ condition ++ " then " ++ x ++ " else " ++ last args
      where
        condition = x ++ (if cls == "Ord" then
            if flippedGuard spec then " < " else " >= "
            else if flippedGuard spec then " /= " else " == ") ++ last args
    family cls =
        [work ++ " :: " ++ workType
        ,unwords (work : formals) ++ workBody
        ,outer ++ " :: " ++ outerType
        ,placed (unwords [outer, x, y]) (construct sharedFields) locals
        ,broken ++ " :: " ++ outerType
        ,placed (unwords [broken, x, y]) (construct
            [if index == bottomField spec then bottom else value | index <- [0..fields sh - 1]]) locals]
      where
        work = fun ("scalarWork" ++ cls)
        outer = fun ("scalarOuter" ++ cls)
        broken = fun ("scalarBroken" ++ cls)
        context = if cls == "Outer" then "" else cls ++ " " ++ a ++ " => "
        workType = if cls == "Outer" then a ++ " -> " ++ b ++ " -> " ++ a
            else context ++ intercalate " -> " (replicate (arity + 1) a)
        outerType = "forall " ++ a ++ (if cls == "Outer" then " " ++ b else "") ++ ". " ++
            context ++ a ++ " -> " ++ (if cls == "Outer" then b else a) ++ " -> " ++ concrete a
        formals = if cls == "Outer" then [x, y] else args
        workBody = case cls of
            "Eq" -> choice cls
            "Ord" -> choice cls
            "Outer" -> " = " ++ x
            "Fractional" -> " = " ++ arithmetic ++ " / " ++ show hi
            _ -> " = " ++ arithmetic
        call = unwords (work : if cls == "Outer" then [x, y] else applied)
        locals = [value ++ " :: " ++ a, value ++ " = " ++ call,
            sibling ++ " :: " ++ a, sibling ++ " = " ++ call]
        sharedFields = take (fields sh) [value, value, sibling]
        bottom = if useUndefined spec then "undefined" else "error \"skipped scalar field\""
    wrappers (label, ty, cls) = concat
        [[fun (prefix ++ label) ++ " :: " ++ ty ++ " -> " ++ ty ++ " -> " ++ concrete ty,
          unwords [fun (prefix ++ label), x, y] ++ " = " ++
            unwords [fun (worker ++ cls), x, if cls == "Outer" then "True" else y]]
        | (prefix, worker) <- [("shared", "scalarOuter"), ("poison", "scalarBroken")]]
