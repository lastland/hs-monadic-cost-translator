module Cost.Translate.Output.Runtime
    ( thunkType
    , thunkDemandType
    , monadicType
    , lazyThunk
    , force
    , tval
    , tick
    , typedTick
    ) where

import Cost.Translate.Output.Ast (Expr, Ty)
import Cost.Translate.Output.Expressions (ann, call, v)
import Cost.Translate.Output.Types (t, tc)

thunkType, thunkDemandType, monadicType :: Ty -> Ty
thunkType ty = tc "M.Th" [ty]
thunkDemandType ty = tc "M.ThD" [ty]
monadicType ty = tc "M.MemoristM" [ty]

lazyThunk, force, tval :: Expr -> Expr
lazyThunk action = call "M.lazy" [action]
force thunk = call "M.force" [thunk]
tval thunk = call "M.tval" [thunk]

tick, typedTick :: Expr
tick = v "M.tick"
typedTick = ann tick (monadicType (t "()"))
