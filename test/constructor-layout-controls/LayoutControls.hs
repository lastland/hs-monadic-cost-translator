module LayoutControls where

import qualified Memorist.Data.List as L
import qualified Memorist.Memorist as M

data NestedT a = MoreT (M.Th (NestedT a)) | EndT (M.Th a)

direct, helper, escaped :: M.Th Int -> M.MemoristM (NestedT (L.ListT Int))
direct x = do
    M.tick
    MoreT <$> M.lazy (EndT <$> M.lazy (L.ConsT x <$> M.lazy (pure L.NilT)))

helper x = do
    M.tick
    let build = EndT <$> M.lazy (L.ConsT x <$> M.lazy (pure L.NilT))
    MoreT <$> M.lazy build

escaped x = do
    M.tick
    items <- M.lazy (L.ConsT x <$> M.lazy (pure L.NilT))
    MoreT <$> M.lazy (pure (EndT items))

singleForce :: M.Th Int -> M.MemoristM Int
singleForce x = do
    value <- M.force x
    pure (value + value)
