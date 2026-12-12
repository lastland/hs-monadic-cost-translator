{-# LANGUAGE ScopedTypeVariables #-}
module Example where
keep :: forall a. a -> a
keep x = let unused :: a; unused = error "unused" in if True || undefined then x else unused
