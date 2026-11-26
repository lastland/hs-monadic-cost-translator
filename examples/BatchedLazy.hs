module BatchedLazy where

-- The front is in FIFO order; the rear is newest first.
-- After check, an empty front implies an empty rear.
data Batched a = Batched [a] [a]

empty :: Batched a
empty = Batched [] []

enqueue :: Batched a -> a -> Batched a
enqueue (Batched front rear) x = check (Batched front (x : rear))

dequeue :: Batched a -> Maybe (a, Batched a)
dequeue (Batched [] _) = Nothing
dequeue (Batched (x : front) rear) = Just (x, check (Batched front rear))

check :: Batched a -> Batched a
check (Batched [] rear) = Batched (reverseRear rear) []
check queue = queue

reverseRear :: [a] -> [a]
reverseRear rear = rev rear []
  where
    rev [] acc = acc
    rev (x : xs) acc = rev xs (x : acc)

potential :: Batched a -> Int
potential (Batched _ rear) = count rear
  where
    count :: [b] -> Int
    count [] = 0
    count (_ : xs) = 1 + count xs
