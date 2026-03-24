module Tree
    ( Tree(..)
    , solve
    ) where

import Data.Foldable (maximumBy)
import Data.Function (on)
    
class Tree a where
    moves :: a -> [(a, Int)]
    
solve :: Tree s => s -> ([s], Int)
solve = select . map descend . moves

descend :: Tree s => (s, Int) -> ([s], Int)
descend (s, p) = ap $ solve s
    where ap (t, q) = (s:t, p + q)

select :: [([s], Int)] -> ([s], Int)
select [] = ([], 0)
select xs = maximumBy (compare `on` snd) xs