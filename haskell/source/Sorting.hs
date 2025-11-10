module Sorting where

import Data.Maybe


type SortingAlgorithm = forall i. Ord i => [i] -> [i]


insertion_sort :: forall i. Ord i => [i] -> [i]
insertion_sort list
    = foldr insert [] list
  where
    insert :: i -> [i] -> [i]
    insert item [] = [item]
    insert item acc@(cand:rest)
      | item <= cand = item : acc
      | otherwise    = cand : insert item rest


selection_sort :: forall i. Ord i => [i] -> [i]
selection_sort [] = []
selection_sort list
    = fromMaybe undefined min : selection_sort rest
  where
    (min, rest) = foldr check_min (Nothing, []) list

    check_min :: i -> (Maybe i, [i]) -> (Maybe i, [i])
    check_min cand (Nothing, acc) = (Just cand, acc)
    check_min cand (Just min, acc)
      | cand < min = (Just cand, min : acc)
      | otherwise  = (Just min, cand : acc)


bubble_sort :: forall i. Ord i => [i] -> [i]
bubble_sort [] = []
bubble_sort list
    = snd $ bubble (False, list)
  where
    bubble :: (Bool, [i]) -> (Bool, [i])
    bubble (True, list') = (True, list')
    bubble (False, list') = bubble $ bubble' (True, list')

    bubble' :: (Bool, [i]) -> (Bool, [i])
    bubble' (sorted, item:[]) = (sorted, [item])
    bubble' (sorted, (cand:cand':rest))
        | cand' < cand = (False, cand' : snd (bubble' (False, cand:rest)))
        | otherwise    = (sorted', cand : rest')
      where
        (sorted', rest') = bubble' (sorted, cand':rest)


merge_sort :: forall i. Ord i => [i] -> [i]
merge_sort [] = []
merge_sort list
    = merge $ extract list
  where
    extract :: [i] -> [[i]]
    extract [] = []
    extract (item:items) = [item] : extract items

    merge :: [[i]] -> [i]
    merge (list:[]) = list
    merge lists = merge $ merge' lists

    merge' :: [[i]] -> [[i]]
    merge' [] = []
    merge' (list:[]) = [list]
    merge' (list:list':rest)
      = merge_lists list list' : merge' rest
    
    merge_lists :: Ord i => [i] -> [i] -> [i]
    merge_lists list [] = list
    merge_lists [] list' = list'
    merge_lists list@(l:rest) list'@(r:rest')
      | l < r     = l : merge_lists rest list'
      | otherwise = r : merge_lists rest' list
