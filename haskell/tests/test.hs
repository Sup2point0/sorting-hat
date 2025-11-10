import Test.Tasty
import Test.Tasty.HUnit

import Data.List

import Syntax
import Sorting
import Heapsort


main :: IO ()
main = defaultMain tests
  
tests :: TestTree
tests = testGroup "sorting-hat"
  [ test_collection "insertion-sort" $ test_algo insertion_sort
  , test_collection "selection-sort" $ test_algo selection_sort
  , test_collection "bubble-sort"    $ test_algo bubble_sort
  , test_collection "merge-sort"     $ test_algo merge_sort

  , test_collection "heap-construct" $ test_heap_construct
  , test_collection "heap-sort"      $ test_algo heap_sort
  ]


test_algo :: (forall i. Ord i => [i] -> [i]) -> [Assertion]
test_algo algo =
  [ algo @() [] === []
  , algo [0] === [0]
  , algo [4, 7, 6, 1, 3, 2, 8, 5, 0, 9] === [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
  , algo "mcushfjflqpaosuxyztshdemfmvlcosis" === "accdefffhhijllmmmoopqssssstuuvxyz"
  ]


test_heap_construct :: [Assertion]
test_heap_construct =
  [ (sort . unheap . heap) [0, 1, 2, 3, 4, 5, 6, 7] === [0, 1, 2, 3, 4, 5, 6, 7]
  ]
