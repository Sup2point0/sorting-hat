import Test.Tasty
import Test.Tasty.HUnit

import Syntax
import Sorting


main :: IO ()
main = defaultMain tests
  
tests :: TestTree
tests = testGroup "sorting-hat"
  [ test_collection "insertion-sort" $ test_algo insertion_sort
  , test_collection "selection-sort" $ test_algo selection_sort
  , test_collection "bubble-sort"    $ test_algo bubble_sort
  , test_collection "merge-sort"     $ test_algo merge_sort
  ]


-- | Unsorted integers
ui :: [Int]
ui = [4, 7, 6, 1, 3, 2, 8, 5, 0, 9]

-- | Sorted integers
si :: [Int]
si = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]

-- | Unsorted strings
us :: [Char]
us = "mcushfjflqpaosuxyztshdemfmvlcosis"

-- | Sorted strings
ss :: [Char]
ss = "accdefffhhijllmmmoopqssssstuuvxyz"


test_algo :: (forall i. Ord i => [i] -> [i]) -> [Assertion]
test_algo algo =
  [ algo @() [] === []
  , algo [0] === [0]
  , algo ui === si
  , algo us === ss
  ]
