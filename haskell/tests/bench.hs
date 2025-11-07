import Test.Tasty.Bench
import Control.DeepSeq

import Sorting


main :: IO ()
main = defaultMain benchmarks

benchmarks :: [Benchmark]
benchmarks =
  [ bench_insertion
  ]

  
bench_insertion :: Benchmark
bench_insertion = bgroup "insertion-sort"
  [ bench "insertion-1" $ nf insertion_sort [(1 :: Int)..(2^4)]
  , bench "insertion-2" $ nf insertion_sort [(1 :: Int)..(2^5)]
  , bench "insertion-3" $ nf insertion_sort [(1 :: Int)..(2^6)]
  , bench "insertion-4" $ nf insertion_sort [(1 :: Int)..(2^7)]
  , bench "insertion-5" $ nf insertion_sort [(1 :: Int)..(2^8)]
  ]

  
bench_selection :: Benchmark
bench_selection = bgroup "selection-sort"
  [ bench "selection-1" $ nf selection_sort [(1 :: Int)..(2^4)]
  , bench "selection-2" $ nf selection_sort [(1 :: Int)..(2^5)]
  , bench "selection-3" $ nf selection_sort [(1 :: Int)..(2^6)]
  , bench "selection-4" $ nf selection_sort [(1 :: Int)..(2^7)]
  , bench "selection-5" $ nf selection_sort [(1 :: Int)..(2^8)]
  ]
