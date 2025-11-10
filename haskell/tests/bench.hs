{-# LANGUAGE ImpredicativeTypes #-}
import Test.Tasty.Bench
import Control.DeepSeq

import Sorting


main :: IO ()
main = defaultMain benchmarks

benchmarks :: [Benchmark]
benchmarks =
  [ bgroup (_PREFIX_GROUP_ ++ "String")     $ bench_string algos strs
  , bgroup (_PREFIX_GROUP_ ++ "Pre-sorted") $ bench_presorted algos [1..4]
  ]


_PREFIX_GROUP_ = "\n  ## "
_PREFIX_TEST_ = "\n  >> "

algos :: [(String, SortingAlgorithm)]
algos =
  [ ("insertion", insertion_sort)
  , ("selection", selection_sort)
  , ("merge",     merge_sort)
  , ("bubble",    bubble_sort)
  ]

strs :: [String]
strs =
  [ "pqoinehcoifwm"
  , "quidnchoqewgfxphm29wziDHNPW"
  , "096v1pekyhlkjapa-c-098-q1piwhe1ekjk1je12ug1dmn"
  , "08a7sdbc19xdkjsfhkljsdf98syc98webyrhoxhbsodkhasofciyew0oirybqohaislkdnqjonhda"
  ]


bench_string :: [(String, SortingAlgorithm)] -> [String] -> [Benchmark]
bench_string algos strs
    = map bench' strs
  where
    bench' :: String -> Benchmark
    bench' str = bgroup name $ map setup algos
      where
        name :: String
        name = _PREFIX_TEST_ ++ show (length str) ++ " chars"

        setup :: (String, SortingAlgorithm) -> Benchmark
        setup (name, algo) = bench name $ nf algo str


bench_presorted :: [(String, SortingAlgorithm)] -> [Int] -> [Benchmark]
bench_presorted algos ns
    = map bench' ns
  where
    bench' :: Int -> Benchmark
    bench' n = bgroup name $ map setup algos
      where
        n' :: Int
        n' = n + 3

        name :: String
        name = _PREFIX_TEST_ ++ "2^" ++ show n'

        setup :: (String, SortingAlgorithm) -> Benchmark
        setup (name, algo) = bench name $ nf algo [(1 :: Int)..(2^n')]
