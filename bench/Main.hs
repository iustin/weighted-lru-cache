module Main (main) where

import Data.Cache.WeightedLRU (Oversized (..), WeightedLRU)
import qualified Data.Cache.WeightedLRU as LRU
import qualified Data.List as List
import Test.Tasty.Bench (Benchmark, bench, bgroup, defaultMain, env, whnf)

main :: IO ()
main =
  defaultMain
    [ sizeGroup 10
    , sizeGroup 1000
    , sizeGroup 100000
    ]

buildCache :: Int -> WeightedLRU Int Int
buildCache n =
  List.foldl' (\c k -> LRU.insert k 1 k c) (LRU.empty Refuse n) [0 .. n - 1]

sizeGroup :: Int -> Benchmark
sizeGroup n =
  env (pure (buildCache n)) $ \c ->
    let target = n `div` 2
    in bgroup
         ("n=" ++ show n)
         [ bench "lookup/hit" (whnf (LRU.lookup target) c)
         , bench "lookup/miss" (whnf (LRU.lookup (-1)) c)
         , bench "insert/evict-1" (whnf (LRU.insert n 1 n) c)
         , bench "insert/update" (whnf (LRU.insert target 1 target) c)
         , bench "insertView/evict-1" (whnf (LRU.insertView n 1 n) c)
         , bench "insert/evict-10" (whnf (LRU.insert n (min 10 n) n) c)
         ]
