module Main (main) where

import Control.Exception (evaluate)
import qualified Data.Cache.LRU as LruCache
import Data.Cache.WeightedLRU (Oversized (..), WeightedLRU)
import qualified Data.Cache.WeightedLRU as WLRU
import qualified Data.List as List
import qualified Data.LruCache as LruCaching
import Test.Tasty.Bench (Benchmark, bench, bgroup, defaultMain, whnf)

main :: IO ()
main = do
  g10 <- makeGroup 10
  g1k <- makeGroup 1000
  g100k <- makeGroup 100000
  defaultMain [g10, g1k, g100k]

buildWeighted :: Int -> WeightedLRU Int Int
buildWeighted n =
  List.foldl' (\c k -> WLRU.insert k 1 k c) (WLRU.empty Refuse n) [0 .. n - 1]

buildLruCache :: Int -> LruCache.LRU Int Int
buildLruCache n =
  List.foldl' (\c k -> LruCache.insert k k c) (LruCache.newLRU (Just (fromIntegral n))) [0 .. n - 1]

buildLruCaching :: Int -> LruCaching.LruCache Int Int
buildLruCaching n =
  List.foldl' (\c k -> LruCaching.insert k k c) (LruCaching.empty n) [0 .. n - 1]

forceLookup :: (k -> c -> Maybe (v, c)) -> k -> c -> Bool
forceLookup f k c = case f k c of
  Nothing      -> False
  Just (_, c') -> c' `seq` True

makeGroup :: Int -> IO Benchmark
makeGroup n = do
  wc <- evaluate (buildWeighted n)
  _ <- evaluate (length (WLRU.toList wc))
  lc <- evaluate (buildLruCache n)
  _ <- evaluate (length (LruCache.toList lc))
  hc <- evaluate (buildLruCaching n)
  _ <- evaluate (LruCaching.lookup 0 hc)
  let target = n `div` 2
  pure $
    bgroup
      ("n=" ++ show n)
      [ bgroup
          "lookup/hit"
          [ bench "weighted-lru-cache" (whnf (forceLookup WLRU.lookup target) wc)
          , bench "lrucache" (whnf (fst . LruCache.lookup target) lc)
          , bench "lrucaching" (whnf (forceLookup LruCaching.lookup target) hc)
          ]
      , bgroup
          "lookup/miss"
          [ bench "weighted-lru-cache" (whnf (WLRU.lookup (-1)) wc)
          , bench "lrucache" (whnf (snd . LruCache.lookup (-1)) lc)
          , bench "lrucaching" (whnf (LruCaching.lookup (-1)) hc)
          ]
      , bgroup
          "insert/evict-1"
          [ bench "weighted-lru-cache" (whnf (WLRU.insert n 1 n) wc)
          , bench "lrucache" (whnf (LruCache.insert n n) lc)
          , bench "lrucaching" (whnf (LruCaching.insert n n) hc)
          ]
      ]
