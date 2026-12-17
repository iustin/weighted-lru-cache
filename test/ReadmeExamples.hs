{-# LANGUAGE BangPatterns #-}

module ReadmeExamples
  ( ImageCache (..)
  , newImageCache
  , fetchImage
  , PictureId
  , SearchResult
  , SearchCache (..)
  , newSearchCache
  , lookupOrSearch
  , runReadmeExamples
  ) where

import Control.Exception (evaluate)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Cache.WeightedLRU as LRU
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map

-- Begin README example 1
newtype ImageCache = ImageCache (IORef (LRU.WeightedLRU FilePath BS.ByteString))

newImageCache :: Int -> IO ImageCache
newImageCache maxBytes = ImageCache <$> newIORef (LRU.empty LRU.Refuse maxBytes)

fetchImage :: ImageCache -> FilePath -> IO BS.ByteString -> IO BS.ByteString
fetchImage (ImageCache ref) path decodeImage = do
  mHit <- atomicModifyIORef' ref $ \c -> case LRU.lookup path c of
    Nothing      -> (c, Nothing)
    Just (bs, c') -> (c', Just bs)
  case mHit of
    Just bs -> pure bs
    Nothing -> do
      bs <- decodeImage >>= evaluate
      let !weight = 128 + BS.length bs
      atomicModifyIORef' ref $ \c -> (LRU.insert path weight bs c, ())
      pure bs
-- End README example 1

-- Begin README example 2
type PictureId = Int
type SearchResult = Map.Map PictureId String

newtype SearchCache = SearchCache (IORef (LRU.WeightedLRU String SearchResult))

newSearchCache :: Int -> IO SearchCache
newSearchCache maxPictures =
  SearchCache <$> newIORef (LRU.empty LRU.KeepAlone maxPictures)

lookupOrSearch :: SearchCache -> String -> IO SearchResult -> IO SearchResult
lookupOrSearch (SearchCache ref) query runSearch = do
  mHit <- atomicModifyIORef' ref $ \c -> case LRU.lookup query c of
    Nothing        -> (c, Nothing)
    Just (res, c') -> (c', Just res)
  case mHit of
    Just res -> pure res
    Nothing  -> do
      res <- runSearch >>= evaluate
      let !weight = max 1 (Map.size res)
      atomicModifyIORef' ref $ \c -> (LRU.insert query weight res c, ())
      pure res
-- End README example 2

-- | Smoke-test both README examples at runtime.
runReadmeExamples :: IO ()
runReadmeExamples = do
  ic@(ImageCache iref) <- newImageCache 300
  img1 <- fetchImage ic "a.png" (pure (BS8.pack "hello"))
  img1Again <- fetchImage ic "a.png" (error "should hit cache")
  when (img1 /= img1Again) $ error "ImageCache mismatch"
  icState <- readIORef iref
  when (LRU.size icState /= 1) $ error "ImageCache unexpected size"

  sc@(SearchCache sref) <- newSearchCache 3
  let big = Map.fromList [(1, "a"), (2, "b"), (3, "c"), (4, "d")]
  res1 <- lookupOrSearch sc "all" (pure big)
  res1Again <- lookupOrSearch sc "all" (error "should hit cache under KeepAlone")
  when (res1 /= res1Again) $ error "SearchCache mismatch"
  scState <- readIORef sref
  when (LRU.size scState /= 1 || LRU.total scState /= 4) $
    error "SearchCache unexpected KeepAlone state"
