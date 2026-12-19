{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}

-- |
-- Module      : Data.Cache.WeightedLRU.Internal
-- Copyright   : (c) 2026 Iustin Pop
-- License     : BSD-3-Clause
-- Maintainer  : Iustin Pop <iustin@k1024.org>
--
-- __Internal module.__ This module is exposed for testing and inspection only;
-- it is outside the Package Versioning Policy (PVP) and may change without
-- notice in any release. Prefer importing "Data.Cache.WeightedLRU".
module Data.Cache.WeightedLRU.Internal
  ( -- * Types
    WeightedLRU (..)
  , Weight
  , Tick
  , Entry (..)
  , Oversized (..)
  , Inserted (..)

    -- * Construction
  , empty
  , fromList

    -- * Query
  , limit
  , oversized
  , total
  , size
  , null
  , lookup
  , peek
  , member

    -- * Insertion
  , insert
  , insertView

    -- * Deletion
  , delete
  , deleteView
  , pop
  , clear

    -- * Limits
  , setLimit
  , setLimitView

    -- * Conversion
  , toList

    -- * Internal helpers
  , withTick
  , nextTick
  ) where

import Control.DeepSeq (NFData (..))
import Data.Int (Int64)
import qualified Data.List as List
import Data.OrdPSQ (OrdPSQ)
import qualified Data.OrdPSQ as OrdPSQ
import GHC.Stack (HasCallStack)
import Prelude hiding (lookup, null)

-- | Non-negative cost associated with a cache entry or a cache's total limit.
--
-- Passing a negative weight or limit is a programming error and raises an
-- exception via 'error' (with 'HasCallStack'). Callers computing weights from
-- untrusted or unsigned sizes should guard against negative values or 'Int'
-- wrap-around: pass @'max' 0 w@ for a total insert, @'max' 1 w@ to prevent
-- unbounded zero-weight accumulation, or @entryOverhead + 'max' 0 payloadCost@
-- to account for per-entry overhead and bound entry count to at most
-- @'limit' c \`div\` entryOverhead@.
type Weight = Int

-- | Logical timestamp used to order entries by recency of use (smaller ticks
-- are older \/ least recently used). Resets on 'clear', oversized 'KeepAlone'
-- inserts, or counter renumbering at 'maxBound'.
type Tick = Int64

-- | Value wrapper stored inside the underlying 'OrdPSQ'.
--
-- 'OrdPSQ' evaluates values to weak head normal form; this wrapper unpacks and
-- forces the 'Weight' while keeping the cached value @v@ lazy (including across
-- 'fmap').
data Entry v = Entry {-# UNPACK #-} !Weight v
  deriving (Eq, Show, Functor)

instance NFData v => NFData (Entry v) where
  rnf (Entry _ v) = rnf v

-- | Policy for entries whose weight exceeds the cache's 'limit', chosen once
-- when the cache is constructed with 'empty' or 'fromList' so that 'insert'
-- and 'setLimit' always agree.
data Oversized
  = -- | Reject any entry with weight greater than 'limit'. If its key was
    -- already in the cache, the old entry is removed so that a stale value
    -- never survives a refused update. Under 'Refuse', @'total' c <= 'limit' c@
    -- always holds.
    Refuse
  | -- | Store an oversized entry alone, evicting all other entries. Under
    -- 'KeepAlone', @'total' c <= 'limit' c || 'size' c == 1@ always holds.
    KeepAlone
  deriving (Eq, Ord, Show, Enum, Bounded)

instance NFData Oversized where
  rnf Refuse    = ()
  rnf KeepAlone = ()

-- | Summary of what an 'insertView' call changed in the cache, for callers
-- that account for values leaving the cache.
data Inserted k v = Inserted
  { replaced :: Maybe (Weight, v)
    -- ^ The key's previous weight and value, if the key was already present.
    -- A replaced entry is never also listed in 'evicted', including when the
    -- new entry exceeds the limit.
  , evicted  :: [(k, Weight, v)]
    -- ^ Other entries dropped to make room, in eviction order (oldest / least
    -- recently used first).
  , stored   :: !Bool
    -- ^ 'True' if the new entry was stored; 'False' if 'Refuse' turned it away
    -- because its weight exceeded 'limit'.
  } deriving (Eq, Show, Functor)

instance (NFData k, NFData v) => NFData (Inserted k v) where
  rnf (Inserted r e s) = rnf r `seq` rnf e `seq` rnf s

-- | A pure LRU cache bounded by the total 'Weight' of its entries.
--
-- The cache structure and entry weights are strict; cached values @v@ are
-- stored lazily and never forced by cache operations.
--
-- 'Eq' compares the 'Oversized' policy, 'limit', contents, and order of use,
-- ignoring internal tick counters. 'Show' renders the cache as a 'fromList'
-- expression so that it round-trips with 'fromList'.
data WeightedLRU k v = WeightedLRU
  { cacheOversized :: !Oversized
    -- ^ Policy for entries heavier than 'cacheLimit'.
  , cacheLimit     :: {-# UNPACK #-} !Weight
    -- ^ Maximum allowed total weight.
  , cacheTotal     :: {-# UNPACK #-} !Weight
    -- ^ Running sum of weights of all entries currently stored.
  , cacheTick      :: {-# UNPACK #-} !Tick
    -- ^ Next logical tick to assign on insert or hit.
  , cacheQueue     :: !(OrdPSQ k Tick (Entry v))
    -- ^ Priority search queue mapping keys to @(tick, Entry weight value)@.
  }

instance Functor (WeightedLRU k) where
  fmap f c =
    c { cacheQueue = OrdPSQ.map (\_ _ (Entry w v) -> Entry w (f v)) (cacheQueue c) }
  x <$ c =
    c { cacheQueue = OrdPSQ.map (\_ _ (Entry w _) -> Entry w x) (cacheQueue c) }

instance (Eq k, Eq v) => Eq (WeightedLRU k v) where
  c1 == c2 =
    cacheOversized c1 == cacheOversized c2
      && cacheLimit c1 == cacheLimit c2
      && cacheTotal c1 == cacheTotal c2
      && size c1 == size c2
      && toList c1 == toList c2

instance (Show k, Show v) => Show (WeightedLRU k v) where
  showsPrec d c =
    showParen (d > 10) $
      showString "fromList "
        . showsPrec 11 (cacheOversized c)
        . showChar ' '
        . showsPrec 11 (cacheLimit c)
        . showChar ' '
        . showsPrec 11 (toList c)

instance (NFData k, NFData v) => NFData (WeightedLRU k v) where
  rnf (WeightedLRU o l t tk q) =
    rnf o `seq` rnf l `seq` rnf t `seq` rnf tk `seq` rnf q

-- | /O(1)/. Construct an empty cache with the given 'Oversized' policy and
-- weight limit.
--
-- Calls 'error' (with 'HasCallStack') if the limit is negative.
--
-- A limit of @0@ with 'Refuse' keeps only zero-weight entries (effectively
-- disabling caching for positive weights). With 'KeepAlone', it holds either a
-- single positive-weight entry or any number of zero-weight entries, never
-- both.
empty :: HasCallStack => Oversized -> Weight -> WeightedLRU k v
empty !pol !lim
  | lim < 0   = negativeLimitError "empty" lim
  | otherwise = WeightedLRU pol lim 0 0 OrdPSQ.empty

-- | /O(m log n)/ time and /O(m)/ transient space for an input list of length
-- @m@. Construct a cache from a list of @(key, weight, value)@ triples ordered
-- most recently used first (the same order produced by 'toList').
--
-- Semantically equivalent to inserting the entries from last to first into
-- @'empty' pol lim@:
--
-- @
-- fromList pol lim = foldr (\\(k, w, v) -> insert k w v) (empty pol lim)
-- @
--
-- Reverses the input spine up front so large lists do not overflow the stack,
-- which holds /O(m)/ transient list space regardless of @lim@. Zero-weight
-- entries follow the same rules as 'insert' (guard with @'max' 1 w@ or
-- @entryOverhead + w@ if bounding entry count).
--
-- For every cache @c@, @'fromList' ('oversized' c) ('limit' c) ('toList' c) == c@.
-- Calls 'error' (with 'HasCallStack') if the limit or any entry weight is
-- negative.
fromList :: (HasCallStack, Ord k) => Oversized -> Weight -> [(k, Weight, v)] -> WeightedLRU k v
fromList !pol !lim xs
  | lim < 0   = negativeLimitError "fromList" lim
  | otherwise =
      List.foldl'
        (\acc (k, w, v) -> if w < 0 then negativeWeightError "fromList" w else insert k w v acc)
        (WeightedLRU pol lim 0 0 OrdPSQ.empty)
        (reverse xs)
{-# INLINABLE fromList #-}

-- | /O(1)/. The cache's weight limit.
limit :: WeightedLRU k v -> Weight
limit = cacheLimit

-- | /O(1)/. The cache's policy for entries heavier than 'limit'.
oversized :: WeightedLRU k v -> Oversized
oversized = cacheOversized

-- | /O(1)/. The sum of the weights of all entries currently in the cache.
total :: WeightedLRU k v -> Weight
total = cacheTotal

-- | /O(1)/. The number of entries currently in the cache.
size :: WeightedLRU k v -> Int
size = OrdPSQ.size . cacheQueue

-- | /O(1)/. 'True' if the cache holds no entries.
null :: WeightedLRU k v -> Bool
null = OrdPSQ.null . cacheQueue

-- | /O(log n)/ amortized (single-threaded); /O((k + 1) log n)/ single-call
-- worst case when evicting @k@ entries. Insert a key, weight, and value as the
-- most recently used entry, evicting least recently used entries as needed so
-- the cache satisfies its invariant.
--
-- * Re-inserting an existing key replaces its weight and value and marks it
--   most recently used.
-- * If @w > 'limit' c@: under 'Refuse', the entry is not stored (and any
--   existing entry for @k@ is removed); under 'KeepAlone', everything else is
--   evicted in /O(1)/ and the new entry is stored alone.
-- * Zero-weight entries are allowed and never cause eviction on their own
--   (except when inserted next to a single oversized entry under 'KeepAlone'),
--   so a cache of only zero-weight entries can grow without bound. Pass
--   @'max' 1 w@ or @entryOverhead + w@ to bound entry count as well.
-- * Calls 'error' (with 'HasCallStack') if @w < 0@.
insert :: (HasCallStack, Ord k) => k -> Weight -> v -> WeightedLRU k v -> WeightedLRU k v
insert k !w v c
  | w < 0 = negativeWeightError "insert" w
  | w > lim = case pol of
      Refuse -> case OrdPSQ.deleteView k (cacheQueue c) of
        Nothing                    -> c
        Just (_, Entry oldW _, q') ->
          c { cacheTotal = cacheTotal c - oldW, cacheQueue = q' }
      KeepAlone ->
        c { cacheTotal = w, cacheTick = 1, cacheQueue = OrdPSQ.singleton k 0 (Entry w v) }
  | otherwise =
      let !(tot1, q1) = case OrdPSQ.deleteView k (cacheQueue c) of
            Nothing                    -> (cacheTotal c, cacheQueue c)
            Just (_, Entry oldW _, q') -> (cacheTotal c - oldW, q')
          !target = lim - w
          !(tot2, q2) = evictDrop False target tot1 q1
          !(tk, q3) = nextTickAndQueue (cacheTick c) q2
          !q4 = OrdPSQ.insert k tk (Entry w v) q3
      in c { cacheTotal = tot2 + w, cacheTick = tk + 1, cacheQueue = q4 }
  where
    lim = cacheLimit c
    pol = cacheOversized c
{-# INLINABLE insert #-}

-- | /O(log n)/ amortized (single-threaded); /O((k + 1) log n)/ single-call
-- worst case for @k@ evicted entries (or /O(log n + k log k)/ under
-- 'KeepAlone' when inserting an oversized entry). Like 'insert', but also
-- returns an t'Inserted' summary describing any replaced entry, all evicted
-- entries (oldest first), and whether the new entry was stored.
--
-- Under 'KeepAlone' with @w > 'limit' c@, the 'evicted' list is built lazily
-- from the previous queue so callers that ignore 'evicted' avoid sorting it;
-- force or discard the t'Inserted' value promptly if you do not want the old
-- queue retained.
--
-- Calls 'error' (with 'HasCallStack') when the result pair is evaluated if
-- @w < 0@.
insertView
  :: (HasCallStack, Ord k)
  => k -> Weight -> v -> WeightedLRU k v -> (Inserted k v, WeightedLRU k v)
insertView k !w v c
  | w < 0 = negativeWeightError "insertView" w
  | w > lim = case pol of
      Refuse -> case OrdPSQ.deleteView k (cacheQueue c) of
        Nothing ->
          (Inserted Nothing [] False, c)
        Just (_, Entry oldW oldV, q') ->
          let !c' = c { cacheTotal = cacheTotal c - oldW, cacheQueue = q' }
          in (Inserted (Just (oldW, oldV)) [] False, c')
      KeepAlone ->
        let !(mRepl, q1) = case OrdPSQ.deleteView k (cacheQueue c) of
              Nothing                       -> (Nothing, cacheQueue c)
              Just (_, Entry oldW oldV, q') -> (Just (oldW, oldV), q')
            ev = toListOldestFirst q1
            !c' = c { cacheTotal = w, cacheTick = 1, cacheQueue = OrdPSQ.singleton k 0 (Entry w v) }
        in (Inserted mRepl ev True, c')
  | otherwise =
      let !(mRepl, tot1, q1) = case OrdPSQ.deleteView k (cacheQueue c) of
            Nothing                       -> (Nothing, cacheTotal c, cacheQueue c)
            Just (_, Entry oldW oldV, q') -> (Just (oldW, oldV), cacheTotal c - oldW, q')
          !target = lim - w
          !(ev, tot2, q2) = evictCollect False target tot1 q1
          !(tk, q3) = nextTickAndQueue (cacheTick c) q2
          !q4 = OrdPSQ.insert k tk (Entry w v) q3
          !c' = c { cacheTotal = tot2 + w, cacheTick = tk + 1, cacheQueue = q4 }
      in (Inserted mRepl ev True, c')
  where
    lim = cacheLimit c
    pol = cacheOversized c
{-# INLINABLE insertView #-}

-- | /O(log n)/. Look up a key in the cache. If present, returns its value and
-- an updated cache with the key marked as most recently used; otherwise
-- returns 'Nothing'.
lookup :: Ord k => k -> WeightedLRU k v -> Maybe (v, WeightedLRU k v)
lookup k c
  | cacheTick c < maxBound =
      let !tk = cacheTick c
      in case OrdPSQ.deleteView k (cacheQueue c) of
           Nothing -> Nothing
           Just (_, e@(Entry _ v), q1) ->
             let !q2 = OrdPSQ.insert k tk e q1
                 !c' = c { cacheTick = tk + 1, cacheQueue = q2 }
             in Just (v, c')
  | otherwise = lookupRenumber k c
{-# INLINABLE lookup #-}

lookupRenumber :: Ord k => k -> WeightedLRU k v -> Maybe (v, WeightedLRU k v)
lookupRenumber k c =
  case OrdPSQ.lookup k (cacheQueue c) of
    Nothing -> Nothing
    Just (_, e@(Entry _ v)) ->
      let !(tk, q1) = renumberQueue (cacheQueue c)
          !q2 = OrdPSQ.insert k tk e q1
          !c' = c { cacheTick = tk + 1, cacheQueue = q2 }
      in Just (v, c')
{-# NOINLINE lookupRenumber #-}

-- | /O(log n)/. Look up a key's value without updating its recency of use.
peek :: Ord k => k -> WeightedLRU k v -> Maybe v
peek k c = case OrdPSQ.lookup k (cacheQueue c) of
  Nothing             -> Nothing
  Just (_, Entry _ v) -> Just v
{-# INLINABLE peek #-}

-- | /O(log n)/. Check whether a key is present in the cache without updating
-- its recency of use.
member :: Ord k => k -> WeightedLRU k v -> Bool
member k = OrdPSQ.member k . cacheQueue
{-# INLINABLE member #-}

-- | /O(log n)/. Delete a key from the cache, returning the cache unchanged if
-- the key is absent.
delete :: Ord k => k -> WeightedLRU k v -> WeightedLRU k v
delete k c = maybe c snd (deleteView k c)
{-# INLINABLE delete #-}

-- | /O(log n)/. Delete a key from the cache, returning its @(weight, value)@
-- and the updated cache if it was present.
deleteView :: Ord k => k -> WeightedLRU k v -> Maybe ((Weight, v), WeightedLRU k v)
deleteView k c = case OrdPSQ.deleteView k (cacheQueue c) of
  Nothing                       -> Nothing
  Just (_, Entry oldW oldV, q') ->
    let !c' = c { cacheTotal = cacheTotal c - oldW, cacheQueue = q' }
    in Just ((oldW, oldV), c')
{-# INLINE deleteView #-}

-- | /O(log n)/. Remove and return the least recently used (oldest) entry, if
-- the cache is non-empty.
pop :: Ord k => WeightedLRU k v -> Maybe ((k, Weight, v), WeightedLRU k v)
pop c = case OrdPSQ.minView (cacheQueue c) of
  Nothing                          -> Nothing
  Just (k, _, Entry oldW oldV, q') ->
    let !c' = c { cacheTotal = cacheTotal c - oldW, cacheQueue = q' }
    in Just ((k, oldW, oldV), c')
{-# INLINABLE pop #-}

-- | /O(1)/. Remove all entries from the cache, keeping its 'Oversized' policy
-- and 'limit'.
clear :: WeightedLRU k v -> WeightedLRU k v
clear c = c { cacheTotal = 0, cacheTick = 0, cacheQueue = OrdPSQ.empty }

-- | /O(k log n)/ for @k@ evicted entries. Change the cache's weight limit,
-- evicting the oldest entries under the cache's 'Oversized' policy until the
-- invariant holds:
--
-- * Under 'Refuse', evicts oldest first while @'total' c > newLimit@ (so for a
--   limit of @0@, all positive-weight entries and any older zero-weight
--   entries are evicted, while zero-weight entries newer than the last
--   positive-weight entry survive).
-- * Under 'KeepAlone', evicts oldest first while @'total' c > newLimit@ and
--   more than one entry remains.
--
-- Calls 'error' (with 'HasCallStack') if @newLimit < 0@.
setLimit :: (HasCallStack, Ord k) => Weight -> WeightedLRU k v -> WeightedLRU k v
setLimit !newLim c
  | newLim < 0 = negativeLimitError "setLimit" newLim
  | otherwise  =
      let !keepOne = cacheOversized c == KeepAlone
          !(tot', q') = evictDrop keepOne newLim (cacheTotal c) (cacheQueue c)
      in c { cacheLimit = newLim, cacheTotal = tot', cacheQueue = q' }
{-# INLINABLE setLimit #-}

-- | /O(k log n)/ for @k@ evicted entries. Like 'setLimit', but also returns
-- the list of evicted entries in eviction order (oldest first).
--
-- Calls 'error' (with 'HasCallStack') when the result pair is evaluated if
-- @newLimit < 0@.
setLimitView
  :: (HasCallStack, Ord k)
  => Weight -> WeightedLRU k v -> ([(k, Weight, v)], WeightedLRU k v)
setLimitView !newLim c
  | newLim < 0 = negativeLimitError "setLimitView" newLim
  | otherwise  =
      let !keepOne = cacheOversized c == KeepAlone
          !(ev, tot', q') = evictCollect keepOne newLim (cacheTotal c) (cacheQueue c)
          !c' = c { cacheLimit = newLim, cacheTotal = tot', cacheQueue = q' }
      in (ev, c')
{-# INLINABLE setLimitView #-}

-- | /O(n log n)/. Return all entries currently in the cache, ordered most
-- recently used first.
toList :: WeightedLRU k v -> [(k, Weight, v)]
toList c =
  [ (k, w, v)
  | (k, _, Entry w v) <- entriesByTick (flip compare) (cacheQueue c)
  ]

-- | /O(n log n)/. Set the cache's next tick counter to @t@ and renumber all
-- existing entries consecutively ending at @t - 1@, preserving their order of
-- use. Exposed so tests can exercise tick counter renumbering near 'maxBound'.
--
-- Calls 'error' if @t < fromIntegral ('size' c)@.
withTick :: (HasCallStack, Ord k) => Tick -> WeightedLRU k v -> WeightedLRU k v
withTick !t c
  | t < 0 || toInteger t < toInteger n =
      error $ "Data.Cache.WeightedLRU.Internal.withTick: tick " ++ show t ++ " is smaller than cache size " ++ show n
  | otherwise =
      let !q' = renumberFrom (t - fromIntegral n) (cacheQueue c)
      in c { cacheTick = t, cacheQueue = q' }
  where
    !n = size c
{-# INLINABLE withTick #-}

-- | /O(1)/. Read the next logical tick counter that will be assigned.
nextTick :: WeightedLRU k v -> Tick
nextTick = cacheTick

-- Internal helpers

negativeLimitError :: HasCallStack => String -> Weight -> a
negativeLimitError fn lim =
  error $ "Data.Cache.WeightedLRU." ++ fn ++ ": negative limit " ++ show lim
{-# NOINLINE negativeLimitError #-}

negativeWeightError :: HasCallStack => String -> Weight -> a
negativeWeightError fn w =
  error $ "Data.Cache.WeightedLRU." ++ fn ++ ": negative weight " ++ show w
{-# NOINLINE negativeWeightError #-}

renumberFrom :: Ord k => Tick -> OrdPSQ k Tick (Entry v) -> OrdPSQ k Tick (Entry v)
renumberFrom !base q =
  OrdPSQ.fromList $ zipWith (\(k, _, e) tk -> (k, tk, e)) (entriesByTick compare q) [base ..]

renumberQueue :: Ord k => OrdPSQ k Tick (Entry v) -> (Tick, OrdPSQ k Tick (Entry v))
renumberQueue q =
  let !q' = renumberFrom 0 q
      !nextT = fromIntegral (OrdPSQ.size q')
  in (nextT, q')
{-# NOINLINE renumberQueue #-}

nextTickAndQueue :: Ord k => Tick -> OrdPSQ k Tick (Entry v) -> (Tick, OrdPSQ k Tick (Entry v))
nextTickAndQueue !tk !q
  | tk < maxBound = (tk, q)
  | otherwise     = renumberQueue q
{-# INLINE nextTickAndQueue #-}

evictDrop
  :: Ord k
  => Bool
  -> Weight
  -> Weight
  -> OrdPSQ k Tick (Entry v)
  -> (Weight, OrdPSQ k Tick (Entry v))
evictDrop !keepOne !target = go
  where
    go !tot !q
      | tot <= target = (tot, q)
      | keepOne, OrdPSQ.size q <= 1 = (tot, q)
      | otherwise = case OrdPSQ.minView q of
          Nothing                     -> (tot, q)
          Just (_, _, Entry ew _, q') -> go (tot - ew) q'
{-# INLINABLE evictDrop #-}

evictCollect
  :: Ord k
  => Bool
  -> Weight
  -> Weight
  -> OrdPSQ k Tick (Entry v)
  -> ([(k, Weight, v)], Weight, OrdPSQ k Tick (Entry v))
evictCollect !keepOne !target = go []
  where
    go acc !tot !q
      | tot <= target = done acc tot q
      | keepOne, OrdPSQ.size q <= 1 = done acc tot q
      | otherwise = case OrdPSQ.minView q of
          Nothing -> done acc tot q
          Just (ek, _, Entry ew ev, q') ->
            go ((ek, ew, ev) : acc) (tot - ew) q'
    done acc !tot !q =
      let !ev = reverse acc
      in (ev, tot, q)
{-# INLINABLE evictCollect #-}

entriesByTick :: (Tick -> Tick -> Ordering) -> OrdPSQ k Tick (Entry v) -> [(k, Tick, Entry v)]
entriesByTick cmp = List.sortBy (\(_, p1, _) (_, p2, _) -> cmp p1 p2) . OrdPSQ.toList
{-# INLINE entriesByTick #-}

toListOldestFirst :: OrdPSQ k Tick (Entry v) -> [(k, Weight, v)]
toListOldestFirst q =
  [ (k, w, v)
  | (k, _, Entry w v) <- entriesByTick compare q
  ]
