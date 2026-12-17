-- |
-- Module      : Data.Cache.WeightedLRU
-- Copyright   : (c) 2026 Iustin Pop
-- License     : BSD-3-Clause
-- Maintainer  : Iustin Pop <iustin@k1024.org>
--
-- A pure LRU cache bounded by the sum of caller-supplied entry weights.
--
-- Each entry carries a non-negative 'Weight' given at insertion time. When an
-- insert or 'setLimit' pushes the total weight above the cache's 'limit', the
-- least recently used entries are evicted oldest first until the cache
-- satisfies its invariant:
--
-- * Under 'Refuse', @'total' c <= 'limit' c@ always holds.
-- * Under 'KeepAlone', @'total' c <= 'limit' c || 'size' c == 1@ always holds.
--
-- === Zero weights and memory bounds
--
-- Zero-weight entries are allowed and never trigger eviction on their own
-- (except when inserted next to a single oversized entry under 'KeepAlone').
-- In workloads where payloads can be empty (0-byte files, 0-hit searches),
-- passing raw payload sizes allows zero-weight entries to accumulate without
-- bound. Guard weights with @max 1 w@, or better, include per-entry overhead
-- directly (@entryOverhead + payloadCost@, e.g. @128 + BS.length bs@ or
-- @10 + Map.size res@), which automatically bounds the entry count to at most
-- @'limit' c \`div\` entryOverhead@ in the same budget.
--
-- === Strictness, complexity, and concurrency
--
-- * Structure and weights are strict; values are stored lazily. Store the cache
--   in an @IORef@ with @atomicModifyIORef'@ (WHNF is enough because the
--   structure is spine-strict) and force each value before inserting so thunks
--   are not retained inside the cache.
-- * Amortized @O(log n)@ insert bounds assume single-threaded (ephemeral) use;
--   reusing the same pre-eviction cache value persistently can incur single-call
--   @O(n log n)@ eviction repeatedly.
-- * Because 'lookup' updates recency order on every hit, storing a cache with
--   large variable-weight evictions in a @TVar@ can cause STM retry starvation
--   under heavy concurrent reads; prefer @IORef@ with @atomicModifyIORef'@ or
--   sharded @MVar@s for such workloads.
-- * Keys must have a lawful total 'Prelude.Ord' instance (as with @Data.Map@ and
--   @Data.OrdPSQ@); unlawful keys such as @NaN :: Double@ can corrupt tree
--   routing and 'total'.
--
-- This module is designed to be imported qualified:
--
-- @
-- import qualified Data.Cache.WeightedLRU as LRU
-- @
module Data.Cache.WeightedLRU
  ( -- * Types
    WeightedLRU
  , Weight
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
  ) where

import Data.Cache.WeightedLRU.Internal
  ( Inserted (..)
  , Oversized (..)
  , Weight
  , WeightedLRU
  , clear
  , delete
  , deleteView
  , empty
  , fromList
  , insert
  , insertView
  , limit
  , lookup
  , member
  , null
  , oversized
  , peek
  , pop
  , setLimit
  , setLimitView
  , size
  , toList
  , total
  )
import Prelude ()
