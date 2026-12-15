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
-- Structure and weights are strict; values are stored lazily. If you cache
-- computations in an @IORef@ or @TVar@, force each value before inserting so
-- thunks are not retained inside the cache.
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
