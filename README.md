# weighted-lru-cache

[![CI](https://github.com/iustin/weighted-lru-cache/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/iustin/weighted-lru-cache/actions/workflows/ci.yml)

A small, pure Haskell LRU cache where each entry carries a caller-supplied
`Weight`, and least recently used entries are evicted until the total weight
fits within a configured limit.

A plain entry-count limit works well when entries have similar cost, but fails
when one entry can be orders of magnitude larger than another (for example,
decoded images by byte size, parsed files by file size, or search results by
row/item count). `weighted-lru-cache` bounds the sum of entry weights instead,
while keeping a small dependency footprint (`base`, `psqueues`, `deepseq`) and
no built-in concurrency policy.

## Examples

### Caching decoded images by byte size (`IORef` + `Refuse`)

Store the cache in an `IORef` updated with `atomicModifyIORef'`, and force each
decoded value before inserting so unevaluated thunks are never retained inside
the cache. Adding a fixed per-entry overhead (here `128` bytes) prevents
zero-byte payloads from growing the entry count without bound:

```haskell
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
```

### Caching variable-size search results (`KeepAlone`)

When a single query can legitimately return more items than the cache's total
budget (for example, an "all pictures" search in a photo library), `KeepAlone`
keeps that entry alone instead of refusing it and recomputing it on every
request, while normal searches share the remaining budget:

```haskell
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
```

## Key semantics

- **Oversized entries (`Oversized`):** chosen once at `empty` / `fromList` so
  `insert` and `setLimit` always agree:
  - `Refuse`: entries heavier than `limit` are not stored; if the key was
    already present, its old entry is removed so stale values never survive a
    refused update. Invariant: `total c <= limit c`.
  - `KeepAlone`: an entry heavier than `limit` evicts everything else and is
    stored alone. Invariant: `total c <= limit c || size c == 1`.
- **Zero weights:** allowed, and never cause eviction on their own (except when
  inserted next to a single oversized entry under `KeepAlone`). For workloads
  that can produce empty payloads, pass `max 1 w` or `entryOverhead + w` (which
  caps entry count at `limit / entryOverhead`).
- **Negative weights or limits:** raise `error` with `HasCallStack`. Callers
  that want a total interface can clamp with `max 0 w` or `max 1 w`.
- **Strictness & concurrency:** structure and weights are strict; values are
  stored lazily. For shared mutable state, prefer `IORef` with
  `atomicModifyIORef'` (or sharded `MVar`s) over `TVar` under high concurrent
  read + variable-weight eviction workloads, since every `lookup` hit updates
  recency order.

## Building, testing, and benchmarking

```sh
cabal build all --enable-tests --enable-benchmarks
cabal test all --enable-tests --test-show-details=direct
cabal haddock all
cabal bench weighted-lru-cache-bench
```

To run the optional comparison benchmark against `lrucache` and `lrucaching`:

```sh
cabal bench weighted-lru-cache-compare -f compare-benchmarks
```

Sample measurements on `aarch64-linux` (GHC 9.10.3, `-O1`, `Int` keys, unit weights):

| Entries | Operation | `weighted-lru-cache` (`OrdPSQ`) | `lrucache` (`Data.Map`) | `lrucaching` (`HashPSQ`) |
| --- | --- | ---: | ---: | ---: |
| 10 | `lookup/hit` | 212 ns | 197 ns | 88 ns |
| 10 | `insert/evict-1` | 161 ns | 248 ns | 80 ns |
| 1,000 | `lookup/hit` | 470 ns | 479 ns | 151 ns |
| 1,000 | `insert/evict-1` | 542 ns | 663 ns | 174 ns |
| 100,000 | `lookup/hit` | 790 ns | 774 ns | 226 ns |
| 100,000 | `insert/evict-1` | 1.00 µs | 956 ns | 246 ns |

`weighted-lru-cache` uses `OrdPSQ` (requiring only `Ord k`) and tracks
`lrucache` closely; `lrucaching` is faster on `Hashable` keys such as `Int`
because `HashPSQ` hashes keys into an `IntMap` radix tree.

## Releasing

1. Update `version:` and the `source-repository this` tag in
   `weighted-lru-cache.cabal`, and rename the `## Unreleased changes` section
   in `CHANGES.md` to `## Version X.Y.Z.W`. Commit these changes.
2. Run `make release-tag`. It runs `make check-release` (verifying that the
   version, tag, and changelog agree, no `Unreleased` section remains, and
   `cabal check` passes), then creates the signed tag `vX.Y.Z.W`. You can run
   `make hackage-dist` first to inspect the exact source and documentation
   tarballs the workflow uploads.
3. Push the tag. The release workflow runs `make check-tag`, builds and uploads
   a Hackage candidate, and opens a draft GitHub release using the matching
   `CHANGES.md` section (`make release-notes`) as its notes.
4. Review and publish the Hackage candidate, then publish the GitHub draft.

## License

BSD-3-Clause. See [LICENSE](LICENSE).
