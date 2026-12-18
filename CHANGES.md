## Version 0.1.0.0

*released Fri, 18 Dec 2026*

Initial release of `weighted-lru-cache` (`0.1.0.0`):

* Pure, weight-bounded LRU cache in `Data.Cache.WeightedLRU` backed by
  `OrdPSQ` (`psqueues`), with strict structure and unpacked weights
  and lazy values.
* Configurable `Oversized` policy (`Refuse` or `KeepAlone`), chosen at
  construction so `insert` and `setLimit` always agree.
* Full view and non-view API (`empty`, `fromList`, `limit`,
  `oversized`, `total`, `size`, `null`, `lookup`, `peek`, `member`,
  `insert`, `insertView`, `delete`, `deleteView`, `pop`, `clear`,
  `setLimit`, `setLimitView`, `toList`) with `Eq`, `Show`, `Functor`,
  and `NFData` instances.
* Overflow-free eviction arithmetic, `HasCallStack` errors on negative
  weights/limits, and automatic `Int64` tick counter renumbering.
* Model-based QuickCheck test suite, `tasty-bench` benchmarks (with an
  optional `compare-benchmarks` flag comparing against `lrucache` and
  `lrucaching`), and compiled README examples.

For the rationale for this package, please see the README.md file.
