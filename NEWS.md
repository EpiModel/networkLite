## networkLite 1.2.0

- Added self-loop (`loops = TRUE`) support.
- Added `is.networkLite()` to test whether an object inherits from `networkLite`.
- Added `has.edges()`, `is.adjacent()`, `add.edge()`, and `get.neighborhood()` methods for `networkLite` objects.
- `as.networkLite()` can now convert objects through `as.network()` when no more specific method is available.
- `to_network_networkLite()` now preserves the class vector of the input, removing its first `networkLite` entry.
- Added compatibility fallbacks for `$oel`, `$iel`, and `[` on `networkLite` objects for code that uses `network` internals or indexing. These are temporary and will likely be removed in a future release.
- Fixes to `as_tibble.networkLite()`'s handling of `"na"` edge attribute.

## networkLite 1.1.0

- Added `permute.vertexIDs()` and `get.inducedSubgraph()` methods for `networkLite` objects.
- `as_tibble.networkLite()` now accepts `unit = "edges"` or `unit = "vertices"` and always sets the `bipartite` attribute, matching `as_tibble.network()`.
- `delete.vertex.attribute()`, `delete.edge.attribute()`, and `delete.network.attribute()` can now delete multiple named attributes in one call.
- Improved the speed of `get.vertex.attribute()` and `get.edge.attribute()` for `networkLite` objects.
- In-place modification now uses `statnet.common::modify_in_place()`.
- Registered the adjacency, incidence, and edge-list matrix conversion methods as S3 methods.

## networkLite 1.0.5

- Updates storage of network attributes to a more preferable and stable location. 

## networkLite 1.0.1

- Minor updates to address CRAN new package review.

## networkLite 1.0.0

- Initial submission to CRAN.
