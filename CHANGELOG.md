# Changelog

## [2.0.0](https://github.com/tkrs/mess/compare/v1.0.2...v2.0.0) (2026-11-28)


### ⚠ BREAKING CHANGES

* Scala 3 sum types are now encoded as {"Name": ...} instead of {"0": ...}; integral decoders reject out-of-range and non-whole values instead of truncating; MMap.++ now prefers the right-hand side; MExtension requires size == value.length.

### Bug Fixes

* fix codec bugs uncovered by actually running property tests ([#539](https://github.com/tkrs/mess/issues/539)) ([3dc679d](https://github.com/tkrs/mess/commit/3dc679d941799fb161074ebf330ec1fb6f8d3435))

## [1.0.2](https://github.com/tkrs/mess/compare/v1.0.1...v1.0.2) (2025-06-15)


### Miscellaneous Chores

* release 1.0.2 ([#454](https://github.com/tkrs/mess/issues/454)) ([74c4dba](https://github.com/tkrs/mess/commit/74c4dba586d0ede40725d122bc3eee8cd4e06a6a))

## [1.0.1](https://github.com/tkrs/mess/compare/v1.0.0...v1.0.1) (2025-06-15)


### Miscellaneous Chores

* fix release configurations ([#451](https://github.com/tkrs/mess/issues/451)) ([751dd49](https://github.com/tkrs/mess/commit/751dd498139c574e1f3c0c153cdb063775fbadd5))

## [1.0.0](https://github.com/tkrs/mess/compare/v0.3.6...v1.0.0) (2025-04-28)


### ⚠ BREAKING CHANGES

* use given instead of implicit for scala 3 auto derivation

### Features

* use given instead of implicit for scala 3 auto derivation ([0205afd](https://github.com/tkrs/mess/commit/0205afd84036a0aa018bf5790fa4592ee4ed44a0))
