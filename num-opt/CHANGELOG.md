## Unreleased

## v0.4.0 - May 16, 2022

- Minimum version of `cplex-cffi` system increased.
- Direct dependency on `mtk-utils` removed. Replaced with `float-features`.
- Added `solver-available-p` function.

## v0.3.1 - January 2, 2021

### Added

+ Export `ecdf` function from this package instead of Rubato.
+ Include `mtk-ci.conf` file with systems and features specified, so
  that all tests will run on the CI.

## v0.3.0 - June 16, 2020

### Added

+ CLPM support
+ CI jobs for testing on SBCL and CCL
+ Linting
