## v1.10.0 - July 7, 2022

### Changed

- Separate out `temporal-networks/serialization` as a separate asdf package from `temporal-networks`, so that `temporal-networks` no longer depend on `s-xml` and `cl-dot`.

## v1.9.3 - April 18, 2022

Adds ability to model events with variable observation delay

### Added

- `:{min,max}-observation-delay` slots on `simple-contingent-temporal-constraint` to represent set-bounded variable observation delay

### Removed

- The `:observation-delay` slot on `simple-contingent-temporal-constraint`. I'm 99.99% sure no one else was using `:observation-delay`, so I feel confident in not gently deprecating it - CP.

## v1.9.2
Date: March 30, 2022

Same as v1.9.0, but with corrections for CI processes.

### Added

- Nothing

### Removed

- Nothing

## v1.9.0 - March 28, 2022

### Removed

- `mtk-utils` dependencies. Replaced `mtk-utils-infinity` with `float-features:double-float-{positive|negative}-infinity`
- Local mtk dependencies in lieu of CLPI dependencies

## v1.8.0 - July 21, 2020

### Added

- CLPM support
- CI jobs for testing on SBCL
