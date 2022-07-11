## v0.2.2 - January 1, 2021

### Changed

- Fix ASDF compilation errors due to style warnings from bad slot types.
- Fix other style warnings about unused parameters.
- Clean up some spacing issues (tabs, no spaces between lambda list parameters).
- Update dependencies' versions in clpmfile.lock.

## v0.2.1 - December 11, 2020

### Changed

- Fix certain slots' types to avoid ASDF errors on compilation.

## v0.2.0 - June 9, 2020

### Added

- CLPM support.
- CI jobs for testing on SBCL.

### Removed

- log4cl support (MIT TLO doesn't like Apache licensed software).
- mtk-utils dependency (was used for tests, but all tests are now written with
  fiveam).

### Changed

- Linting.
- Tests split into separate system and integrated with asdf:test-system.
- All (loaded) tests changed to use fiveam (was a weird mix if mtk-utils and
  fiveam previously).
