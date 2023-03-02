# Rubato

## v0.5.3 - March 09, 2022

### Changed

+ Update CI testing, basing it on CLCI's `v2-stable` branch.

## v0.5.2 - November 26, 2021

### Added

+ Test the Dynamic Rubato version of the TN solver.

### Changed

+ Use CLPM API version to 0.4.
+ Update CLPM dependencies.
+ Clarify documentation on certain test scenarios for the public API.

## v0.5.1 - June 11, 2021

### Changed

+ Update CLPM dependencies.
+ Fix style warnings.

## v0.5.0 - June 10, 2021

### Added

+ Update STNU subsolver to handle SRNCs.
+ Implement variable enumerator "subsolver".
+ Update mapping structure to record SRNC disjunctive resolutions being
  mapped into discrete variables.
+ **Implement Dynamic Rubato (hierarchical version).**
+ Write tests for the above.

### Changed

+ Update internal interfaces for hierarchical implementation.
+ Elaborate documentation on tests.

## v0.4.0 - March 11, 2021

### Added

+ Create new folder organization for source, tests, and documentation.
+ Write extensive documentation for source and tests.
+ Write tests for key internal subroutines and solvers.
+ Redesign public interface, and allow for different implementations to
  satisfy it.
+ **Implement hierarchical version of Static Rubato.** (This is in
  preparation for implementing Dynamic Rubato.)
+ Design new internal data structures; implemented in utilities/.
+ Separate out "solving" or "generating" logic from the main Rubato
  functions; implemented in solvers/.

### Changed

+ File previous implementation of Static Rubato under monolithic-old/.
+ Refactor some previous helper functions into utilities/.
+ Update third-party dependencies in CLPM lockfile.

## v0.3.0 - January 01, 2021

### Changed

+ Rename consistency checker class from `rubato-solver` to
  `cc-pstn-static-policy-checker`.
+ Document how that checker interacts with other systems.
+ Use v0.2.2 of abstract-data-types.
+ Rename and reorganize test suites.
+ Explicitly import symbols in packages.
+ Adjust line lengths.

## v0.2.0 - December 18, 2020

### Added

+ Manage dependencies via CLPM.

### Changed

+ Update CI process to mirror other projects' usage of standard CI job
  template. Remove previous CI scripts and config file.
+ Fix shadowing symbol bug due to updated dependency.
+ Fix linting in old benchmark code.
