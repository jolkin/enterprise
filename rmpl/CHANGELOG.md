# RMPL changelog #

## Unreleased

## v0.0.8 - May 04, 2022

### Changed

+ Various bugs when `load`ing RMPL files by providing a string to `load-rmpl`
  or having comments at the end of the file.
+ (Re)implement `rmpl/lang:choose-one`.
+ Add both goal and value episodes to state plans.

## v0.0.7 - November 08, 2021

### Added

+ Support to specify initial state in CLI.

## v0.0.6 - June 07, 2021

### Added

+ Export &key &optional &rest from CL package to properly build lambda lists
+ First cut at support for temporal constraints dependent on arguments
+ First cut at support for uncontrollable durations for primitive control
  programs
+ First cut at support for multiple RMPL environments, isolated from each other
  via package name mangling.

### Changed

+ Do not warn about unused arguments in primitive control programs

## v0.0.5 - April 14, 2021

Switch to released version of mtk-asdf.

## v0.0.4 - March 29, 2021

Prep for releasing via autonomy for everyone.
