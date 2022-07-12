# OPSAT-V3 - Lisp Constraint and Reasoning System #

[![build status](https://git.mers.csail.mit.edu/mars-toolkit/opsat-v3/badges/master/build.svg)](https://git.mers.csail.mit.edu/mars-toolkit/opsat-v3/commits/master) [![coverage report](https://git.mers.csail.mit.edu/mars-toolkit/opsat-v3/badges/master/coverage.svg)](https://git.mers.csail.mit.edu/mars-toolkit/opsat-v3/commits/master)

## Owners ##
* Eric Timmons (etimmons@mit.edu)

## Description ##

OPSAT-V3 is the core of the MERS Constraint Satisfaction Problem (CSP)
solver. It contains search algorithms, constraint propagators,
etc. for solving CSPs.

## Documentation ##

The documentation is located at
https://mars-toolkit.mers.csail.mit.edu/opsat-v3/

It can be built on your machine using the following commands:

``` common-lisp
(ql:quickload :opsat-v3)
(ql:quickload :opsat-v3+mgl-pax)
(opsat-v3/doc-gen:update-html)
```

## Versioning ##

The opsat-v3 project uses v2 of
the [semantic versioning](http://semver.org/spec/v2.0.0.html) scheme.
