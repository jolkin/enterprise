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

## Building Executable as Flatzinc Solver

Build the executable and compile the list of packages included in the executable using the following commands:
```
(asdf:make "opsat-v3")
(asdf:operate 'opsat-v3-asdf::install-op "opsat-v3")
(asdf:operate 'asdf-release-ops:dynamic-program-system-list-op "opsat-v3-bins/fzn-opsat")
(asdf:output-files 'asdf-release-ops:dynamic-program-system-list-op "upsat-v3-bins/fzn-opsat")
```

The final product can be found in the `_install/` folder. The actual executable `fzn-opsat` is under `_install/bin` and all the other supported files are under `_install/share/`. The `_install/share/minizinc/solvers/opsat.msc` file configures opsat as a Flatzinc solver.

If there is error building the executable, try doing the following:
`rm -rf ~/mtk/docker-mounts/.cache/clpm/bundle/fasl-cache/`

To try running fzn-opsat as minizinc solver for an example aust.mzn file:
`MZN_SOLVER_PATH=_install/share/minizinc/solvers minizinc --solver edu.mit.csail.mers.opsat aust.mzn -a`
`MZN_SOLVER_PATH=_install/share/minizinc/solvers minizinc --solver edu.mit.csail.mers.opsat -I _install/share/opsat/mznlib/mers/ mzn/tpns/relaxable_tpn.mzn`

Note that the executable is built in Ubuntu 20.04, and has been tested to only work on Ubuntu 20.04 (and does not work on Ubuntu 18.04).

## Versioning ##

The opsat-v3 project uses v2 of
the [semantic versioning](http://semver.org/spec/v2.0.0.html) scheme.
