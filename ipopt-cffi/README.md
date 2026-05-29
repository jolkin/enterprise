# IPOPT CFFI Library #
[![build status](https://git.mers.csail.mit.edu/mars-toolkit/ipopt-cffi/badges/master/build.svg)](https://git.mers.csail.mit.edu/mars-toolkit/ipopt-cffi/commits/master)
[![coverage report](https://git.mers.csail.mit.edu/mars-toolkit/ipopt-cffi/badges/master/coverage.svg)](https://git.mers.csail.mit.edu/mars-toolkit/ipopt-cffi/commits/master)

This library is a CFFI wrapper around IPOPT (Interior Point
OPTimizer). A description of IPOPT can be found
[here](https://projects.coin-or.org/Ipopt). This library (much like
IPOPT) has a very simple interface.

## Examples ##

It's discouraged to use this package directly because of the verbosity
of writing all the necessary callback functions. Instead, use the
numeric-optimization package. If you insist on using this package
directly, look at the tests folder for some examples.

## Interface ##

The main interface functions are:

+ `MAKE-IPOPT-PROBLEM`
+ `SOLVE-IPOPT-PROBLEM`

See their doc strings for a description of their arguments.

### Callbacks ###
You need to provide a number of callbacks that provide IPOPT the
information that it needs.

A number of callbacks give information and expect information in the
form of arrays. For efficiency reasons, the arrays given by IPOPT are
currently not copied into Lisp's memory space (this may change in the
future if its found out to be less efficient). To access elements of
these `FOREIGN-ARRAY`s, use the (`SETF`'able) function `ARRAY-REF`.

#### Objective ####

```lisp
OBJECTIVE-FN (N X NEW-X?)
```
Must return `(values success? obj-val)`

+ `N` is the number of variables in the problem.

+ `X` is a `FOREIGN-ARRAY` that contains the current values of all the
variables.

+ `NEW-X?` is a boolean indicating if any callback has been called
with these values of the variables before.

+ `SUCCESS?` must be `NIL` if there was a problem calculating the
objective.

+ `OBJ-VAL` is the value of the objective function at `X`. Must be of
type `DOUBLE-FLOAT`.

#### Objective Gradient ####

```lisp
OBJECTIVE-GRADIENT-FN (N X NEW-X? GRADIENT)
```
Must return `SUCCESS?`.

+ `N` is the number of variables in the problem.

+ `X` is a `FOREIGN-ARRAY` that contains the current values of all the
variables.

+ `NEW-X?` is a boolean indicating if any callback has been called
with these values of the variables before.

+ `GRADIENT` is a `FOREIGN-ARRAY` where the gradient of the objective
function should be stored. Each element must be of type
`DOUBLE-FLOAT`. Do not expect any sensible initialization of values in
this array.

#### Constraint Function ####

```lisp
CONSTRAINT-FN (N X NEW-X? M CONSTRAINT)
```
Must return `SUCCESS?`.

+ `N` is the number of variables in the problem.

+ `X` is a `FOREIGN-ARRAY` that contains the current values of all the
variables.

+ `NEW-X?` is a boolean indicating if any callback has been called
with these values of the variables before.

+ `M` is the number of constraints in the problem.

+ `CONSTRAINT` is a `FOREIGN-ARRAY` where the values of each
constraint at X should be stored. Each element must be of type
`DOUBLE-FLOAT`. Do not expect any sensible initialization of values in
this array.

#### Constraint Jacobian Structure ####

```lisp
CONSTRAINT-JACOBIAN-STRUCTURE-FN (N M NUMBER-OF-ELEMENTS I-ROW J-COL)
```
Must return `SUCCESS?`.

This function provides the structure of the Jacobian matrix. The
combination of `I-ROW` and `J-COL` tell IPOPT which elements of the
`N`x`M` jacobian matrix are non-zero.

+ `N` is the number of variables in the problem.

+ `M` is the number of constraints in the problem.

+ `NUMBER-OF-ELEMENTS` is the number of non-zero elements in the
jacobian matrix. Both `I-ROW` and `J-COL` should contain this many
elements.

+ `I-ROW` is a `FOREIGN-ARRAY` where the row numbers of each nonzero
element of the jacobian should be stored. It is zero indexed. Each
element must be an integer. Do not expect any sensible initialization
of values in this array.

+ `J-COL` is a `FOREIGN-ARRAY` where the column numbers of each
nonzero element of the jacobian should be stored. It is zero
indexed. Each element must be an integer. Do not expect any sensible
initialization of values in this array.

#### Constraint Jacobian ####

```lisp
CONSTRAINT-JACOBIAN-FN (N X NEW-X? M NUMBER-OF-ELEMENTS VALUES)
```
Must return `SUCCESS?`.

+ `N` is the number of variables in the problem.

+ `X` is a `FOREIGN-ARRAY` that contains the current values of all the
variables.

+ `NEW-X?` is a boolean indicating if any callback has been called
with these values of the variables before.

+ `M` is the number of constraints in the problem.

+ `NUMBER-OF-ELEMENTS` is the number of non-zero elements in the
jacobian matrix. `VALUES` should contain this many elements.

+ `VALUES` is a `FOREIGN-ARRAY` where the values of the nonzero
elements of the jacobian at X should be stored. Elements must be
placed in an order consistent with the values given for `I-ROW` and
`J-COL`. Each element must be of type `DOUBLE-FLOAT`. Do not expect
any sensible initialization of values in this array.

## Installation ##

IPOPT needs to be installed on your operating system for this system
to work. When it does, the following line needs to be added to your
Lisp initialization file, so other Mars Toolkit systems, such as
`num-opt`, can use Ipopt.
```lisp
(push :ipopt *features*)
```

### Test the installation ###

If you have successfully installed IPOPT to interface with Lisp, then
you will be able to fire up a Lisp instance and run the following
commands without errors.

```lisp
(asdf:load-system "ipopt-cffi")
(asdf:test-system "ipopt-cffi")
```

### GNU/Linux ###

It should be straightforward to download and install IPOPT.
As of this writing, the people who have successfully done so are
Eric Timmons, Simon Fang, and David Wang.

### Windows ###

#### Install IPOPT ####

+ Download the DLL binaries for IPOPT, finding the latest version at the URL `http://www.coin-or.org/download/binary/Ipopt/`. At the time of this writing, we were using version 3.11.0.

+ Unzip the archive to the directory `C:\Program Files (x86)\Ipopt-3.11.0\`. Underneath this folder you should be able to navigate to `.\lib\Win32\ReleaseMKL\`. Check that the following three DLLs exist there.
  + `libiomp5md.dll`
  + `IpOptFSS.dll`
  + `IpOpt-vc10.dll`

+ Make sure the search path to these three DLLs is correct in the file `load-library.lisp` (i.e. check the version number)

#### Install Cygwin compilers ####

+ Install 32-bit Cygwin with the gcc-core and gcc-g++ programs. Make sure it is 32-bit, because it must match the architecture of Allegro CL, which only exists in 32-bit for Windows.

+ Add C:\cygwin\bin\ to your Windows path. (It can be the user variable or the system variable.)

+ In the directory `C:\cygwin\bin\`, find the file `cc` and rename it to `cc-ORIGINAL`. Make a copy of `gcc.exe` and call it `cc.exe`. When ASDF is loading the system, it will need to run `cc` to create `$MARS_TOOLKIT\ipopt-cffi\grovel.exe`. Cygwin's `cc` is a symlink to `gcc.exe`, but Windows cannot use it, hence this step. Test that Windows can find this executable by opening a Windows command prompt and running `cc`.

+ Copy the directory containing the COIN headers `C:\Program Files (x86)\Ipopt-3.11.0\include\coin\` into Cygwin's include directory `C:\cygwin\usr\include\`.

+ Finally, in your `clinit.cl` file, add the following line.
```lisp
  (push :cygwin *features*)
```
This makes sure the CFFI script can find the `cc` program provided by Cygwin. You can verify this by checking that the variable `cffi-grovel::*cc*` is set to "cc", when you load the package.


### OSX ###

#### Install IPOPT ####

ipopt can be insalled easily using [homebrew](http://brew.sh/), a unix-like package manager for OSX that is very popular and convenient.

Given that homebrew is installed, the instructions to install ipopt are the following:

```
brew install openblas
brew install scalapack --with-openblas --with-shared-libs --without-check
brew install mumps --with-openblas --without-mpi
brew install asl
brew install ipopt --with-openblas
```

Note that we are choosing to install __without mpi support__. I initially tried with mpi support and it didn't work properly.

Thast should be all needed to get the ipopt solver working on your mac. Note that the OSX libraries loaded by `load-library.lisp` are:

- libm.dylib
- libdl.dylib
- libopenblas.dylib (in /usr/local/opt/openblas/lib/)
- libmpiseq.dylib
- libpord.dylib
- libmumps_common.dylib
- libdumps.dylib

All these libraries should be in the standard OSX directory, `/usr/local/lib/` (except for libopenblas.dylib which was in `/usr/local/opt/openblas/lib/` in my computer). Homebrew should automatically put these libraries in the right folders during installation.

These are the library version numbers that homebrew installed in my computer and that worked fine (in case there's future errors):

- openblas (0.2.9-rc2)
- scalapack 2.0.2
- mumps 4.10.0
- asl 20140205
- ipopt stable 3.11.7

These instructions worked fine in two mac OSX computers running Mavericks 10.9.2 on May 27, 2014.
