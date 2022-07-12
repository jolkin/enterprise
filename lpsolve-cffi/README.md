The cffi library for LPSolve, a MILP solver.


## Installation instructions in OSX

Download lpsolve 5.5 from http://lpsolve.sourceforge.net/5.5/

Compile:

1. Go to folder `lpsolve55`
2. Compile: `sh ccc.osx`
3. The libraries `liblpsolve55.dylib` and `liblpsolve55.a` get generated in folder bin

Copy header to somewhere that can be accessed directly by the compiler.

```
mkdir -p /opt/local/include/lpsolve
cp lp_lib.h /opt/local/include/lpsolve/
```

Copy library to standard library folders:

```
cp liblpsolve55.a liblpsolve55.dylib /usr/local/lib
```

Make sure to add `:lpsolve` to your features.

To check that it works do:

```
(load-mtk)
(mtk:load-system :num-opt)
(fiveam:run! :num-opt/solvers/lpsolve)
```
