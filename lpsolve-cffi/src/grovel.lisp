(in-package :lpsolve-cffi)

(include "lpsolve/lp_lib.h")

(constantenum solution-status
              ((:out-of-memory "NOMEMORY"))
              ((:optimal "OPTIMAL"))
              ((:sub-optimal "SUBOPTIMAL"))
              ((:infeasible "INFEASIBLE"))
              ((:unbounded "UNBOUNDED"))
              ((:degenerate "DEGENERATE"))
              ((:numfailure "NUMFAILURE"))
              ((:user-abort "USERABORT"))
              ((:timeout "TIMEOUT"))
              ((:presolved "PRESOLVED"))
              ((:procfail "PROCFAIL"))
              ((:procbreak "PROCBREAK"))
              ((:feasfound "FEASFOUND"))
              ((:nofeasfound "NOFEASFOUND")))
