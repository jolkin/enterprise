include "fzn_stc_imp.mzn";
include "fzn_stc_reif.mzn";

predicate odo_stc(var float:e1, var float:e2, float:lb, float:ub);
predicate fzn_stc(var float:e1, var float:e2, float:lb, float:ub) = odo_stc(e1, e2, lb, ub);
