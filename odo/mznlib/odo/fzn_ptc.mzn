include "fzn_ptc_imp.mzn";
include "fzn_ptc_reif.mzn";

predicate odo_ptc(var float:e1, var float:e2, var float:dur);
predicate fzn_ptc(var float:e1, var float:e2, var float:dur) = odo_ptc(e1, e2, dur);
