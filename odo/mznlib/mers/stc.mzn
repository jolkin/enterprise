include "fzn_stc.mzn";

predicate stc(var float:e1, var float:e2) =
    stc(e1, e2, 0, infinity);
predicate stc(var float:e1, var float:e2, float:lb) =
    stc(e1, e2, lb, infinity);
predicate stc(var float:e1, var float:e2, float:lb, float:ub) =
    fzn_stc(e1, e2, lb, ub);
