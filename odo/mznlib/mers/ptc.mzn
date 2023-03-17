include "fzn_ptc.mzn";

predicate ptc(var float:e1, var float:e2, var float:dur) =
    fzn_ptc(e1, e2, dur);
