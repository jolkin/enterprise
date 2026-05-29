predicate fzn_stc(var float:e1, var float:e2, float:lb, float:ub) =
    (e2 - e1) <= ub /\ (e2 - e1) >= lb;
