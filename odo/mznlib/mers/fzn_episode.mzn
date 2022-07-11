predicate fzn_episode(var float: start, var float: end, float: lb, float: ub) =
    (end - start) >= lb /\ (end - start) <= ub;
