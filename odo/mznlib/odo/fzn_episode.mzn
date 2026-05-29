include "fzn_episode_imp.mzn";
include "fzn_episode_reif.mzn";

predicate odo_episode(var float: start, var float: end, float: lb, float: ub);
predicate fzn_episode(var float: start, var float: end, float: lb, float: ub) = odo_episode(start, end, lb, ub);
