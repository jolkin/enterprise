include "fzn_episode.mzn";

annotation activity(string: x);

predicate episode(var float: start, var float: end) = episode(start, end, 0, infinity);
predicate episode(var float: start, var float: end, float: lb) = episode(start, end, lb, infinity);
predicate episode(var float: start, var float: end, float: lb, float: ub) =
  assert(lb <= ub /\ lb >= 0,
         "Episode durations must be positive.",
         fzn_episode(start, end, lb, ub));
