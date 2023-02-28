include "fzn_chance_constraint.mzn";

predicate chance_constraint(var float:risk_bound, float:ub) =
    fzn_chance_constraint(risk_bound, ub);