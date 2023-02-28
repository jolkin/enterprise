predicate odo_chance_constraint(var float:risk_bound, float:ub);
predicate fzn_chance_constraint(var float:risk_bound, float:ub) = odo_chance_constraint(risk_bound, ub);