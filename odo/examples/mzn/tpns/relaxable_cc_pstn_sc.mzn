% Example relaxation for chance constraint

include "uncontrollable_var.mzn";
include "contingent.mzn";
include "controllability.mzn";
include "ptc.mzn";
include "stc.mzn";
include "risk_bound.mzn";
include "chance_constraint.mzn";
include "normal_dist.mzn";
include "relaxation.mzn";

var 0.0..1.0: risk :: temporal_risk_bound;
var 0.0..0.0: objective;

% chance constraint
constraint chance_constraint(risk, 0.05) :: relaxable(true) :: linear_cost(1.0) :: "CC";

float: MAX_TIME = 100000.0;

var 0.0..100000.0: e1;
var 0.0..100000.0: e2 :: uncontrollable_var;
var 0.0..100000.0: e3;

var 0.0..MAX_TIME: dur :: uncontrollable_var :: normal_dist(25, 5);

% C1
constraint stc(e2, e3, 40.0, 45.0) :: lb_relaxable(true) :: lb_linear_cost(100.0) :: ub_relaxable(true) :: ub_linear_cost(200.0) :: "C1";
% C2
constraint ptc(e1, e2, dur) :: contingent;

solve :: pstn_cc_strong_controllability
      maximize objective;
