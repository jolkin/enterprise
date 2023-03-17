% Example from
% Rubato's testcase

include "uncontrollable_var.mzn";
include "contingent.mzn";
include "controllability.mzn";
include "ptc.mzn";
include "stc.mzn";
include "risk_bound.mzn";
include "chance_constraint.mzn";
include "normal_dist.mzn";

var 0..1: choice;
var 0.0..1.0: risk :: temporal_risk_bound;

% chance constraint
constraint chance_constraint(risk, 0.05);

float: MAX_TIME = 100000.0;

var 0.0..100000.0: e1;
var 0.0..100000.0: e2 :: uncontrollable_var;
var 0.0..100000.0: e3;

var 0.0..MAX_TIME: dur1 :: uncontrollable_var :: normal_dist(50, 5);
var 0.0..MAX_TIME: dur2 :: uncontrollable_var :: normal_dist(50, 10);

% C1
constraint stc(e2, e3, 0.0, MAX_TIME);
% C2
constraint stc(e1, e3, 0.0, 60.0);
% C3
constraint (choice = 0) -> ptc(e1, e2, dur1) :: contingent;
% C4
constraint (choice = 1) -> ptc(e1, e2, dur2) :: contingent;

solve :: pstn_cc_strong_controllability
      satisfy;
