% Example from
% Resolving Uncontrollable Conditional Temporal Problems
% using Continuous Relaxations
% Peng Yu and Cheng Fang and Brian Williams
% http://people.csail.mit.edu/yupeng/public_files/documents/icaps14.pdf

% Overall deadline and some requirement constraints are relaxable.

include "stc.mzn";
include "relaxation.mzn";
include "uncontrollable_var.mzn";
include "contingent.mzn";
include "controllability.mzn";

var 0..1: store;
var 0..1: lunch;

float: MAX_TIME = 100000.0;

var 0.0..100000.0: start;
var 0.0..100000.0: end :: uncontrollable_var;

var 0.0..100000.0: A_S :: uncontrollable_var;
var 0.0..100000.0: A_E;
var 0.0..100000.0: B_S :: uncontrollable_var;
var 0.0..100000.0: B_E;
var 0.0..100000.0: X_S :: uncontrollable_var;
var 0.0..100000.0: X_E;
var 0.0..100000.0: Y_S :: uncontrollable_var;
var 0.0..100000.0: Y_E;

var 0..100000: objective;

% C1
constraint (store = 0) -> stc(A_S, A_E, 50.0, 60.0) :: lb_relaxable(true) :: lb_linear_cost(3.0) :: ub_relaxable(true) :: ub_linear_cost(3.0) :: "C1";
% C2
constraint (store = 1) -> stc(B_S, B_E, 45.0, 60.0) :: lb_relaxable(true) :: lb_linear_cost(3.0) :: ub_relaxable(true) :: ub_linear_cost(3.0) :: "C2";
% C3
constraint (lunch = 0) -> stc(X_S, X_E, 60.0, MAX_TIME) :: lb_relaxable(true) :: lb_linear_cost(2.0) :: ub_relaxable(true) :: ub_linear_cost(2.0) :: "C3";
% C4
constraint (lunch = 1) -> stc(Y_S, Y_E, 65.0, MAX_TIME) :: lb_relaxable(true) :: lb_linear_cost(2.0) :: ub_relaxable(true) :: ub_linear_cost(2.0) :: "C4";
% C5
constraint (store = 0) -> stc(start, A_S, 45.0, 65.0) :: contingent;
% C6
constraint (store = 1) -> stc(start, B_S, 30.0, 50.0) :: contingent;
% C7
constraint (lunch = 0) -> stc(X_E, end, 28.0, 35.0) :: contingent;
% C8
constraint (lunch = 1) -> stc(Y_E, end, 30.0, 32.0) :: contingent;
% C9
constraint (store = 0 /\ lunch = 0) -> stc(A_E, X_S, 51.0, 54.0) :: contingent;
% C10
constraint (store = 1 /\ lunch = 0) -> stc(B_E, X_S, 22.0, 24.0) :: contingent;
% C11
constraint (store = 0 /\ lunch = 1) -> stc(A_E, Y_S, 42.0, 45.0) :: contingent;
% C12
constraint (store = 1 /\ lunch = 1) -> stc(B_E, Y_S, 21.0, 25.0) :: contingent;
% C13
constraint (lunch = 0) -> stc(start, X_S, 105.0, 120.0);
% C14
constraint (lunch = 1) -> stc(start, Y_S, 90.0, 105.0);
% C15
constraint stc(start, end, 0.0, 180.0) :: ub_relaxable(true) :: ub_linear_cost(1.0) :: "C15";

% store_A(100), store_B(200), lunch_X(200), lunch_Y(100)

constraint objective = 100 * (1 - store) + 200 * store + 200 * (1 - lunch) + 100 * lunch;

solve :: stnu_dynamic_controllability
      maximize objective;
