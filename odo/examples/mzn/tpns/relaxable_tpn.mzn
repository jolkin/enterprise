% Example from
% Continuously Relaxing Over-constrained Conditional Temporal Problems
% through Generalized Conflict Learning and Resolution
% Peng Yu and Brian Williams
% http://people.csail.mit.edu/yupeng/public_files/documents/ijcai13.pdf

include "stc.mzn";
include "relaxable_w_linear_cost.mzn";
include "controllability.mzn";

% NOTE: Comment out lunch_Z and change reward of lunch_Y to 120 so solver can find the best relaxed solution quickly.

var 0..1: store;
var 0..1: lunch_X;
var 0..1: lunch_Y;
% var 0..1: lunch_Z;

float: MAX_TIME = 100000.0;

var 0.0..100000.0: start;
var 0.0..100000.0: end;

var 0.0..100000.0: A_S;
var 0.0..100000.0: A_E;
var 0.0..100000.0: B_S;
var 0.0..100000.0: B_E;
var 0.0..100000.0: X_S;
var 0.0..100000.0: X_E;
var 0.0..100000.0: Y_S;
var 0.0..100000.0: Y_E;
% var 0.0..100000.0: Z_S;
% var 0.0..100000.0: Z_E;

var 0..100000: objective;

% C1
constraint (store = 0) -> stc(A_S, A_E, 40.0, MAX_TIME);
% C2
constraint (store = 1) -> stc(B_S, B_E, 35.0, MAX_TIME);
% C3
constraint (lunch_X = 1) -> stc(X_S, X_E, 50.0, MAX_TIME);
% C4
constraint (lunch_Y = 1) -> stc(Y_S, Y_E, 75.0, MAX_TIME);
% C5
% constraint (lunch_Z = 1) -> stc(Z_S, Z_E, 100.0, MAX_TIME);
% C6
constraint (store = 0) -> stc(start, A_S, 35.0, 50.0);
% C7
constraint (store = 1) -> stc(start, B_S, 35.0, 40.0);
% C8
constraint (lunch_X = 1) -> stc(X_E, end, 45.0, 50.0);
% C9
constraint (lunch_Y = 1) -> stc(Y_E, end, 40.0, 50.0);
% C10
% constraint (lunch_Z = 1) -> stc(Z_E, end, 50.0, 60.0);
% C11
constraint (store = 0 /\ lunch_X = 1) -> stc(A_E, X_S, 30.0, 40.0);
% C12
constraint (store = 0 /\ lunch_Y = 1) -> stc(A_E, Y_S, 25.0, 30.0);
% C13
% constraint (store = 0 /\ lunch_Z = 1) -> stc(A_E, Z_S, 20.0, 25.0);
% C14
constraint (store = 1 /\ lunch_X = 1) -> stc(B_E, X_S, 35.0, 40.0);
% C15
constraint (store = 1 /\ lunch_Y = 1) -> stc(B_E, Y_S, 25.0, 40.0);
% C16
% constraint (store = 1 /\ lunch_Z = 1) -> stc(B_E, Z_S, 30.0, 35.0);
% C17
constraint stc(start, end, 0.0, 180.0) :: relaxable_w_linear_cost(false, 0.0, true, 1.0) :: "C17";

% store_A(40), store_B(100), lunch_X(70), lunch_Y(120), lunch_Z(30)
% Only select one lunch
% constraint lunch_X + lunch_Y + lunch_Z = 1;
constraint lunch_X + lunch_Y = 1;

% constraint objective = 70 * lunch_X + 120 * lunch_Y + 30 * lunch_Z + 40 * (1 - store) + 100 * store;
constraint objective = 70 * lunch_X + 120 * lunch_Y + 40 * (1 - store) + 100 * store;

solve :: stn_consistency
      maximize objective;
