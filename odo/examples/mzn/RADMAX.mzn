%------------------------------------------------------------------------------%
% RADMAX.mzn
% Author: Jingkai Chen
% Dec 23, 2016
%------------------------------------------------------------------------------%

%include "subcircuit.mzn";
predicate subcircuit(array[int] of var int: xs);

%*****************SPECIFICATIONS*********************%
%% Total Number Settings
% a set of vertices
int: n;
set of int: N = 1..n;
% a set of flows
int: m;
set of int: M = 1..m;
% a set of configurations
set of int: H = 1..3;

%% Flow Requirements
% minimum required thought under different configurations
array[M,H] of float: bw;
% maximum allowable loss
array[M] of float: Lf;
% maximum allowable delay
array[M] of float: Df;
% starts and ends of flows
array[M] of N: source;
array[M] of N: sink;

%% Network Situations
% maximum bandwidth
array[N,N] of float: BWe;
% expected loss under different configurations
array[H,N,N] of float: Le;
% expected delay under different configurations
array[H,N,N] of float: De;

%% Maximum Numbers for Decision Vars Bound
% maximum loss
float: M_l;
% maximum delay
float: M_d;
% maximum hops
int: M_h;
%****************************************************%



%*********************VARIABLES**********************%
%% Decision Variables
% flow successor model 
array[N,M] of var N: successor;
% flow cumulative loss
array[N,M] of var 0.0..M_l: loss;
% flow cumulative delay
array[N,M] of var 0.0..M_d: delay;
% flow cumulative hops
array[N,M] of var 0..M_h: hop;
array[M] of var 0..M_h: Hop;
% flow configurations
array[M] of var H: z;
%****************************************************%



%********************Utinilities*********************%
%% Flow Reward
% configuration reward
array[H] of int: Rc;
% hops reward
array[1..M_h] of int: Rh;

%% Objective Function
var int: obj = sum(k in M) (Rc[z[k]]+Rh[hop[sink[k],k]]);
%****************************************************%



%*******************CONSTRAINTS**********************%
%% Routing Cons
% establish dummy loop
constraint
    forall(k in M)(
        successor[sink[k],k] = source[k]
    );
% subcircuit
constraint
  forall(k in M)( 
      subcircuit(i in N) (successor[i,k])
  );

%% Flow Requirements Constraints
% bandwidth constraint
constraint
    forall(i in N, j in N)(
        sum(k in M) (if successor[i,k] == j /\ sink[k] != i then bw[k,z[k]] else 0 endif) <= BWe[i,j]
    );
% loss constraint
constraint
    forall(k in M)(
        (loss[source[k],k] == 0)
    );
constraint
     forall(k in M, i in N)(
         loss[i,k] >= 0
         /\ loss[i,k] <= Lf[k]
     );
constraint
    forall(k in M, i in N)(
        if i != successor[i,k] /\ i != sink[k] then loss[successor[i,k],k] = loss[i,k] + Le[z[k],i,successor[i,k]] else true endif
    );
% delay constraint
constraint
    forall(k in M)(
        (delay[source[k],k] == 0)
    );
constraint
    forall(k in M, i in N)(
        if i != successor[i,k] /\ i != sink[k] then delay[successor[i,k],k] = delay[i,k] + De[z[k],i,successor[i,k]] else true endif
    );
 constraint
     forall(k in M)(
         delay[sink[k],k] <= Df[k]
     );
% hops constraint
constraint
    forall(k in M)(
        (hop[source[k],k] == 0)
    );
constraint
    forall(k in M, i in N)(
        if i != successor[i,k] /\ i != sink[k] then hop[successor[i,k],k] = hop[i,k] + 1 else true endif
    );
%****************************************************%



%***********************SOLVE************************%     
%% Solve Satisfy;
solve maximize obj;
%% Print
output[ show(successor) ++ " " ++ show(obj) ++ " " ++ show(z)] 
%****************************************************%
