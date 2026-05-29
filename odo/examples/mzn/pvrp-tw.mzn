
% Example following Phil Kilby's visit to the group

include "risk_bound.mzn";


%%%%%%%%%%%%%%%%%%%
%% Base Settings %%
%%%%%%%%%%%%%%%%%%%

%- Customers (0 is the home depot)
int: n;
set of int: N = 1..n;
set of int: N0 = 0..n;

%- Commodities
int cm;
set of int: Cm = 1..c;

%- Routes
int: m;
set of int: M = 1..m;
set of int: R = 0..m;

%- Start, end, and all visits
set of int: S = n+1..n+m;
set of int: E = n+m+1..n+2m;
set of int: V = 1..n+2m;

%- Visits with a sensible successor and predecessor
set of int: Vs = 'union'(N,S);
set of int: Ve = 'union'(N,E);

% Known data
array[N] of float: Val; % Value of customer
array[N,Cm] of float: D; % Demand by customer for commodity
array[N] of float: E; % Earliest start time to service customer
array[N] of float: L; % Latest start time to service customer
array[N] of float: S; % Service time of visit
array[M,Cm] of float: Q; % Capacity of vehicle for commodity
array[N0,N0] of float: T; % Travel time from place to place
array[N0,N0] of float: C; % Travel cost from place to place

% Risk bounds (expressed as desired probability of success)
array[N] of float: RiskT:: risk_bound; % Risk bound for arriving outside the time window
array[M] of float: RiskC:: risk_bound; % Risk bound for overloading a vehicle


%%%%%%%%%%%%%%%%%%%%%%%%
%% Decision Variables %%
%%%%%%%%%%%%%%%%%%%%%%%%

% Successor variables of the visits
array[V] of var int: s;
constraint forall (i in Vs) ('in'(s[i], Ve));
constraint forall (i in E) (s[i] = 0);

% Predecessor variables of the visits
array[V] of var int: p;
constraint forall (i in Ve) ('in'(p[i], Vs));
constraint forall (i in S) (p[i] = 0);

% Route variables
array[V] of var R: r;

% Accumulation Variables
array[Cm,V] of var float: q; % Quantity of commodity after visit
array[V] of var float: c; % Objective cost of getting to a visit

% For problems with time constraints
array[V] of var float: a; % Arrival time of visit
array[V] of var float: t; % Time service starts at a visit
array[V] of var float: d; % Departure time of a visit


%%%%%%%%%%%%%%%%%
%% Constraints %%
%%%%%%%%%%%%%%%%%

% Path constraint?

constraint alldifferent_except_0([p[i] | i in Ve]);

% Proper BinPacking constraint?


%%%%%%%%%%%%%%%%%%%%%%%%
%% Objective Function %%
%%%%%%%%%%%%%%%%%%%%%%%%

solve minimize sum (i in Vs) (c[i] * r[i]) + sum (i in N where r[i] = 0) (Val[i]);
