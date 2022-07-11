
%%%%%%%%%%%%%%%%%
% Base settings %
%%%%%%%%%%%%%%%%%

%- Customers (0 is the home depot and c+1 is the home depot at the end)
int: n;
set of int: C = 1..n;
set of int: N = 0..n+1;

%- Vehicles
int: m;
set of int: M = 1..m;

%%%%%%%%%%%%%%%%%%%%%%%%
%% Decision Variables %%
%%%%%%%%%%%%%%%%%%%%%%%%

% x_{i,j,k}: Vehicle k goes from location i to j
array[N,N,M] of var 0..1: x;



%%%%%%%%%%%%%%%%
%% Known Data %%
%%%%%%%%%%%%%%%%

array[N,N] of float: c; % c_{i,j}: cost of going from i to j
%array[N,N] of float: t; % t_{i,j}: time to going from i to j, including service at i
%array[N,N] of float: d; % d_{i,j}: distance from i to j
array[N] of float: r; % r_i: demand of customer i
array[M] of float: Q; % Q_k: capacity of vehicle k
%array[N] of float: a; % a_i: earliest time service can start at customer i
%array[N] of float: b; % b_i: latest time service can start at customer i


%%%%%%%%%%%%%%%%%
%% Constraints %%
%%%%%%%%%%%%%%%%%

% 23.2
constraint forall (i in C) (
    sum (k in M, j in N) (x[i,j,k]) = 1
);

% 23.3
constraint forall (k in M) (
    sum (i in C) (
        r[i] * sum (j in N) (x[i,j,k])
    ) <= Q[k]
);

% 23.4
constraint forall (k in M) (
    sum (j in N) (x[0,j,k]) = 1
);

% 23.5
constraint forall (h in C, k in M) (
    sum (i in N) (x[i,h,k]) - sum (j in N) (x[h,j,k]) = 0
);

% 23.6
constraint forall (k in M) (
    sum (i in N) (x[i,n+1,k]) = 1
);

% 23.7
%constraint forall (S subset C, k in M) (
%    sum (i in S, j in S) (x[i,j,k]) <= size(S) - 1
%);

% Added constraint for assignment
constraint forall (k in M) (
    sum (i in N) (x[i,0,k]) = 0
);



%%%%%%%%%%%%%%%
%% Objective %%
%%%%%%%%%%%%%%%

solve minimize sum (k in M) (sum (i in N) (sum (j in N) (c[i,j] * x[i,j,k])));
