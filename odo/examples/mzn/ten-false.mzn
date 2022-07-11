
int: n = 10;

array[1..n] of var 0..1: statements;

constraint forall (i in 1..n) (
    if (1 == statements[i]) then ((n - sum(statements)) = i) else true endif
);

solve satisfy;
output ["statements = ", show(statements)];
