
% Note: Example tcsp from Figure 1(a): http://groups.csail.mit.edu/mers/publication_uploads/Publications/2008/Shah-Williams_ICAPS08/ICAPS08ShahJ63.pdf

include "stc.mzn";

% Just 5 variables...
var float: A;
var float: B;
var float: C;
var float: D;
var float: E;

% ...and their time points
constraint stc(A,B,1,5);
constraint stc(A,C,7,13);
constraint stc(A,D,8,17);
constraint stc(A,E,10,21);

constraint stc(B,C,5,9);
constraint stc(B,D,6,13);
constraint stc(B,E,15,16);

constraint stc(C,D,1,4);
constraint (6 == E-C) \/ (11 == E-C);

constraint stc(D,E,2,3) \/ stc(D,E,6,10);

% Lock things in
constraint A == 0;

solve minimize(E);
