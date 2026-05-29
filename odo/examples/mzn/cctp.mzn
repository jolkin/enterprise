
% Note: Example cctp from Figure 1 of Peng's JAIR paper

include "stc.mzn";
include "choice_var.mzn";

% Event variables first...
var float: S;
var float: AA;
var float: BA;
var float: AL;
var float: BL;
var float: XA;
var float: YA;
var float: ZA;
var float: XL;
var float: YL;
var float: ZL;
var float: E;

% ...then the choice variables...
var {1,2}: VS:: choice_var;    % 1=A and 2=B
var {1,2,3}: OS:: choice_var;  % 1=X and 2=Y and 3=Z

% Now we define the conditional constraints
constraint (VS == 1) -> stc(AA,AL,50,60); % C1
constraint (VS == 1) -> stc(S,AA,45,65);  % C6

constraint (VS == 2) -> stc(BA,BL,45,60); % C2
constraint (VS == 2) -> stc(S,BA,30,50);  % C7

constraint (OS == 1) -> (XL - XA >= 60); % C3
constraint (OS == 1) -> stc(XL,E,28,35); % C8

constraint (OS == 2) -> (YL - YA >= 65); % C4
constraint (OS == 2) -> stc(YL,E,30,32); % C9

constraint (OS == 3) -> (ZL - ZA >= 100); % C5
constraint (OS == 3) -> stc(ZL,E,50,60);  % C10

constraint (VS == 1 /\ OS == 1) -> stc(AL,XA,51,54); % C11
constraint (VS == 1 /\ OS == 2) -> stc(AL,YA,42,45); % C12
constraint (VS == 1 /\ OS == 3) -> stc(AL,ZA,30,55); % C13
constraint (VS == 2 /\ OS == 1) -> stc(BL,XA,22,24); % C14
constraint (VS == 2 /\ OS == 2) -> stc(BL,YA,21,25); % C15
constraint (VS == 2 /\ OS == 3) -> stc(BL,ZA,30,35); % C16

constraint stc(S,E,0,180); % C17

% Lock in the starting event
constraint S == 0.0;

solve minimize(E);
