include "episode.mzn";
include "contingent.mzn";
include "stc.mzn";
include "uncontrollable_var.mzn";

var float: start;
var float: end;
var float: start_a;
var float: end_a :: uncontrollable_var;
var float: start_b;
var float: end_b :: uncontrollable_var;
var bool: guard;

constraint episode(start, end);

constraint guard -> episode(start, end, 5);

constraint episode(start_a, end_a, 5, 10) :: contingent :: activity("a");
constraint guard -> episode(start_b, end_b, 5, 10) :: contingent :: activity("b");
