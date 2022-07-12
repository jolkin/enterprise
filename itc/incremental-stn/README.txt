
***********************************************************************

       Simple Temporal Network and Related Objects and Accessors
             in Support of Incremental Temporal Inference

***********************************************************************

Last update: September 1st 2010.

This System contains classes and methods for performing
incremental temporal inference on simple temporal networks (STN),
and their corresponding distance graphs (D-Graph or DG).
Classes and their slots are described in Appendix A.

Additional Constraint Operations:

  DO-INSERTED-D-EDGES ((EDGE D-EDGES) &BODY BODY)
    A macro that executes BODY for each inserted edge in D-edges.
    Behaves exactly like dolist, and permits early return.
    An edge is inserted if its constraint is inserted and 
    constraint's guard is satisfied.


Appendix A:  Classes for Incremental STN Consistency

Classes:

  This system defines specializations of objects for STN, EVENT, 
  and STC, and associated slot accessors.  These specializations
  are preceded by "ITC-."  Specializations include the folloiwng:

  ITC-STN object slots include:

    STATE-VARIABLE-HT   : Holds the hash table that maps state-variable names to 
                          state-variable objects.  This is used when new assignments 
                          or constraints are created, to map quickly from state-variable 
                          names to their corresponding objects.
 
    STATE-ASSIGNMENT-HT : Holds the hash table that maps state-variable name / value 
                          pairs to state-assignment objects.  This is used when new 
                          assignments or constraints are created, to map quickly from 
                          assignment pairs to their corresponding objects.

    EVENT-PAIR-QUEUE    : Queue of event pairs, such that at least one edge in each 
                          event pair has changed.
 
    LB-QUEUE            : Queue of events whose lowerbound values are to be 
                          propagated to predecessors.

    LB-PROPAGATED?      : True if lowerbound consistency has been checked for 
                          STN at least once, since network was last initialized.

    UB-QUEUE            : Queue of events whose upperbound values are to be 
                          propagated to successors.

    UB-CONSISTENCY-CHECKED? : True if upperbound consistency has been 
                          checked for STN at least once, since network 
                          was last initialized.
  
    UB-INCONSISTENT?    : True if ub-consistency has been checked, 
                          and proven inconsistent.

    UB-CONFLICT         : If ub-inconsistent? is True then conflict is a list
                          of d-edges that are inconsistent and nil, otherwise.

  ITC-EVENT object slots include:
    QUEUED?             : True iff one or more d-edges has been inserted/removed
                          and the change needs to be propagated.

  ITC-EVENT object slots include:

    LB-SUPPORT
    UB-SUPPORT          : Distance edge used to derive the lower/upper 
                          bound value of EVENT.
    LB-CHILDREN
    UB-CHILDREN         : Support for event's lower/upper bound. If bound is inferred,
                          then children are some distance edges.
    LB-VISITED?
    UB-VISITED?         : True if event has been visited by lower-bound propagation.

  ITC SIMPLE TEMPORAL CONSTRAINT (ITC-STC) object slots include:

    GUARD               : Null or a state-assignment object.  If constraint is inserted, 
                          then to hold, guard must be null or an inserted assignment.  
                          An initarg, guard is provided as an assignment expression or
                          an assignment object.

    LB-CONSEQUENT
    UB-CONSEQUENT       : An event whose lower/upper bound value was deduced
                          from STC by relaxation.  It is
                          NIL if STC hasn't tightened an event's bound by 
                          relaxation.

    REMOVED?            : Says whether the constraint is currently removed
                          from STN or not.  Can be T, meaning
                          removed, or NIL, meaning inserted.

  ITC STATE VARIABLE object slots include:

    NAME                : NAME is any lisp object or expression 
                          that names variable.  A STN may have 
                          at most one variable with a given NAME.

    DOMAIN              : A list of possible values that may be 
                          assigned to STATE-VARIABLE.
   
    ASSIGNMENTS         : A list of assignment objects, one for
                          each element of variable's domain.

    SOURCE              : The object that created STATE-VARIABLE.
   
    ORDER               : A number used for sorting the variables in a consistent order.

    OBSERVED?           : True if this variable is observed in a cdtn, false if it 
                          is controlled.

    ASSIGNED-BY-EVENTS  : A list of events for a cdtn when this variable must be assigned.

  ITC STATE ASSIGNMENT object slots include:

    VARIABLE            : VARIABLE is a variable object denoting the 
                          variable of that is being assigned to.

    VALUE               : A lisp object, taken for VARIABLE's domain, 
                          denoting the value that variable is assigned.
   
    CONSTRAINTS         : Constraints that become active when assignment
                          is assigned +true+; that is, assignment is the
                          guard of constraint.
   
    TRUTH-VALUE         : TRUTH-VALUE stores the current truth of STATE-
                          ASSIGNMENT.  Its possible values are +TRUE+, 
                          +FALSE+, or +NONE+  +NONE+ corresponds to the 
                          truth value being unassigned.
