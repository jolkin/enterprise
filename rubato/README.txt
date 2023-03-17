============================================================
RUBATO OVERVIEW

Author: Andrew Wang (wangaj@mit.edu)

This system implements the Rubato family of algorithms for finding
chance-constrained scheduling policies for pSTNs. That is, given a pSTN
with chance constraints on its temporal requirements, does there exist a
scheduling policy that satisfies the chance constraints? Rubato remaps
this problem into that of looking for a controllable STNU, any of whose
valid policies could also dispatch the pSTN. Therefore, instead of
returning an actual policy, Rubato equivalently returns a "risk
allocation" on the pSTN's uncontrollable durations.

Internally, Rubato iteratively generates candidate risk allocations via
a nonlinear solver. Currently, this is the Ipopt solver, accessed via
Numeric Optimization's interface.

============================================================
DOCUMENTATION

See the text files under "documentation" for details on:

0. Loading requirements and procedure
1. Public interface
2. Test design
   a. Organization
   b. Public
   c. Solvers
3. Internal code design
   a. Organization
   b. Public
   c. Hierarchical implementation
   d. Monolithic implementation
   e. Old monolithic implementation
   f. Solvers
   g. Utilities

Release notes are listed in the top-level "CHANGELOG.md".
