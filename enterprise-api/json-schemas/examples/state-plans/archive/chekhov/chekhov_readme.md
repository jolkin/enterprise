The current interface for the Chekhov planner accepts as input a state plan that contains at least one grasping episode. A grasping episode is one containing an end constraint specifying the `grasp-id` state variable equal to some ID indicating the object to be grasped.

The output will be the union of the input state plan and a state plan containing:
- State variable definitions for each joint in the Chekhov solution
- A sequence of episodes `ep_i` and events `ev_i` (`i=0,...,n-1` and `n` is the number of discrete steps in the Chekhov solution), where
  - The start event of `ep_0` is the start event of the grasping episode in the input state plan.
  - The event `ev_i` is the end event of `ep_i` and the start event of `ep_(i+1)`.
  - Episode `ep_i` contains an end constraint that each of the joint state variables equal their value at the `i`-th step of the Chekhov solution.
  - Events `ev_i` include a lower bound on their execution time based on the maximum speed of the robot used in the Chekhov plan. Upper bounds are currently not specified.
- There is an additional episode `ep_n` that has as its end event the end event of the overall grasping episode and is meant to represent the episode during which the arm actually grasps the target object (this fine grasping motion is not handled by the Chekhov solution). This episode has an end constraint matching the end constraint of the overall grasping episode.
