rostopic pub --once /wam/follow_joint_trajectory/goal control_msgs/FollowJointTrajectoryActionGoal "header:
  seq: 0
  stamp:
    secs: 0
    nsecs: 0
  frame_id: ''
goal_id:
  stamp:
    secs: 0
    nsecs: 0
  id: '$1'
goal:
  trajectory:
    header:
      seq: 0
      stamp:
        secs: 0
        nsecs: 0
      frame_id: ''
    joint_names: ["wam_joint_1", "wam_joint_2", "wam_joint_3", "wam_joint_4", "wam_joint_5", "wam_joint_6", "wam_joint_7"]
    points:
    # home
    - positions: [0, -2, -0.1, 3.1, -0.1, -1.5, -1.6]
      time_from_start: {secs: 0, nsecs: 0}

    # brushing 1
    - positions: [0.3, 1.3, 0.5, 0.9, 1.3, -1.1, 0.8]
      time_from_start: {secs: 5, nsecs: 0}

    # brushing 2
    - positions: [-0.3, 1.3, 0.5, 0.9, 2.8, -1.0]
      time_from_start: {secs: 15, nsecs: 0}

    # brushing 1
    - positions: [0.3, 1.3, 0.5, 0.9, 1.3, -1.1, 0.8]
      time_from_start: {secs: 18, nsecs: 0}

    # back to home
    - positions: [0, -2, -0.1, 3.1, -0.1, -1.5, -1.6]
      time_from_start: {secs: 23, nsecs: 0}
  path_tolerance:
  - {name: '', position: 0.0, velocity: 0.0, acceleration: 0.0}
  goal_tolerance:
  - {name: '', position: 0.0, velocity: 0.0, acceleration: 0.0}
  goal_time_tolerance: {secs: 0, nsecs: 0}"
