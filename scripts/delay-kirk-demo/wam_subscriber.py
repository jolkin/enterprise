#!/usr/bin/env python
import httplib
import json
import rospy
from control_msgs.msg import FollowJointTrajectoryActionResult, FollowJointTrajectoryActionGoal

### Usage:
###
### Made for ROS Kinetic (because that's what the WAM computer is still running in 2023)
###
### 0. source devel/setup.bash (from ~/catkin_ws)
### 1. copy this script to to catkin_ws/src/wam_listener/scripts/subscriber.py
### 2. catkin_make
### 3. rosrun wam_listener subscriber.py
###
### Assume you've setup a project called wam_listener already with rospy. the wam_listener CMakeLists.txt should include:
###
### catkin_install_python(PROGRAMS
###   scripts/subscriber.py
###   DESTINATION ${CATKIN_PACKAGE_BIN_DESTINATION}
### )

# FYI:
# - http://docs.ros.org/en/fuerte/api/control_msgs/html/__FollowJointTrajectoryActionResult_8py_source.html
# - http://docs.ros.org/en/fuerte/api/control_msgs/html/__FollowJointTrajectoryActionGoal_8py_source.html

KIRK_URL = "128.30.10.97:8000"


# TODO use the event-id as the goal ID!

def send_kirk_observation(event_id):
    payload = {'event-ids' : [event_id]}
    header = {"content-type": "application/json"}

    conn = httplib.HTTPConnection(KIRK_URL)
    conn.request('POST', '/', json.dumps(payload), header)
    response = conn.getresponse()
    data = response.read()
    print data

def goal_callback(data):
    goal_id = data.goal_id.id
    rospy.loginfo("%s: executing start event for episode ending with event %s", rospy.get_caller_id(), data.goal_id.id)

def result_callback(data):
    """
    Tell Kirk the contingent end event arrived
    """
    # the [-9] is because we append random letters to the end of goal IDs to prevent duplicates
    goal_id = data.status.goal_id.id[:-9]
    rospy.loginfo(rospy.get_caller_id() + " RESULT %s. GOAL ID %s", data.result, data.status.goal_id.id)
    send_kirk_observation(goal_id)

def listener():
    # In ROS, nodes are uniquely named. If two nodes with the same
    # name are launched, the previous one is kicked off. The
    # anonymous=True flag means that rospy will choose a unique
    # name for our 'listener' node so that multiple listeners can
    # run simultaneously.
    rospy.init_node('listener', anonymous=True)

    # called when the WAM is given a new goal pose
    rospy.Subscriber("/wam/follow_joint_trajectory/goal", FollowJointTrajectoryActionGoal, goal_callback)

    # called when the WAM reaches the new goal pose
    rospy.Subscriber("/wam/follow_joint_trajectory/result", FollowJointTrajectoryActionResult, result_callback)

    # spin() simply keeps python from exiting until this node is stopped
    rospy.spin()

if __name__ == '__main__':
    print "Running WAM subscriber"
    listener()
