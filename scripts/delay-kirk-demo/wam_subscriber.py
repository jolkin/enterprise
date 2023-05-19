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
    payload = {'event-id' : event_id}
    header = {"content-type": "application/json"}

    conn = httplib.HTTPConnection(KIRK_URL)
    conn.request('POST', '/', json.dumps(payload), header)
    response = conn.getresponse()
    data = response.read()
    print data
    ###from urllib import urlencode
    # import urllib2
    # def http_post(url, data):
    #     post = urlencode(data)
    #     req = urllib2.Request(url, post)
    #     response = urllib2.urlopen(req)
    #     return response.read()


    ### OR
    ###

def goal_callback(data):
    goal_id = data.goal_id.id
    rospy.loginfo("%s: executing start event for episode ending with event %s", rospy.get_caller_id(), data.goal_id.id)
    # kirk assumes the goal message was sent
    # send_kirk_observation(goal_id)

def result_callback(data):
    # TODO this is where we would POST a message back to kirk telling it that we're done
    goal_id = data.status.goal_id.id
    # TODO parse this into the ::END+ form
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
