#!/usr/bin/env python
import rospy
from control_msgs.msg import FollowJointTrajectoryActionResult, FollowJointTrajectoryActionGoal

# FYI:
# - http://docs.ros.org/en/fuerte/api/control_msgs/html/__FollowJointTrajectoryActionResult_8py_source.html
# - http://docs.ros.org/en/fuerte/api/control_msgs/html/__FollowJointTrajectoryActionGoal_8py_source.html

# TODO use the event-id as the goal ID!

def result_callback(data):
    rospy.loginfo(rospy.get_caller_id() + " RESULT %s. GOAL ID %s", data.result, data.status.goal_id.id)

def goal_callback(data):
    rospy.loginfo(rospy.get_caller_id() + " GOAL %s", data.goal_id.id)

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
    listener()
