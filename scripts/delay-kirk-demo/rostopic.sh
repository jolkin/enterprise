#!/usr/bin/env sh

set -e

# get the container running ROS kinetic from docker/podman. it probably needs to be started before
# starting execution
ROS_IP="128.30.10.97"
CONTAINER=78baa147f865
START_EVENT_NAME=$1
END_EVENT_NAME=$2

# COMMAND="source /opt/ros/kinetic/setup.bash && bash ~/catkin_ws/home_to_start.sh"

COMMAND="source /opt/ros/kinetic/setup.bash"

if [ "$1" = "+HOME-TO-START::START+" ]; then
   COMMAND="$COMMAND && bash ~/catkin_ws/home_to_start.sh"
elif [ "$1" = "+START-TO-LIFTING1::START+" ]; then
   COMMAND="$COMMAND && bash ~/catkin_ws/start_to_lifting1.sh"
elif [ "$1" = "+START-TO-HOME::START+" ]; then
    COMMAND="$COMMAND && bash ~/catkin_ws/start_to_home.sh"
fi

echo "ROSTOPIC received $1 -> $2, executing $COMMAND"

podman exec -it \
        --env ROS_IP=128.30.10.97 \
        --env ROS_MASTER_URI=http://mers-helm.csail.mit.edu:11311 \
        $CONTAINER bash -c "$COMMAND" &

exit 0
