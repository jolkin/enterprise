#!/usr/bin/env sh

set -e

# get the container running ROS kinetic from docker/podman. it probably needs to be started before
# starting execution
ROS_IP="128.30.10.97"
CONTAINER=78baa147f865
RANDOM_STR=$(echo $RANDOM | md5sum | head -c 6; echo;)
START_EVENT_NAME=$1
END_EVENT_NAME="$2---$RANDOM_STR"

echo "End event name sent is $END_EVENT_NAME"

COMMAND="source /opt/ros/kinetic/setup.bash"

if [ "$START_EVENT_NAME" = "+ROVER-HOME-TO-START::START+" ]; then
   COMMAND="$COMMAND && bash ~/catkin_ws/home_to_start.sh $END_EVENT_NAME"
elif [ "$START_EVENT_NAME" = "+ROVER-DRILLING::START+" ]; then
   COMMAND="$COMMAND && bash ~/catkin_ws/drilling.sh $END_EVENT_NAME"
elif [ "$START_EVENT_NAME" = "+ROVER-PUSHING::START+" ]; then
   COMMAND="$COMMAND && bash ~/catkin_ws/pushing.sh $END_EVENT_NAME"
elif [ "$START_EVENT_NAME" = "+ROVER-CUTTING::START+" ]; then
   COMMAND="$COMMAND && bash ~/catkin_ws/cutting.sh $END_EVENT_NAME"
elif [ "$START_EVENT_NAME" = "+ROVER-LIFTING::START+" ]; then
   COMMAND="$COMMAND && bash ~/catkin_ws/lifting.sh $END_EVENT_NAME"
elif [ "$START_EVENT_NAME" = "+ROVER-START-TO-HOME::START+" ]; then
    COMMAND="$COMMAND && bash ~/catkin_ws/start_to_home.sh $END_EVENT_NAME"
else
    echo "No driver instructions for event $START_EVENT_NAME"
    exit 0
fi

podman exec -it \
        --env ROS_IP=128.30.10.97 \
        --env ROS_MASTER_URI=http://mers-helm.csail.mit.edu:11311 \
        $CONTAINER bash -c "$COMMAND" &

exit 0
