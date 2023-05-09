#!/usr/bin/env sh

# get the container running ROS kinetic from docker/podman. it probably needs to be started before
# starting execution
CONTAINER=78baa147f865
EVENT_NAME=$1

# the ampersand means the command is executed in the background
podman exec $CONTAINER sh -c "lsb_release -sc" &

exit 0
