# debian/Dockerfile
FROM debian:stable-slim

RUN apt update && apt upgrade -y && apt install -y \
        build-essential dh-make sbcl

WORKDIR /mtk

# ensure file permissions don't get borked inside the container
ARG USER=user
ARG UID=1000
ARG GID=1000
RUN groupadd -g $GID -o $USER
RUN useradd -m -u $UID -g $GID -o $USER && \
    chown -R $USER:$USER /mtk
USER $USER
ENV USER=$USER

# dh_make will pull these env vars
ARG EMAIL=mers-admin@mit.edu
ARG DEVFULLNAME=MERS
ENV EMAIL=$EMAIL
ENV DEVFULLNAME=$DEVFULLNAME

CMD bash
