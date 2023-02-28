FROM debian:11.6-slim
MAINTAINER MERS <mers-grads@mit.edu>

RUN apt update && apt upgrade -y && apt install \
    ca-certificates \
    curl \
    sbcl
