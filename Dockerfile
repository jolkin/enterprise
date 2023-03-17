FROM clfoundation/sbcl:2.2.4
MAINTAINER MERS <mers-grads@mit.edu>

RUN apt update && apt upgrade -y && \
    apt install -y \
    graphviz && \
    rm -rf /var/lib/apt/lists/* && \
    apt-get purge -y --auto-remove && \
    apt-get autoremove && \
    apt-get clean

RUN mkdir -p /common-lisp/enterprise

# keep file permissions sane between host and container
ARG UNAME=dummyuser
ARG UID=1000
ARG GID=1000
RUN groupadd -g $GID -o $UNAME && \
    useradd -m -u $UID -g $GID -o $UNAME
RUN chown --recursive $UID:$GID /common-lisp && chmod --recursive g+s /common-lisp
USER $UNAME

# install quicklisp
ENV QUICKLISP_CLIENT_VERSION=latest
ENV QUICKLISP_DIST_VERSION=latest
ENV QUICKLISP_ADD_TO_INIT_FILE=true
RUN sh -c "/usr/local/bin/install-quicklisp"

WORKDIR /common-lisp

# install the newest version of asdf, then setup asdf's path
RUN wget https://common-lisp.net/project/asdf/archives/asdf.tar.gz && \
    tar -xf asdf.tar.gz -C /common-lisp && \
    mkdir -p ~/.config/common-lisp/source-registry.conf.d && \
    echo ';; -*- mode: common-lisp; -*- \n\
    (:tree "/common-lisp") \n' > ~/.config/common-lisp/source-registry.conf.d/30-root-common-lisp.conf

WORKDIR /common-lisp/enterprise

# 3rd-party lisp dependencies
COPY scripts/dependencies.lisp scripts/dependencies.lisp
RUN sbcl --load scripts/dependencies.lisp

CMD bash
