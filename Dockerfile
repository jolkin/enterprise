FROM clfoundation/sbcl:2.2.4
MAINTAINER MERS <mers-grads@mit.edu>

RUN apt update && apt upgrade -y && \
    apt install -y graphviz && \
    rm -rf /var/lib/apt/lists/* && \
    apt-get purge -y --auto-remove && \
    apt-get autoremove && \
    apt-get clean

WORKDIR /usr/src/app

# keep file permissions sane between host and container
ARG UNAME=dummyuser
ARG UID=1000
ARG GID=1000
RUN groupadd -g $GID -o $UNAME && \
    useradd -m -u $UID -g $GID -o $UNAME
RUN chown --recursive $UID:$GID /usr/src/app && chmod --recursive g+s /usr/src/app
USER $UNAME

# install quicklisp
ENV QUICKLISP_CLIENT_VERSION=latest
ENV QUICKLISP_DIST_VERSION=latest
ENV QUICKLISP_ADD_TO_INIT_FILE=true
RUN sh -c "/usr/local/bin/install-quicklisp"

# install the newest version of asdf, then setup asdf's path for enterprise
RUN wget https://common-lisp.net/project/asdf/archives/asdf.tar.gz && \
    mkdir -p ~/common-lisp/asdf && \
    tar -xf asdf.tar.gz -C ~/common-lisp/asdf/ && \
    mkdir -p ~/.config/common-lisp/source-registry.conf.d && \
    echo ';; -*- mode: common-lisp; -*- \n\
    (:tree "/usr/src/app") \n' > ~/.config/common-lisp/source-registry.conf.d/30-usr-src-app.conf

# 3rd-party lisp dependencies
COPY dependencies.lisp dependencies.lisp
RUN sbcl --load dependencies.lisp

CMD bash
