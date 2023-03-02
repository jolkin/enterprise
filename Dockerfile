FROM debian:11.6-slim
MAINTAINER MERS <mers-grads@mit.edu>

RUN apt update && apt upgrade -y && \
    apt install -y \
    ca-certificates \
    curl \
    gcc \
    gnupg \
    graphviz \
    sbcl \
    wget && \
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

WORKDIR /common-lisp

# install latest ASDF and quicklisp
RUN wget https://common-lisp.net/project/asdf/archives/asdf.tar.gz && \
    tar -xf asdf.tar.gz -C /common-lisp && \
    curl -O https://beta.quicklisp.org/quicklisp.lisp && \
    mkdir -p /common-lisp/enterprise ~/.config/common-lisp/source-registry.conf.d && \
    echo ';; -*- mode: common-lisp; -*- \n\
    (:tree "/common-lisp") \n' > ~/.config/common-lisp/source-registry.conf.d/30-root-common-lisp.conf && \
    # curl -O https://beta.quicklisp.org/quicklisp.lisp.asc && \
    # gpg --verify quicklisp.lisp.asc quicklisp.lisp && \
    sbcl --load quicklisp.lisp \
    --eval "(quicklisp-quickstart:install)" && \
    echo ';;; The following lines added by ql:add-to-init-file: \n\
    #-quicklisp \n\
    (let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp" \n\
    (user-homedir-pathname)))) \n\
    (when (probe-file quicklisp-init) \n\
    (load quicklisp-init))) \n' > ~/.sbclrc

WORKDIR /common-lisp/enterprise

# 3rd-party lisp dependencies
COPY scripts/dependencies.lisp scripts/dependencies.lisp
RUN sbcl --load scripts/dependencies.lisp

CMD bash
