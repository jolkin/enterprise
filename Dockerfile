FROM debian:11.6-slim
MAINTAINER MERS <mers-grads@mit.edu>

RUN apt update && apt upgrade -y && \
    apt install -y \
    ca-certificates \
    curl \
    gcc \
    gnupg \
    graphviz \
    libzstd-dev \
    sbcl \
    wget \
    zlib1g-dev && \
    rm -rf /var/lib/apt/lists/* && \
    apt-get purge -y --auto-remove && \
    apt-get autoremove && \
    apt-get clean

RUN mkdir -p /common-lisp/enterprise

WORKDIR /common-lisp

# install latest ASDF and quicklisp
RUN wget https://common-lisp.net/project/asdf/archives/asdf.tar.gz && \
    tar -xf asdf.tar.gz -C /common-lisp && \
    curl -O https://beta.quicklisp.org/quicklisp.lisp && \
    mkdir -p /common-lisp/enterprise /common-lisp/build ~/.config/common-lisp/source-registry.conf.d && \
    echo ';; -*- mode: common-lisp; -*- \n\
    (:tree "/common-lisp") \n' > ~/.config/common-lisp/source-registry.conf.d/30-root-common-lisp.conf && \
    sbcl --load quicklisp.lisp \
    --eval "(quicklisp-quickstart:install)" && \
    echo ';;; The following lines added by ql:add-to-init-file: \n\
    #-quicklisp \n\
    (let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp" \n\
    (user-homedir-pathname)))) \n\
    (when (probe-file quicklisp-init) \n\
    (load quicklisp-init))) \n' > ~/.sbclrc

WORKDIR /common-lisp/enterprise

ENTRYPOINT ["bash", "scripts/entrypoint.sh"]
CMD bash
