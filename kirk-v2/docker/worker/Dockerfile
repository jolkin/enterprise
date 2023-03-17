# syntax=docker/dockerfile:experimental
FROM daewok/sbcl:2.0.0-debian-buster-build as builder

##############################################################################
# Rebuild SBCL
##############################################################################

COPY conf/customize-target-features.lisp /usr/local/src/sbcl-$SBCL_VERSION/
RUN rebuild-sbcl

##############################################################################
# Install CLPM
##############################################################################

ENV CLPM_VERSION=0.2.0-alpha.1
RUN apt-get update \
    && apt-get install -y curl \
    && mkdir -p "/usr/local/src/clpm-amd64-linux-gnu-v$CLPM_VERSION" \
    && curl -L "https://common-lisp.net/project/clpm/downloads/clpm-amd64-linux-gnu-v$CLPM_VERSION.tar.gz" > /usr/local/src/clpm.tar.gz \
    && (cd /usr/local/src/ && tar -xvf clpm.tar.gz && cd "clpm-amd64-linux-gnu-v$CLPM_VERSION" && ./install.sh)

ENV CLPM_HOME=/usr/local/lib/clpm

##############################################################################
# Sync CLPM
##############################################################################
ENV CLPM_CACHE_DIR=/clpm-cache
ENV CLPM_DATA_DIR=/clpm-data
COPY conf/clpm.conf /root/.config/common-lisp/clpm/clpm.conf
COPY conf/sources.conf /root/.config/common-lisp/clpm/sources.conf

RUN --mount=type=cache,id=clpm-$CLPM_VERSION-cache,target=/clpm-cache \
    --mount=type=cache,id=clpm-$CLPM_VERSION-data,target=/clpm-data \
    clpm -VV sync

##############################################################################
# Install Dependencies
##############################################################################

RUN apt-get install -y git openssh-client lp-solve liblpsolve55-dev \
    && mkdir -p /root/.ssh \
    && ssh-keyscan git.mers.csail.mit.edu > /root/.ssh/known_hosts

WORKDIR /app

COPY clpmfile ./clpmfile
COPY clpmfile.lock ./clpmfile.lock
# This is unfortunate... Need to teach CLPM to ignore the clpmfile if
# clpmfile.lock exists.
COPY *.asd ./

RUN --mount=type=ssh \
    --mount=type=cache,id=clpm-$CLPM_VERSION-cache,target=/clpm-cache \
    --mount=type=cache,id=clpm-$CLPM_VERSION-data,target=/clpm-data \
    clpm bundle -VV install

##############################################################################
# Build Kirk
##############################################################################

COPY src ./src
COPY scripts ./scripts
COPY tests ./tests
COPY .git ./.git

RUN --mount=type=cache,id=clpm-$CLPM_VERSION-cache,target=/clpm-cache \
    --mount=type=cache,id=clpm-$CLPM_VERSION-data,target=/clpm-data \
    --mount=type=cache,id=kirk-$SBCL_VERSION-fasl-cache,target=/fasl-cache \
    export ASDF_OUTPUT_TRANSLATIONS=/:/fasl-cache \
    && clpm bundle exec -- sbcl --load scripts/build-worker \
    && ls -lah build/bin

##############################################################################
# Build Runtime
##############################################################################

FROM debian:buster

RUN apt-get update \
    && apt-get install -y --no-install-recommends lp-solve \
    && rm -rf /var/lib/apt/lists

COPY scripts/docker-entrypoints/kirk-worker-entrypoint.sh /usr/local/bin/

COPY --from=builder /app/build/bin/kirk-worker /usr/local/bin/

ENTRYPOINT ["/usr/local/bin/kirk-worker-entrypoint.sh"]
