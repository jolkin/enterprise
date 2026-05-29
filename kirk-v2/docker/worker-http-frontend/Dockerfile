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

ENV CLPM_VERSION=0.4.1
RUN apt-get update \
    && apt-get install -y curl \
    && mkdir -p "/usr/local/src/clpm-amd64-linux-gnu-v$CLPM_VERSION" \
    && curl -L "https://files.clpm.dev/clpm/clpm-$CLPM_VERSION-linux-amd64.tar.gz" > /usr/local/src/clpm.tar.gz \
    && (cd /usr/local/src/ && tar -xvf clpm.tar.gz && cd "clpm-$CLPM_VERSION-linux-amd64" && ./install.sh)

ENV CLPM_HOME=/usr/local/lib/clpm

##############################################################################
# Sync CLPM
##############################################################################
ENV CLPM_CACHE_DIR=/clpm-cache
ENV CLPM_DATA_DIR=/clpm-data
COPY conf/clpm.conf /root/.config/clpm/clpm.conf
COPY conf/sources.conf /root/.config/clpm/sources.conf

# RUN --mount=type=cache,id=clpm-$CLPM_VERSION-cache,target=/clpm-cache \
#     --mount=type=cache,id=clpm-$CLPM_VERSION-data,target=/clpm-data \
#     clpm -VV sync

##############################################################################
# Install Dependencies
##############################################################################
RUN apt-get install -y git openssh-client \
    && mkdir -p /root/.ssh \
    && ssh-keyscan git.mers.csail.mit.edu > /root/.ssh/known_hosts

WORKDIR /app

COPY clpmfile ./clpmfile
COPY clpmfile.lock ./clpmfile.lock
# This is unfortunate... Need to teach CLPM to ignore the clpmfile if
# clpmfile.lock exists.
COPY *.asd ./
COPY src/version.lisp src/version.lisp

RUN --mount=type=ssh \
    --mount=type=cache,id=clpm-$CLPM_VERSION-cache,target=/clpm-cache \
    --mount=type=cache,id=clpm-$CLPM_VERSION-data,target=/clpm-data \
    --mount=type=secret,id=clpm-conf,target=/root/.config/clpm/clpm.conf \
    clpm bundle -VV install -y

##############################################################################
# Build Kirk
##############################################################################

COPY src ./src
COPY scripts ./scripts
COPY test ./test
COPY .git ./.git

RUN --mount=type=cache,id=clpm-$CLPM_VERSION-cache,target=/clpm-cache \
    --mount=type=cache,id=clpm-$CLPM_VERSION-data,target=/clpm-data \
    --mount=type=cache,id=kirk-frontend-$SBCL_VERSION-fasl-cache,target=/fasl-cache \
    export ASDF_OUTPUT_TRANSLATIONS=/:/fasl-cache \
    && clpm bundle exec -- sbcl --load scripts/build-worker-http-frontend \
    && ls -lah build/bin

##############################################################################
# Build Runtime
##############################################################################

FROM debian:buster

COPY scripts/docker-entrypoints/kirk-worker-http-frontend-entrypoint.sh /usr/local/bin/

COPY --from=builder /app/build/bin/kirk-worker-http-frontend /usr/local/bin/

ENTRYPOINT ["/usr/local/bin/kirk-worker-http-frontend-entrypoint.sh"]
