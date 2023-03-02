# This first stage is responsible for getting all of the private
# dependencies. We keep this in a separate stage to minimize the chances that a
# user's private keys are compromised.
#
# Please realize that this is incredibly nasty to record and fetch the
# dependencies this way. The plan is that this will be replaced by some
# functionality porvided by etimmons' package manager in the future.
FROM alpine as private-deps
RUN apk add --no-cache git
ARG gitlab_user
ARG gitlab_token
WORKDIR /build/
ADD MTK-DEPS.txt /build/MTK-DEPS.txt
RUN echo -e "machine git.mers.csail.mit.edu\nlogin ${gitlab_user}\npassword ${gitlab_token}" > ~/.netrc \
    && set -x \
    && mkdir deps \
    && mkdir cache \
    && while read repo ref; \
       do \
         short_name=${repo##*/}; \
         git clone --bare https://git.mers.csail.mit.edu/${repo}.git cache/${short_name}; \
         (cd cache/${short_name} && git archive --prefix=${short_name}/ ${ref} | tar -C /build/deps/ -x -f -); \
       done < /build/MTK-DEPS.txt

# This stage actually builds the executable. It copies all the private
# dependencies over from the previous stage.
FROM daewok/sbcl:alpine3.7 as builder

# First, build GEOS (it is sadly not in alpine's package manager)

ENV GEOS_VERSION=3.6.2

RUN set -x \
    && mkdir -p /usr/local/src/ \
    && wget https://download.osgeo.org/geos/geos-${GEOS_VERSION}.tar.bz2 -O /usr/local/src/geos-${GEOS_VERSION}.tar.bz2 \
    && cd /usr/local/src/ \
    && tar xf geos-${GEOS_VERSION}.tar.bz2 \
    && cd geos-${GEOS_VERSION} \
    && apk add make gcc linux-headers musl-dev g++ file \
    && ./configure \
    && make -j$(nproc) \
    && make install \
    && strip --strip-unneeded /usr/local/lib/libgeos-${GEOS_VERSION}.so \
    && strip --strip-unneeded `readlink -f /usr/local/lib/libgeos_c.so`

# Then, install the other system dependencies we need.
RUN set -x \
    && apk add --no-cache openssl yaml gnupg git

# Then, install ASDF and quicklisp. We patch ASDF (really, UIOP) so that it can
# dump compressed images on SBCL. We also lock quicklisp to the March 2018
# distribution so we know which versions of Lisp dependencies that we're
# getting.

COPY patches /src/patches/

RUN set -x \
    && mkdir -p /build/deps/asdf/ \
    && mkdir -p /build/ql/ \
    && wget https://common-lisp.net/project/asdf/archives/asdf-3.2.1.lisp -O /build/deps/asdf/asdf.lisp \
    && wget https://beta.quicklisp.org/quicklisp.lisp -O /build/ql/quicklisp.lisp \
    && wget https://beta.quicklisp.org/quicklisp.lisp.asc -O /build/ql/quicklisp.lisp.asc \
    && export GNUPGHOME="$(mktemp -d)" \
    && export QL_SIGNING_KEY=D7A3489DDEFE32B7D0E7CC61307965AB028B5FF7 \
    && (gpg --keyserver ha.pool.sks-keyservers.net --recv-keys ${QL_SIGNING_KEY} \
       || gpg --keyserver hkp://p80.pool.sks-keyservers.net:80 --recv-keys ${QL_SIGNING_KEY} \
       || gpg --keyserver keyserver.ubuntu.com --recv-keys ${QL_SIGNING_KEY} \
       || gpg --keyserver hkp://keyserver.ubuntu.com:80 --recv-keys ${QL_SIGNING_KEY} \
       || gpg --keyserver pgp.mit.edu --recv-keys ${QL_SIGNING_KEY}) \
    && gpg --verify /build/ql/quicklisp.lisp.asc /build/ql/quicklisp.lisp \
    && patch /build/deps/asdf/asdf.lisp /src/patches/asdf-compression.patch \
    && sbcl --load /build/ql/quicklisp.lisp \
            --eval "(quicklisp-quickstart:install)" \
            --eval '(ql-dist:install-dist "http://beta.quicklisp.org/dist/quicklisp/2018-03-28/distinfo.txt" :replace t :prompt nil)'

# Next, fetch any lisp dependencies not in quicklisp or private repos.

ADD GHUB-DEPS.txt /build/GHUB-DEPS.txt
RUN mkdir -p /build/cache \
    && while read repo ref; \
       do \
         short_name=${repo##*/}; \
         git clone --bare https://github.com/${repo}.git cache/${short_name}; \
         (cd cache/${short_name} && git archive --prefix=${short_name}/ ${ref} | tar -C /build/deps/ -x -f -); \
       done < /build/GHUB-DEPS.txt

# Next, copy over our private dependencies.

COPY --from=private-deps /build/deps/ /build/private-deps/

# All non-quickload'able deps should be in place and we should be ready to build
# finally!

# Copy in the source code

COPY kirk-v2.asd kirk-v2-rmpl-ipc.asd kirk-v2-summer-school-http.asd /src/
COPY src /src/src/

ENV CL_SOURCE_REGISTRY=/src//:/build/private-deps//
ENV ASDF_OUTPUT_TRANSLATIONS=/:/build/fasls/

RUN set -x \
    && sbcl --no-sysinit --no-userinit \
       --eval '(load "/build/deps/asdf/asdf.lisp")' \
       --eval '(load "/root/quicklisp/setup.lisp")' \
       --eval "(print (asdf:asdf-version))" \
       --eval "(defmethod asdf:output-files ((op asdf:program-op) (system (eql (asdf:find-system :kirk-v2-rmpl-ipc)))) \
                 (values (list #p\"/build/bin/kirk-v2-rmpl-ipc\") t))" \
       --eval "(ql:quickload :hunchentoot)" \
       --eval "(ql:quickload :clack-handler-hunchentoot)" \
       --eval "(ql:quickload :kirk-v2-rmpl-ipc)" \
       --eval "(asdf:operate 'asdf:program-op :kirk-v2-rmpl-ipc)"

RUN set -x \
    && sbcl --no-sysinit --no-userinit \
       --eval '(load "/build/deps/asdf/asdf.lisp")' \
       --eval '(load "/root/quicklisp/setup.lisp")' \
       --eval "(print (asdf:asdf-version))" \
       --eval "(defmethod asdf:output-files ((op asdf:program-op) (system (eql (asdf:find-system :kirk-v2-summer-school-http)))) \
                 (values (list #p\"/build/bin/kirk-v2-summer-school-http\") t))" \
       --eval "(ql:quickload :hunchentoot)" \
       --eval "(ql:quickload :clack-handler-hunchentoot)" \
       --eval "(ql:quickload :kirk-v2-summer-school-http)" \
       --eval "(asdf:operate 'asdf:program-op :kirk-v2-summer-school-http)"

# Everything has finally been built! Install all runtime dependencies into a new
# stage and then we're done!

FROM alpine:3.7
# Add the runtime deps from the package manager
RUN apk add --no-cache openssl tini yaml libstdc++

# Make a working directory to run kirk in.
WORKDIR /var/run/kirk-v2-server

ENV GEOS_VERSION=3.6.2 GEOS_C_VERSION=1
# Copy over the kirk-v2-http executable
COPY --from=builder /build/bin/kirk-v2-rmpl-ipc /usr/local/bin/rmpl-ipc
COPY --from=builder /build/bin/kirk-v2-summer-school-http /usr/local/bin/rmpl-http-server
# Copy over the necessary geos libs
COPY --from=builder /usr/local/lib/libgeos_c.so.${GEOS_C_VERSION} /usr/local/lib/libgeos_c.so.${GEOS_C_VERSION}
COPY --from=builder /usr/local/lib/libgeos-${GEOS_VERSION}.so /usr/local/lib/libgeos-${GEOS_VERSION}.so

# Link the geos libs to where kirk is expecting them.
RUN ln -s libgeos-${GEOS_VERSION}.so /usr/local/lib/libgeos.so \
    && ln -s libgeos_c.so.${GEOS_C_VERSION} /usr/local/lib/libgeos_c.so

# Set the entrypoint to the container.
ENTRYPOINT ["tini", "--", "/usr/local/bin/rmpl-http-server"]
