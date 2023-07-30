; -*-Dockerfile-*-

FROM enterprise/enterprise:latest

WORKDIR /common-lisp/enterprise

# build the kirk CLI
RUN --mount=type=cache,target=/root/.cache \
    sbcl --non-interactive \
         --eval '(push :deploy-console *features*)' \
         --eval '(asdf:make :kirk-v2)' && \
    install build/kirk /usr/local/bin

# ENTRYPOINT ["kirk"]
