; -*-Dockerfile-*-

FROM enterprise/enterprise:latest

# build the kirk CLI
RUN --mount=type=cache,target=/root/.cache \
    sbcl --non-interactive \
         --eval '(push :deploy-console *features*)' \
         --eval '(asdf:make :kirk-v2)'

COPY ./scripts/kirk-entrypoint.sh /common-lisp/enterprise/kirk-entrypoint.sh
ENTRYPOINT ["bash", "/common-lisp/enterprise/kirk-entrypoint.sh"]
CMD --help
