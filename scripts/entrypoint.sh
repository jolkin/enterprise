#!/usr/bin/env bash

set -e

sbcl --non-interactive --load /common-lisp/enterprise/dependencies.lisp

exec "$@"
