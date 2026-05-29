#!/usr/bin/env sh

GIT_TAG=$(git tag --points-at HEAD)
GIT_REF=$(git log -1 --format="%h")

if [ -n "$GIT_TAG" ]; then
    echo "$GIT_TAG"
    exit 0
fi

if [ -n "$CI_COMMIT_TAG" ]; then
    echo "$CI_COMMIT_TAG"
    exit 0
fi

if [ -n "$CI_COMMIT_SHORT_SHA" ]; then
    echo "$CI_COMMIT_SHORT_SHA"
    exit 0
fi

if [ -n "$GIT_REF" ]; then
    echo "$GIT_REF"
    exit 0
fi
