.PHONY: all enterprise

container_system:=$(shell command -v docker || command -v podman)

all:
	$(container_system) build -t enterprise:latest \
				 --build-arg UNAME=${USER} \
				 --build-arg UID=$(shell id -u) \
				 --build-arg GID=$(shell id -g) \
				 .

enterprise: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z enterprise:latest

repl: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z enterprise:latest bash

test: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z enterprise:latest sh -c \
		"sbcl --quit --load scripts/ci-test.lisp"
