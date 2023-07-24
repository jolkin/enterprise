.PHONY: enterprise repl test

container_system:=$(shell command -v docker || command -v podman)

SHA:=$(shell git rev-parse --short HEAD)
CACHE_VOLUME:=enterprise_enterprise_cache
QUICKLISP_VOLUME:=enterprise_enterprise_quicklisp
SLIME_VOLUME:=enterprise_enterprise_slime

# target: all - create the Enterprise container
all: dependencies.lisp
	$(container_system) build -t enterprise/enterprise:latest -t enterprise/enterprise:${SHA} \
				 --build-arg UNAME=${USER} \
				 --build-arg UID=$(shell id -u) \
				 --build-arg GID=$(shell id -g) \
				 .

# target: build/kirk - see kirk
build/kirk: all
	$(container_system) build -t enterprise/kirk:latest -t enterprise/kirk:${SHA} \
		-v $(shell pwd):/common-lisp/enterprise:Z \
		-f kirk.Dockerfile

# target: build/kirk - compile the kirk CLI and export it to build/kirk
kirk: build/kirk

# target: repl - enter an sbcl REPL in the container
repl: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							enterprise:latest \
							sbcl

# target: shell - enter a bash shell in the container
shell: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							enterprise:latest \
							bash

# target: test - run all the tests in Enterprise
test: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							enterprise:latest \
							sh -c "sbcl --quit --load scripts/ci-test.lisp"

# target: help - display callable targets
help:
	@egrep "^# target:" Makefile
