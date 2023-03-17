.PHONY: enterprise repl test

container_system:=$(shell command -v docker || command -v podman)
SHA:=$(shell git rev-parse --short HEAD)
VOLUME:=enterprise_enterprise

# target: all - create the Enterprise container
all: cache
	$(container_system) build -t enterprise:latest -t enterprise:${SHA} \
				 --build-arg UNAME=${USER} \
				 --build-arg UID=$(shell id -u) \
				 --build-arg GID=$(shell id -g) \
				 .

# target: build/kirk - compile the `kirk` CLI
build/kirk: all
	$(container_system) run -it -v $(shell pwd):/usr/src/app:Z enterprise:latest \
							--mount type=volume,source=${VOLUME},target=/home/${USER}/.cache \
							sh -c "sbcl --quit --eval '(asdf:make :kirk-v2)'"

# target: cache - create a volume to mount as the directory where sbcl caches fasl files (~/.cache)
cache:
	$(container_system) volume create ${VOLUME} --ignore

# target: clean - erase the container's cache
clean:
	$(container_system) volume rm ${VOLUME}

# target: kirk - compile the `kirk` CLI
kirk: build/kirk

# target: repl - enter an sbcl REPL in the container
repl: all
	$(container_system) run -it -v $(shell pwd):/usr/src/app:Z
							--mount type=volume,source=${VOLUME},target=/home/${USER}/.cache \
							enterprise:latest \
							sbcl

# target: shell - enter a bash shell in the container
shell: all
	$(container_system) run -it -v $(shell pwd):/usr/src/app:Z
							--mount type=volume,source=${VOLUME},target=/home/${USER}/.cache \
							enterprise:latest \
							bash

# target: test - run all the tests in Enterprise
test: all
	$(container_system) run -it -v $(shell pwd):/usr/src/app:Z \
							--mount type=volume,source=${VOLUME},target=/home/${USER}/.cache \
							enterprise:latest \
							sh -c "sbcl --quit --load scripts/ci-test.lisp"

# target: help - display callable targets
help:
	@egrep "^# target:" Makefile
